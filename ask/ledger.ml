open Lwt.Syntax

let src = Logs.Src.create "ask.ledger" ~doc:"ask: stored files and their ledger"

module Log = (val Logs.src_log src : Logs.LOG)

type report =
  { claimed : int
  ; deleted : int
  ; failed : int
  }

let default_grace = Ptime.Span.of_int_s 3600
let default_limit = 1000

module Make (Db : Veins.Pools_sig.Sig) (St : Storage.S) = struct
  module Repo = Repo.Make (Db)

  (* Background releases, for [flush]. A job removes itself when it ends. *)
  let running : (int, unit Lwt.t) Hashtbl.t = Hashtbl.create 8
  let next_job = ref 0

  let warn ~action id exn =
    Log.warn (fun m ->
      m
        "Could not %s stored file %a; its ledger row stays for the sweeper: %s"
        action
        Id.Storage.pp
        id
        (Printexc.to_string exn))
  ;;

  (* The row goes only after the file, so any failure leaves it for the
     sweeper. Callers run once the outcome is decided, so failures are
     logged, never raised. *)
  let delete_file ~action ~delete_row id =
    Lwt.catch
      (fun () ->
         let* () = St.delete id in
         let+ () = delete_row id in
         true)
      (fun exn ->
         warn ~action id exn;
         Lwt.return false)
  ;;

  let add_pending ctx ids = Lwt_list.iter_s (Repo.insert_pending ctx) ids

  let activate ctx ids =
    let+ activated = Repo.activate ctx ids in
    if Id.Storage.Set.(subset (of_list ids) (of_list activated))
    then Ok ()
    else Error Error.Conflict
  ;;

  let add_released ctx ids = Lwt_list.iter_s (Repo.insert_released ctx) ids

  let release_ids ctx ids =
    Lwt_list.map_s
      (delete_file ~action:"delete the released" ~delete_row:(Repo.delete_released ctx))
      ids
  ;;

  let release_now ctx ids =
    let+ (_ : bool list) = release_ids ctx ids in
    ()
  ;;

  (* The rows of the files to delete, as [released], so that a failing delete
     leaves a row for the sweeper. A file without a pending row was claimed by
     the sweeper, which may have deleted its row too; it is only ours to delete
     if no answer can have committed. *)
  let claim ctx ~rolled_back ids =
    Db.with_transaction ctx (fun tx ->
      let* claimed = Repo.activate tx ids in
      let* files =
        if rolled_back
        then (
          let claimed = Id.Storage.Set.of_list claimed in
          let lost = List.filter (fun id -> not (Id.Storage.Set.mem id claimed)) ids in
          let+ () = Lwt_list.iter_s (Repo.delete_released tx) lost in
          ids)
        else Lwt.return claimed
      in
      let+ () = add_released tx files in
      files)
  ;;

  let discard ctx ~rolled_back ids =
    match ids with
    | [] -> Lwt.return_unit
    | ids ->
      Lwt.catch
        (fun () ->
           let* files = claim ctx ~rolled_back ids in
           release_now ctx files)
        (fun exn ->
           Log.warn (fun m ->
             m
               "Could not discard %d uploaded files; their ledger rows stay for the \
                sweeper: %s"
               (List.length ids)
               (Printexc.to_string exn));
           Lwt.return_unit)
  ;;

  let track start =
    let key = !next_job in
    incr next_job;
    (* [delete_file] catches everything; this guard just keeps Lwt's async
       exception hook, which exits by default, out of reach. *)
    let job =
      Lwt.catch start (fun exn ->
        Log.err (fun m -> m "A background release failed: %s" (Printexc.to_string exn));
        Lwt.return_unit)
    in
    Hashtbl.replace running key job;
    Lwt.on_termination job (fun () -> Hashtbl.remove running key);
    Lwt.async (fun () -> job)
  ;;

  let release_after_commit ctx ids =
    if not (List.is_empty ids)
    then (
      let label = Veins.Ctx.label ctx in
      let role = Veins.Ctx.role ctx in
      let tags = Veins.Ctx.tags ctx in
      Veins.Ctx.after_commit ctx (fun () ->
        track (fun () -> release_now (Db.label_ctx ~tags ~role label) ids)))
  ;;

  let release (type maybe_txn) (ctx : (maybe_txn, _) Veins.Ctx.t) ids =
    match Veins.Ctx.txn ctx with
    | No -> release_now ctx ids
    | Yes ->
      release_after_commit ctx ids;
      Lwt.return_unit
  ;;

  (* Requeued on failure: files that can't be deleted would otherwise fill
     every sweep's [limit] and keep the ones behind them from being swept. *)
  let sweep_file ctx id =
    let* deleted =
      delete_file ~action:"sweep the" ~delete_row:(Repo.delete_released ctx) id
    in
    let+ () =
      if deleted
      then Lwt.return_unit
      else
        Lwt.catch
          (fun () -> Repo.requeue_released ctx id)
          (fun exn ->
             warn ~action:"requeue the" id exn;
             Lwt.return_unit)
    in
    deleted
  ;;

  let sweep ctx ?(grace = default_grace) ?(limit = default_limit) () =
    let* claimed = Repo.claim_stale ctx ~grace in
    let* ids = Repo.released ctx ~limit in
    let+ outcomes = Lwt_list.map_s (sweep_file ctx) ids in
    let deleted = List.length (List.filter Fun.id outcomes) in
    { claimed; deleted; failed = List.length outcomes - deleted }
  ;;

  (* Lwt may defer the removal callback during nested resolution, so a
     finished job can linger in the table; waiting only for sleeping jobs
     avoids spinning. *)
  let rec flush () =
    match List.filter Lwt.is_sleeping (List.of_seq (Hashtbl.to_seq_values running)) with
    | [] -> Lwt.return_unit
    | jobs ->
      let* () = Lwt.join jobs in
      flush ()
  ;;
end
