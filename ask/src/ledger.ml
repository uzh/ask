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

  (* The background releases of this instance, so that [flush] can wait for
     them. A job removes itself when it ends. *)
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

  (* Deletes the file, then the row [delete_row] removes. The row goes only
     once the file is gone, so a failure at any point leaves the row for the
     sweeper. Compensation and releases run after the outcome that matters is
     decided, so a failure here is logged, never raised. *)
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

  (* Only files whose pending row is still there are deleted. A write that
     raised may still have committed (a COMMIT whose reply was lost), and then
     its answers reference the files and their rows are gone. Removing the rows
     waits for a transaction that still holds them, so the claim sees the
     outcome. The claimed files are recorded as released in the same
     transaction, so a failed delete leaves a row for the sweeper. *)
  let discard ctx ids =
    match ids with
    | [] -> Lwt.return_unit
    | ids ->
      let* claimed =
        Db.with_transaction ctx (fun tx ->
          let* claimed = Repo.activate tx ids in
          let+ () = add_released tx claimed in
          claimed)
      in
      release_now ctx claimed
  ;;

  let track start =
    let key = !next_job in
    incr next_job;
    (* The job never fails: [delete_file] catches everything. The guard keeps
       Lwt's async exception hook, which exits by default, out of reach. *)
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

  let sweep ctx ?(grace = default_grace) ?(limit = default_limit) () =
    let* claimed = Repo.claim_stale ctx ~grace in
    let* ids = Repo.released ctx ~limit in
    let+ outcomes = release_ids ctx ids in
    let deleted = List.length (List.filter Fun.id outcomes) in
    { claimed; deleted; failed = List.length outcomes - deleted }
  ;;

  (* A finished job can still be in the table: Lwt may defer the callback
     that removes it while promises resolve one inside another. Waiting only
     for the jobs still running keeps this from spinning. *)
  let rec flush () =
    match List.filter Lwt.is_sleeping (List.of_seq (Hashtbl.to_seq_values running)) with
    | [] -> Lwt.return_unit
    | jobs ->
      let* () = Lwt.join jobs in
      flush ()
  ;;
end
