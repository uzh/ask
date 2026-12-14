exception Injected

module Make (Db : Veins.Pools_sig.Sig) = struct
  include Db

  (* The number of statements still to run before the one that fails. *)
  let remaining : int option ref = ref None
  let fail_at n = remaining := Some n

  let guarded f =
    match !remaining with
    | Some 1 ->
      remaining := None;
      Lwt.fail Injected
    | Some n ->
      remaining := Some (n - 1);
      f ()
    | None -> f ()
  ;;

  let exec ctx request params = guarded (fun () -> Db.exec ctx request params)
  let collect ctx request params = guarded (fun () -> Db.collect ctx request params)
  let find ctx request params = guarded (fun () -> Db.find ctx request params)
  let find_opt ctx request params = guarded (fun () -> Db.find_opt ctx request params)

  let populate ~needs ctx table columns row_type rows =
    guarded (fun () -> Db.populate ~needs ctx table columns row_type rows)
  ;;

  let query ~needs ctx f = guarded (fun () -> Db.query ~needs ctx f)

  (* Whether the next transaction commits and then raises. *)
  let commit_reply_lost = ref false
  let lose_commit_reply () = commit_reply_lost := true

  let disarm () =
    remaining := None;
    commit_reply_lost := false
  ;;

  let with_transaction ctx f =
    let open Lwt.Syntax in
    let* value = Db.with_transaction ctx f in
    if !commit_reply_lost
    then (
      commit_reply_lost := false;
      Lwt.fail Injected)
    else Lwt.return value
  ;;
end
