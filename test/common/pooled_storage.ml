open Lwt.Syntax

exception Injected of string

type stored =
  { filename : string
  ; size : int
  ; mime : string
  ; base64 : string
  }

module type POOL = sig
  val label : Veins.Label.t
  val login : Veins.Login.t
end

module Make (Db : Veins.Pools_sig.Sig) (Pool : POOL) = struct
  module Files = Hashtbl.Make (struct
      type t = Ask.Id.Storage.t

      let equal = Ask.Id.Storage.equal
      let hash id = Hashtbl.hash (Ask.Id.Storage.to_string id)
    end)

  let files : stored Files.t = Files.create 16
  let attempted = ref []
  let upload_failure : int option ref = ref None
  let delete_failure = ref false
  let undeletable : Ask.Id.Storage.t list ref = ref []
  let hook : (Ask.Id.Storage.t -> unit Lwt.t) option ref = ref None

  let reset () =
    Files.reset files;
    attempted := [];
    upload_failure := None;
    delete_failure := false;
    undeletable := [];
    hook := None
  ;;

  let objects () =
    Files.to_seq_keys files |> List.of_seq |> List.sort Ask.Id.Storage.compare
  ;;

  let find id = Files.find_opt files id
  let uploads_attempted () = List.rev !attempted
  let fail_next_upload ?(after = 0) () = upload_failure := Some after
  let fail_next_delete () = delete_failure := true
  let fail_deletes_of ids = undeletable := ids
  let on_upload f = hook := Some f

  (* Runs [f] holding a pool connection; [f]'s exceptions pass through. *)
  let with_connection f =
    let* result =
      Db.Pool.use ~login:Pool.login Pool.label (fun (_ : Caqti_lwt.connection) ->
        let+ value = f () in
        Ok value)
    in
    match result with
    | Ok value -> Lwt.return value
    | Error error -> Lwt.fail (Caqti.Error.Exn error)
  ;;

  let store ~id ~filename ~size ~mime ~base64 () =
    match !upload_failure with
    | Some 0 ->
      upload_failure := None;
      Lwt.fail (Injected ("upload of " ^ Ask.Id.Storage.to_string id))
    | Some after ->
      upload_failure := Some (after - 1);
      Files.replace files id { filename; size; mime; base64 };
      Lwt.return_unit
    | None ->
      Files.replace files id { filename; size; mime; base64 };
      Lwt.return_unit
  ;;

  let upload ~id ~filename ~size ~mime ~base64 =
    attempted := id :: !attempted;
    let* () = with_connection (store ~id ~filename ~size ~mime ~base64) in
    match !hook with
    | None -> Lwt.return_unit
    | Some f ->
      hook := None;
      f id
  ;;

  let remove id () =
    if List.exists (Ask.Id.Storage.equal id) !undeletable
    then Lwt.fail (Injected ("delete of " ^ Ask.Id.Storage.to_string id))
    else if !delete_failure
    then (
      delete_failure := false;
      Lwt.fail (Injected ("delete of " ^ Ask.Id.Storage.to_string id)))
    else (
      Files.remove files id;
      Lwt.return_unit)
  ;;

  let delete id = with_connection (remove id)
end
