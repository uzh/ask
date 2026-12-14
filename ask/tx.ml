open Lwt.Syntax

exception Abort of Error.t

module Make (Db : Veins.Pools_sig.Sig) = struct
  let run ctx f =
    Lwt.catch
      (fun () ->
         let+ value =
           Db.with_transaction ctx (fun tx ->
             let* result = f tx in
             match result with
             | Ok value -> Lwt.return value
             | Error error -> Lwt.fail (Abort error))
         in
         Ok value)
      (function
        | Abort error -> Lwt.return_error error
        | exn -> Lwt.reraise exn)
  ;;
end
