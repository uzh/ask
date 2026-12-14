open Lwt.Syntax

module Make (Db : Veins.Pools_sig.Sig) = struct
  include Db

  let statements = ref 0

  let counted f =
    incr statements;
    f ()
  ;;

  let exec ctx request params = counted (fun () -> Db.exec ctx request params)
  let collect ctx request params = counted (fun () -> Db.collect ctx request params)
  let find ctx request params = counted (fun () -> Db.find ctx request params)
  let find_opt ctx request params = counted (fun () -> Db.find_opt ctx request params)

  let populate ~needs ctx table columns row_type rows =
    counted (fun () -> Db.populate ~needs ctx table columns row_type rows)
  ;;

  let query ~needs ctx f = counted (fun () -> Db.query ~needs ctx f)

  let count f =
    statements := 0;
    let+ value = f () in
    value, !statements
  ;;
end
