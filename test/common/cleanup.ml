module T = Caqti.Templater.T

(* The integrator's tables refer to ask's, so their rows go first. *)
let tables = Ask_integrator.Migration.tables @ Ask.Migration.tables

(* Table names come from the source, not from input: safe to splice. *)
let deletes =
  List.map
    (fun table ->
       Caqti.Templater.static T.(unit -->. unit) ("DELETE FROM " ^ table)
       |> Veins.Request.create ~needs:Ask.Needs.write)
    tables
;;

module Make (Db : Veins.Pools_sig.Sig) = struct
  let run () =
    Db.connection_ctx ~role:Setup.writer Setup.label (fun ctx ->
      Lwt_list.iter_s (fun delete -> Db.exec ctx delete ()) deletes)
  ;;
end
