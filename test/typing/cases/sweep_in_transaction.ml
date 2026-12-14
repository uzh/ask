(* expect: Ctx.transaction *)
(* The sweeper deletes files, which must not happen before a commit. *)

let _ =
  Fixture.Db.transaction_ctx ~role:Fixture.writer Fixture.label (fun ctx ->
    Fixture.Ask_service.Maintenance.sweep ctx ())
;;
