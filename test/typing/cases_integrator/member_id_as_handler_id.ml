(* expect: Id.Handler.t *)
(* A member id (e.g. a user's uuid) is not a handler id. *)

let _ =
  Fixture_integrator.Handlers.find
    (Fixture_integrator.Db.label_ctx
       ~role:Fixture_integrator.reader
       Fixture_integrator.label)
    Fixture_integrator.member
;;
