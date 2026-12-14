(* expect: Id.Handler.t *)
(* ask's ids and the integrator's are different types. *)

let _ =
  Fixture_integrator.Handlers.find
    (Fixture_integrator.Db.label_ctx
       ~role:Fixture_integrator.reader
       Fixture_integrator.label)
    Fixture_integrator.questionnaire
;;
