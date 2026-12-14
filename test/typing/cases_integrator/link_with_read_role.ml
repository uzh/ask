(* expect: does not allow tag(s) *)
(* A role that may only read can't link a questionnaire. *)

let _ =
  Fixture_integrator.Handlers.link
    (Fixture_integrator.Db.label_ctx
       ~role:Fixture_integrator.reader
       Fixture_integrator.label)
    Fixture_integrator.handler
    ~label:"a"
    Fixture_integrator.questionnaire
;;
