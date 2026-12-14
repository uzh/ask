(* expect: Ask.Id.Questionnaire.t *)
(* Ids of different kinds are different types. *)

let _ =
  Fixture.Ask_service.Questionnaires.find
    (Fixture.Db.label_ctx ~role:Fixture.reader Fixture.label)
    Fixture.template
;;
