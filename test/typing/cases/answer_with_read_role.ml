(* expect: does not allow tag(s) *)
(* A role that may only read can't answer. *)

let _ =
  Fixture.Ask_service.Questionnaires.answer
    (Fixture.Db.label_ctx ~role:Fixture.reader Fixture.label)
    ~required:`Listed
    Fixture.questionnaire
    []
;;
