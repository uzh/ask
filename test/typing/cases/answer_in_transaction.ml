(* expect: Ctx.transaction *)
(* [answer] commits its pending uploads on their own, so it must not join a
   transaction. *)

let _ =
  Fixture.Db.transaction_ctx ~role:Fixture.writer Fixture.label (fun ctx ->
    Fixture.Ask_service.Questionnaires.answer
      ctx
      ~required:`Listed
      Fixture.questionnaire
      [])
;;
