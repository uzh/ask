module T = Caqti.Template.Row_type
open Veins.Caqti_encoders

(* Row types of results never bind parameters, and those of parameters never
   decode a result. *)
let read_only _ = Error "read-only row type"
let write_only _ = Error "write-only row type"

let id (type a) (module M : Ask.Id.S with type t = a) : a T.t =
  T.custom
    ~encode:(fun id -> Ok (M.to_string id))
    ~decode:(fun s ->
      match M.of_string s with
      | Some id -> Ok id
      | None -> Error "not a dashed UUID")
    T.string
;;

let member_id = id (module Id.Member)
let handler_id = id (module Id.Handler)
let template_id = id (module Ask.Id.Template)
let questionnaire_id = id (module Ask.Id.Questionnaire)
let question_id = id (module Ask.Id.Question)

type handler_row =
  { id : Id.Handler.t
  ; member : Id.Member.t
  ; member_label : string
  ; created : Ptime.t
  ; updated : Ptime.t
  ; link : Handler.link option
  }

let handler_row =
  custom
    ~encode:read_only
    ~decode:
      (fun
        ( id
        , ( member
          , ( member_label
            , (created, (updated, (label, (questionnaire, (template, (linked, ())))))) )
          ) ) ->
      let link : Handler.link option =
        match label, questionnaire, template, linked with
        | Some label, Some questionnaire, Some template, Some linked ->
          Some { label; questionnaire; template; linked }
        | _ -> None
      in
      Ok { id; member; member_label; created; updated; link })
    Schema.
      [ handler_id
      ; member_id
      ; T.string
      ; T.ptime
      ; T.ptime
      ; T.option T.string
      ; T.option questionnaire_id
      ; T.option template_id
      ; T.option T.ptime
      ]
;;

let handler_key = T.t3 handler_id member_id T.string
let locked_questionnaire = T.t2 T.int questionnaire_id
let text_answer = T.t3 member_id question_id T.string

type link =
  { handler : int
  ; questionnaire : int
  ; label : string
  }

let link =
  custom
    ~encode:(fun { handler; questionnaire; label } ->
      Ok Data.[ handler; questionnaire; label ])
    ~decode:write_only
    Schema.[ T.int; T.int; T.string ]
;;
