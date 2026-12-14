type t =
  | Handler_not_found of Id.Handler.t
  | Handler_exists of
      { member : Id.Member.t
      ; member_label : string
      }
  | Invalid_label of string
  | Label_taken of string
  | Label_not_found of string
  | Template_mismatch of
      { label : string
      ; expected : Ask.Id.Template.t
      }
  | Questionnaire_not_found of Ask.Id.Questionnaire.t
  | Questionnaire_linked of Ask.Id.Questionnaire.t
  | Ask of Ask.Error.t
[@@deriving eq, show]
