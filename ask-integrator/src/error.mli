(** Domain errors of the integrator, returned as [(_, t) result]; it raises
    no exception of its own. Database failures pass through as veins'
    errors. *)

type t =
  | Handler_not_found of Id.Handler.t
  | Handler_exists of
      { member : Id.Member.t
      ; member_label : string
      }
  (** The member already has a handler under [member_label], or [create]'s
      id is taken (then it names that id's handler). *)
  | Invalid_label of string
  (** Empty after trimming (a questionnaire label), longer than 255 code
      points, or not valid UTF-8 (U+0000 counts as invalid). *)
  | Label_taken of string
  (** The handler already links a questionnaire under this label, or a call
      lists the label twice. *)
  | Label_not_found of string
  | Template_mismatch of
      { label : string
      ; expected : Ask.Id.Template.t
      }
  (** [find_or_create]: [label] links a questionnaire of a template other
      than [expected]. *)
  | Questionnaire_not_found of Ask.Id.Questionnaire.t
  | Questionnaire_linked of Ask.Id.Questionnaire.t
  (** Linked already, or listed twice in one call. *)
  | Ask of Ask.Error.t (** From an ask operation the integrator ran. *)
[@@deriving eq, show]
