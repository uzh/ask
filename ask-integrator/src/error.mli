(** Domain errors of the integrator.

    The integrator raises no exception of its own: domain outcomes are
    [(_, t) result]. Database failures pass through as veins' errors. *)

type t =
  | Handler_not_found of Id.Handler.t
  | Handler_exists of
      { member : Id.Member.t
      ; member_label : string
      }
  (** The member already has a handler under [member_label], or the id
      passed to [create] is taken (then the error names the handler that
      has it). *)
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
  (** [find_or_create]: the handler links [label] to a questionnaire of
      another template than [expected]. *)
  | Questionnaire_not_found of Ask.Id.Questionnaire.t
  | Questionnaire_linked of Ask.Id.Questionnaire.t
  (** A questionnaire belongs to one handler under one label: it is linked
      already, or a call lists it twice. *)
  | Ask of Ask.Error.t (** An error of the ask operation the integrator ran. *)
[@@deriving eq, show]
