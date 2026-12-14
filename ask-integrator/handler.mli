(** A handler: the questionnaires of one member, each under a label.

    A member has at most one handler per [member_label], and a questionnaire
    belongs to at most one handler, under one label. *)

(** A questionnaire linked under a label. *)
module Link : sig
  type t =
    { label : string (** Unique within the handler, compared exactly. *)
    ; questionnaire : Ask.Id.Questionnaire.t
    ; template : Ask.Id.Template.t (** The questionnaire's template. *)
    ; linked : Ptime.t (** When the link was made. *)
    }
  [@@deriving eq, show]
end

type t = private
  { id : Id.Handler.t
  ; member : Id.Member.t
  ; member_label : string (** [""] when the host uses none. *)
  ; links : Link.t list (** By label, ordered bytewise ([String.compare]). *)
  ; created : Ptime.t
  ; updated : Ptime.t (** Set by every change of the links. *)
  }
[@@deriving eq, show]

(** [create ~id ~member ~member_label ~created ~updated links] is a handler
    with [links] sorted by label. It stores and checks nothing.

    Internal to the integrator's repository and unit tests: hosts get
    handlers from {!Service.S}, hence the private [t] and the alert. A
    handler built here may name ids that no row has. *)
val create
  :  id:Id.Handler.t
  -> member:Id.Member.t
  -> member_label:string
  -> created:Ptime.t
  -> updated:Ptime.t
  -> Link.t list
  -> t
[@@alert
  integrator_internal
    "Handler.create is internal to ask-integrator: get handlers from the service, which \
     reads them from the database."]

(** [questionnaire label handler] is the questionnaire linked under [label],
    trimmed ({!Ask.Sanitize.label}) as stored labels are. *)
val questionnaire : string -> t -> Ask.Id.Questionnaire.t option

(** Whether the handler links the questionnaire, under any label. *)
val has_questionnaire : Ask.Id.Questionnaire.t -> t -> bool
