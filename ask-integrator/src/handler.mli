(** A handler: the questionnaires of one member, each under a label.

    A member has at most one handler per [member_label], and a questionnaire
    belongs to at most one handler, under one label. *)

type link =
  { label : string (** Unique within the handler, compared exactly. *)
  ; questionnaire : Ask.Id.Questionnaire.t
  ; template : Ask.Id.Template.t (** The questionnaire's template. *)
  ; linked : Ptime.t (** When the link was made. *)
  }
[@@deriving eq, show]

type t = private
  { id : Id.Handler.t
  ; member : Id.Member.t
  ; member_label : string (** [""] when the host uses none. *)
  ; links : link list (** By label, ordered bytewise ([String.compare]). *)
  ; created : Ptime.t
  ; updated : Ptime.t (** Set by every change of the links. *)
  }
[@@deriving eq, show]

(** [create ~id ~member ~member_label ~created ~updated links] is a handler
    with [links] sorted by label. It builds the read model; it stores nothing
    and checks nothing.

    It is the integrator's own constructor, for its repository and its unit
    tests. A host gets handlers from {!Service.S} only, which is why [t] is
    private; a handler built here may name ids that no row has. The alert
    makes a host's use of it visible. *)
val create
  :  id:Id.Handler.t
  -> member:Id.Member.t
  -> member_label:string
  -> created:Ptime.t
  -> updated:Ptime.t
  -> link list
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
