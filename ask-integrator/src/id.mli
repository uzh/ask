(** Typed ids of the integrator, with the interface of {!Ask.Id.S}.

    Ids are not capabilities: [create] uses a non-cryptographic generator,
    and knowing an id grants nothing. Check ownership with
    [find_by_questionnaire] and [Handler.has_questionnaire]. *)

(** Whoever the questionnaires belong to, for example QLU's user uuid. Parse
    it with [of_string] where it enters the program. *)
module Member : Ask.Id.S

(** A handler: one member's set of labelled questionnaires. *)
module Handler : Ask.Id.S
