(** The integrator's operations: handlers that link a member's questionnaires
    under labels.

    [Make (Ask_service)] runs on [Ask_service]'s pools and calls its
    operations, so the integrator always works on the same instance as the
    host's ask. Apply it once per ask instance.

    {b Errors.} Domain outcomes are [(_, Error.t) result]; an error of an ask
    operation the integrator ran is [Error.Ask]. Database failures pass
    through as veins' exceptions. The integrator catches no database error:
    conflicts are found by probes under a lock, or by inserts that don't
    raise, before any write. Only races between calls that choose the same
    new handler id or member key ([create]) can still raise.

    {b Locks before reads.} An operation that writes takes its row locks
    before it reads, so its probes see what concurrent writers committed.
    In a host transaction that read before it called the integrator, on
    MariaDB (REPEATABLE READ keeps the snapshot of the transaction's first
    read) or on PostgreSQL above READ COMMITTED, the probes read that older
    snapshot and can miss a change committed since. A conflicting write then
    raises veins' unique-violation error instead of returning the typed
    error, [find_or_create] can return [Handler_not_found] for a handler
    created concurrently, and [delete] keeps a questionnaire linked since.
    The integrator's own transactions, and a host transaction whose first
    read is the integrator's, are not affected.

    {b Transactions.} An operation that writes runs in one transaction: its
    own, or the context's when the context is one. Every [Error] is decided
    before the first write, so it leaves nothing behind, also in a host's
    transaction. Operations that delete questionnaires delete their files
    after the transaction commits, in the background ([Ask_service]'s
    [Maintenance.flush] waits for them).

    {b Labels.} Labels are trimmed ({!Ask.Sanitize.label}) and compared
    exactly. A questionnaire label must not be empty; a member label may be
    [""] (none). Both are at most 255 code points of valid UTF-8, or
    [Invalid_label].

    {b Authorisation.} Ids are not capabilities: check that a client may act
    on a questionnaire with [find_by_questionnaire] or
    {!Handler.has_questionnaire} before acting on an id it sent. *)

module type S = sig
  (** The ask instance the integrator runs on, and whose pools it uses. *)
  module Ask_service : Ask.S

  (** [find_or_create ctx ~member ~member_label ~templates] is the member's
      handler under [member_label], with a questionnaire of each template of
      [templates] linked under its label: one statement when they all exist
      and [ctx] is not a transaction. Otherwise, in one transaction, it
      creates the handler if it is missing, locks it, and instantiates and
      links only the labels still missing then, so concurrent calls create
      one handler and one questionnaire per label. In a transaction [ctx] it
      always takes this second path, so that its first read follows the
      handler's lock.

      Errors: [Invalid_label], [Label_taken] (a label listed twice),
      [Ask (Template_not_found _)], [Template_mismatch] (a label links a
      questionnaire of another template). *)
  val find_or_create
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> member:Id.Member.t
    -> member_label:string
    -> templates:(string * Ask.Id.Template.t) list
    -> (Handler.t, Error.t) result Lwt.t

  (** [create ctx ~member ~member_label links] stores a handler, a fresh one
      unless [id] is given, linking each questionnaire of [links] under its
      label.

      Errors: [Invalid_label], [Label_taken] (a label listed twice),
      [Questionnaire_not_found], [Questionnaire_linked] (linked already, or
      listed twice), [Handler_exists]. *)
  val create
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> ?id:Id.Handler.t
    -> member:Id.Member.t
    -> member_label:string
    -> (string * Ask.Id.Questionnaire.t) list
    -> (Handler.t, Error.t) result Lwt.t

  (** One statement. *)
  val find : (_, [> `Read ]) Veins.Ctx.t -> Id.Handler.t -> Handler.t option Lwt.t

  (** One statement. *)
  val find_by_member
    :  (_, [> `Read ]) Veins.Ctx.t
    -> Id.Member.t
    -> member_label:string
    -> Handler.t option Lwt.t

  (** The handlers found, in the order of the members, each once. One
      statement per 64 distinct members. *)
  val find_by_members
    :  (_, [> `Read ]) Veins.Ctx.t
    -> Id.Member.t list
    -> member_label:string
    -> Handler.t list Lwt.t

  (** The handler that links a questionnaire (there is at most one), for
      authorisation. One statement. *)
  val find_by_questionnaire
    :  (_, [> `Read ]) Veins.Ctx.t
    -> Ask.Id.Questionnaire.t
    -> Handler.t option Lwt.t

  (** The handler's questionnaires with their labels, in the order of
      [handler.links]: one [Questionnaires.find_many]. A questionnaire
      deleted since the handler was read is left out. *)
  val questionnaires
    :  (_, [> `Read ]) Veins.Ctx.t
    -> Handler.t
    -> (string * Ask.Questionnaire.t) list Lwt.t

  (** The questionnaire a member links under [questionnaire_label]. Two
      statements. *)
  val find_questionnaire
    :  (_, [> `Read ]) Veins.Ctx.t
    -> Id.Member.t
    -> member_label:string
    -> questionnaire_label:string
    -> Ask.Questionnaire.t option Lwt.t

  (** {!find_questionnaire} for many members, in the order of the members,
      each once; members without one are left out. Two statements per 64
      distinct members. *)
  val find_questionnaires
    :  (_, [> `Read ]) Veins.Ctx.t
    -> Id.Member.t list
    -> member_label:string
    -> questionnaire_label:string
    -> (Id.Member.t * Ask.Questionnaire.t) list Lwt.t

  (** The text answers to [questions] in the questionnaire each member links
      under [questionnaire_label], ordered by member, then by question, as
      listed. Unanswered questions and file answers are left out. One
      statement per 64 distinct members. *)
  val text_answers
    :  (_, [> `Read ]) Veins.Ctx.t
    -> Id.Member.t list
    -> member_label:string
    -> questionnaire_label:string
    -> questions:Ask.Id.Question.t list
    -> (Id.Member.t * Ask.Id.Question.t * string) list Lwt.t

  (** [link ctx handler ~label questionnaire] links the questionnaire under
      [label] and returns the handler as it is now.

      Errors: [Invalid_label], [Handler_not_found], [Label_taken],
      [Questionnaire_not_found], [Questionnaire_linked]. *)
  val link
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> Id.Handler.t
    -> label:string
    -> Ask.Id.Questionnaire.t
    -> (Handler.t, Error.t) result Lwt.t

  (** [relabel ctx handler ~from ~to_] renames a link and returns the handler
      as it is now. Renaming a link to its own label changes nothing.

      Errors: [Invalid_label] ([to_]), [Handler_not_found],
      [Label_not_found] ([from]), [Label_taken] ([to_]). *)
  val relabel
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> Id.Handler.t
    -> from:string
    -> to_:string
    -> (Handler.t, Error.t) result Lwt.t

  (** [unlink ctx handler ~label] removes a link and returns the handler as
      it is now. With [delete_questionnaire] (default false), it deletes the
      questionnaire too, with its answers and their files.

      Errors: [Handler_not_found], [Label_not_found]. *)
  val unlink
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> ?delete_questionnaire:bool
    -> Id.Handler.t
    -> label:string
    -> (Handler.t, Error.t) result Lwt.t

  (** Deletes the handler and its links and, unless [keep_questionnaires]
      (default false), its questionnaires with their answers and files.

      Error: [Handler_not_found]. *)
  val delete
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> ?keep_questionnaires:bool
    -> Id.Handler.t
    -> (unit, Error.t) result Lwt.t
end

module Make (Ask_service : Ask.S) : S with module Ask_service = Ask_service
