(** ask's operations on the host's pools and file storage.

    [Make (Db) (St)] gives the operations for one host: [Db] is the pool
    module whose contexts the host passes in, [St] the host's file storage.
    Apply it once per [Db].

    {b Errors.} Domain outcomes are [(_, Error.t) result]. Database failures
    pass through as veins' exceptions ([Veins.Error.Failed],
    [Veins.Error.Exn]), and so does whatever [St] raises, after ask has undone
    its uploads. Expected conflicts are found by probes under a lock before
    any write, so they never abort a host's transaction. The one database
    error ask catches is MariaDB's duplicate key in [Templates.create], which
    only undoes that statement: a concurrent create that took the id or the
    label after the probe is reported as [Template_exists] or
    [Template_label_taken] on both dialects. Only races on ids the caller
    chose ([?id] of [Questionnaires.instantiate], or two
    [Templates.add_question] of the same new question) can still raise a
    unique violation.

    {b Transactions.} An operation that writes more than once runs in one
    transaction: its own, or the context's when the context is one. Every
    [Error] is decided before the first write, so it leaves nothing behind,
    also in a host's transaction. [Questionnaires.answer] and
    [Maintenance.sweep] only run on a context that is not a transaction,
    which the compiler checks: they must commit on their own.

    {b Contexts and the storage.} ask never calls [St] while it holds a
    database connection. A caller that holds one ([Db.connection_ctx])
    around [Questionnaires.answer] or [Maintenance.sweep] would make a
    storage that shares the pool check out a second connection, and wait
    forever on a pool of one. Pass a label context ([Db.label_ctx]) to them.
    [Questionnaires.answer_texts] and [Questionnaires.delete] delete the
    files they remove right away on a context that is not a transaction, so
    the same holds for them; in a transaction, the deletes run in the
    background on a label context once it committed.

    {b Authorisation.} Ids are not capabilities ({!Id}): check ownership with
    [Questionnaires.find_file] and the integrator's lookups before acting on
    an id a client sent. *)

(** Where a stored file belongs. *)
type file_owner =
  { questionnaire : Id.Questionnaire.t
  ; question : Id.Question.t
  ; file : Answer.file
  }
[@@deriving eq, show]

(** What one [Maintenance.sweep] did. *)
type report =
  { claimed : int (** Uploads pending longer than the grace period, now released. *)
  ; deleted : int (** Released files deleted, with their ledger rows. *)
  ; failed : int (** Released files whose delete raised; their rows stay. *)
  }
[@@deriving eq, show]

module type S = sig
  (** The pools the contexts come from. *)
  module Db : Veins.Pools_sig.Sig

  module Templates : sig
    (** [create ctx ~label ()] stores a template without questions and returns
        its id, a fresh one unless [id] is given. The label is trimmed
        ({!Ask.Sanitize.label}); it must not be empty and must be unique, compared
        exactly.

        Errors: [Invalid_template] (lengths, encoding, an empty label),
        [Template_exists], [Template_label_taken]. *)
    val create
      :  (_, [> `Read | `Write ]) Veins.Ctx.t
      -> ?id:Id.Template.t
      -> label:string
      -> ?description:string
      -> unit
      -> (Id.Template.t, Error.t) result Lwt.t

    val find : (_, [> `Read ]) Veins.Ctx.t -> Id.Template.t -> Template.t option Lwt.t

    (** By label, compared exactly after trimming. *)
    val find_by_label : (_, [> `Read ]) Veins.Ctx.t -> string -> Template.t option Lwt.t

    (** [add_question ctx ~template ~order question] stores a new question and
        maps it into [template] at [order], required if [question.required]
        says so, in one transaction.

        Errors: [Invalid_question] ({!Ask.Question.check}, or an order below 0),
        [Template_not_found], [Question_exists] (the question id is used,
        by any template), [Question_order_taken]. *)
    val add_question
      :  (_, [> `Read | `Write ]) Veins.Ctx.t
      -> template:Id.Template.t
      -> order:int
      -> Question.t
      -> (unit, Error.t) result Lwt.t

    (** [set_required ctx ~template question required] sets whether the
        question must be answered in [template].

        Error: [Question_not_in_template]. *)
    val set_required
      :  (_, [> `Read | `Write ]) Veins.Ctx.t
      -> template:Id.Template.t
      -> Id.Question.t
      -> bool
      -> (unit, Error.t) result Lwt.t
  end

  module Questionnaires : sig
    (** [instantiate ctx template] stores an unanswered questionnaire of
        [template] and returns its id, a fresh one unless [id] is given.

        Errors: [Template_not_found], [Questionnaire_exists]. *)
    val instantiate
      :  (_, [> `Read | `Write ]) Veins.Ctx.t
      -> ?id:Id.Questionnaire.t
      -> Id.Template.t
      -> (Id.Questionnaire.t, Error.t) result Lwt.t

    (** One statement. *)
    val find
      :  (_, [> `Read ]) Veins.Ctx.t
      -> Id.Questionnaire.t
      -> Questionnaire.t option Lwt.t

    (** The questionnaires found, in the order of the ids, each once; unknown
        ids are left out. One statement per 64 distinct ids. *)
    val find_many
      :  (_, [> `Read ]) Veins.Ctx.t
      -> Id.Questionnaire.t list
      -> Questionnaire.t list Lwt.t

    type nonrec file_owner = file_owner =
      { questionnaire : Id.Questionnaire.t
      ; question : Id.Question.t
      ; file : Answer.file
      }

    (** Where a stored file belongs, for download routes: check that the
        client may see the questionnaire before serving the file. One
        statement. *)
    val find_file : (_, [> `Read ]) Veins.Ctx.t -> Id.Storage.t -> file_owner option Lwt.t

    (** [answer ctx ~required questionnaire inputs] validates [inputs] against
        the questionnaire's definitions, loaded here by id, stores the new
        files, then writes every answer in one transaction of its own. Text
        and file answers may be mixed. Files that answers no longer reference
        (replaced or cleared) are deleted after the commit.

        Validation follows {!Ask.Questionnaire.validate}; [required] says which
        questions that [inputs] don't list must already be answered. A blank
        text changes nothing; {!Ask.Answer_input.Clear} removes an answer.

        Pass a label context: see {b Contexts and the storage} above. When a
        write fails, or a storage upload raises, the files stored so far are
        deleted again and nothing is written.

        Errors: [Questionnaire_not_found], [Invalid_answers] (every problem
        at once), [Conflict] (a sweeper claimed an upload that took longer
        than its grace period: retry). *)
    val answer
      :  (Veins.Ctx.no_transaction, [> `Read | `Write ]) Veins.Ctx.t
      -> required:Questionnaire.required
      -> Id.Questionnaire.t
      -> (Id.Question.t * Answer_input.t) list
      -> (unit, Error.t) result Lwt.t

    (** {!answer} for text answers only, so it composes with any context,
        also the host's transaction. [Some text] answers with [text] (a blank
        one changes nothing), [None] removes the answer. A file that is
        removed is deleted after the transaction commits, and kept when it
        rolls back.

        In a host's transaction it may come after the host's reads: it
        plans against the answers as committed when it locked the
        questionnaire, not against the host's older snapshot. It takes no
        gap locks on the answers then, unless another writer committed to
        the same questionnaire since the host's first read (on MariaDB the
        reload is a locking read then).

        Errors: [Questionnaire_not_found], [Invalid_answers]. In a host's
        transaction, an [Error] has written nothing. *)
    val answer_texts
      :  (_, [> `Read | `Write ]) Veins.Ctx.t
      -> required:Questionnaire.required
      -> Id.Questionnaire.t
      -> (Id.Question.t * string option) list
      -> (unit, Error.t) result Lwt.t

    (** Deletes the questionnaires, their answers and their integrator links.
        Their files are deleted after the transaction commits (also the
        host's), and kept when it rolls back. Unknown ids are ignored. *)
    val delete
      :  (_, [> `Read | `Write ]) Veins.Ctx.t
      -> Id.Questionnaire.t list
      -> unit Lwt.t
  end

  module Maintenance : sig
    type nonrec report = report =
      { claimed : int
      ; deleted : int
      ; failed : int
      }

    val pp_report : Format.formatter -> report -> unit
    val show_report : report -> string

    (** [sweep ctx ()] deletes the files of uploads that never committed
        (pending longer than [grace], default 1 hour, on the database clock)
        and the files whose delete after a commit failed, up to [limit]
        (default 1000) of them, oldest first.

        Idempotent and safe on several instances at once. Recommended
        hourly, but not needed for correctness: without it, such files stay
        listed in [ask_storage_ledger]. [grace] must exceed the longest
        upload. Pass a label context: see {b Contexts and the storage}
        above. *)
    val sweep
      :  (Veins.Ctx.no_transaction, [> `Read | `Write ]) Veins.Ctx.t
      -> ?grace:Ptime.Span.t
      -> ?limit:int
      -> unit
      -> report Lwt.t

    (** Waits for the file deletes that run in the background after a host's
        transaction committed, also those that start while it waits: for a
        graceful shutdown, and for tests. *)
    val flush : unit -> unit Lwt.t
  end
end

module Make (Db : Veins.Pools_sig.Sig) (_ : Storage.S) : S with module Db = Db
