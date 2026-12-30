(** ask's statements on the host's pools.

    Functions run their statements in sequence on the given context and decide
    nothing: probes return what they found, and the service turns that into
    domain errors. Database failures raise veins' errors. Functions that lock
    need a transaction context, since outside one a lock ends with its
    statement. Lookups by many ids send one statement per {!Bucket.chunks}
    chunk. *)

(** A stored questionnaire, with the internal ids its answers are written
    with. *)
type loaded =
  { questionnaire : Questionnaire.t
  ; id : int (** Internal id of the questionnaire row. *)
  ; template : int (** Internal id of its template. *)
  ; version : int
    (** Commits that changed its answers, as of the read (see
        {!Make.bump_version}). *)
  ; mappings : int Id.Question.Map.t (** Each question's internal mapping id. *)
  }

(** What {!probe_question} found. *)
type question_probe =
  { question_exists : bool (** The id is used, in any template. *)
  ; order_taken : bool (** The template has a question at that order. *)
  }

module Make (_ : Veins.Pools_sig.Sig) : sig
  (** {1 Templates} *)

  (** The templates using [id] or [label] (exactly), as [(id, label)]. *)
  val probe_template
    :  (_, [> `Read ]) Veins.Ctx.t
    -> Id.Template.t
    -> label:string
    -> (Id.Template.t * string) list Lwt.t

  (** {!probe_template} as a locking read, which sees the latest committed
      rows on both dialects: tells why {!insert_template} wrote nothing. *)
  val probe_template_latest
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> Id.Template.t
    -> label:string
    -> (Id.Template.t * string) list Lwt.t

  (** Inserts a template and returns its internal id. [None] when the id or
      label was taken meanwhile (nothing written, the transaction still
      usable): {!probe_template_latest} tells which. *)
  val insert_template
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> Id.Template.t
    -> label:string
    -> description:string option
    -> int option Lwt.t

  val find_template
    :  (_, [> `Read ]) Veins.Ctx.t
    -> Id.Template.t
    -> Template.t option Lwt.t

  (** By exact label. *)
  val find_template_by_label
    :  (_, [> `Read ]) Veins.Ctx.t
    -> string
    -> Template.t option Lwt.t

  (** Locks the template row ([FOR UPDATE]), serialising the writers of its
      mappings; returns its internal id. *)
  val lock_template
    :  (Veins.Ctx.transaction, [> `Read | `Write ]) Veins.Ctx.t
    -> Id.Template.t
    -> int option Lwt.t

  (** Whether [id] is used, and whether [template] (internal id) has a
      question at [order]. *)
  val probe_question
    :  (_, [> `Read ]) Veins.Ctx.t
    -> template:int
    -> Id.Question.t
    -> order:int
    -> question_probe Lwt.t

  (** Inserts the question's definition ([required] is the mapping's) and
      returns its internal id. *)
  val insert_question : (_, [> `Read | `Write ]) Veins.Ctx.t -> Question.t -> int Lwt.t

  (** Maps a question (internal id) into a template (internal id) at
      [order]. *)
  val insert_mapping
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> template:int
    -> question:int
    -> order:int
    -> required:bool
    -> unit Lwt.t

  (** The internal id of the question's mapping into the template, if any. *)
  val find_mapping
    :  (_, [> `Read ]) Veins.Ctx.t
    -> template:Id.Template.t
    -> Id.Question.t
    -> int option Lwt.t

  (** Sets [required] on a mapping (internal id). *)
  val set_required
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> mapping:int
    -> bool
    -> unit Lwt.t

  (** {1 Questionnaires} *)

  val questionnaire_exists
    :  (_, [> `Read ]) Veins.Ctx.t
    -> Id.Questionnaire.t
    -> bool Lwt.t

  (** Inserts the questionnaire [id] of [template] and returns its internal
      id; [None] when the template doesn't exist (nothing written). *)
  val insert_questionnaire
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> Id.Questionnaire.t
    -> template:Id.Template.t
    -> int option Lwt.t

  (** A plain read: in a transaction it sees the read view, which on MariaDB
      may predate a lock taken since (see {!load_locked}). *)
  val load : (_, [> `Read ]) Veins.Ctx.t -> Id.Questionnaire.t -> loaded option Lwt.t

  (** The questionnaires found, in the order of [ids], each once: one
      statement per 64 distinct ids. *)
  val load_many
    :  (_, [> `Read ]) Veins.Ctx.t
    -> Id.Questionnaire.t list
    -> loaded list Lwt.t

  (** {!load} for a transaction holding the questionnaire's lock
      ({!lock_questionnaire}): reads the latest committed rows on both
      dialects. On MariaDB its gap locks can deadlock writers of other
      questionnaires, so a writer uses it only when {!load} returned a version
      other than the lock's (see [Sql.load_locked]). *)
  val load_locked
    :  (Veins.Ctx.transaction, [> `Read | `Write ]) Veins.Ctx.t
    -> Id.Questionnaire.t
    -> loaded option Lwt.t

  (** Locks the questionnaire row ([FOR UPDATE]), serialising every writer of
      its answers; returns its internal ids and latest committed version. *)
  val lock_questionnaire
    :  (Veins.Ctx.transaction, [> `Read | `Write ]) Veins.Ctx.t
    -> Id.Questionnaire.t
    -> Rows.locked option Lwt.t

  (** Increments a questionnaire's version (internal id) and sets [updated].
      A transaction writing its answers under {!lock_questionnaire} calls it
      once before committing, so a reader that finds the version it locked
      knows its plain read is current. *)
  val bump_version
    :  (Veins.Ctx.transaction, [> `Read | `Write ]) Veins.Ctx.t
    -> int
    -> unit Lwt.t

  (** The questionnaire and question a stored file answers. *)
  val find_file
    :  (_, [> `Read ]) Veins.Ctx.t
    -> Id.Storage.t
    -> Rows.file_owner option Lwt.t

  (** Writes the answer to one question, replacing the stored one (one
      upsert). An unchanged value keeps [updated]. A replaced file is not
      released here: the caller records it with {!insert_released}. *)
  val upsert_answer : (_, [> `Read | `Write ]) Veins.Ctx.t -> Rows.answer -> unit Lwt.t

  (** Deletes the answer to one question (internal ids) by the full key of
      [ask_answers_one_per_question]. *)
  val delete_answer
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> questionnaire:int
    -> template:int
    -> mapping:int
    -> unit Lwt.t

  (** Locks the questionnaires ([FOR UPDATE]) and returns how many exist. *)
  val lock_questionnaires
    :  (Veins.Ctx.transaction, [> `Read | `Write ]) Veins.Ctx.t
    -> Id.Questionnaire.t list
    -> int Lwt.t

  (** Records the files of the questionnaires' answers as [released] and
      returns them. Run it after {!lock_questionnaires} and before
      {!delete_questionnaires}, in the same transaction. *)
  val release_questionnaire_files
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> Id.Questionnaire.t list
    -> Id.Storage.t list Lwt.t

  (** Deletes the questionnaires; their answers and integrator links go with
      them. *)
  val delete_questionnaires
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> Id.Questionnaire.t list
    -> unit Lwt.t

  (** {1 Storage ledger} *)

  (** Records a file about to be uploaded. *)
  val insert_pending : (_, [> `Read | `Write ]) Veins.Ctx.t -> Id.Storage.t -> unit Lwt.t

  (** Records a file no committed answer will reference. *)
  val insert_released : (_, [> `Read | `Write ]) Veins.Ctx.t -> Id.Storage.t -> unit Lwt.t

  (** Removes the [pending] rows of [ids] and returns the ids whose row it
      removed: fewer than [ids] means the sweeper claimed some. *)
  val activate
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> Id.Storage.t list
    -> Id.Storage.t list Lwt.t

  val delete_released : (_, [> `Read | `Write ]) Veins.Ctx.t -> Id.Storage.t -> unit Lwt.t

  (** Marks the [pending] rows created more than [grace] ago (on the
      database clock) [released], and returns how many. A negative [grace]
      counts as zero. *)
  val claim_stale
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> grace:Ptime.Span.t
    -> int Lwt.t

  (** Moves a [released] file to the back of {!released}'s order. *)
  val requeue_released
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> Id.Storage.t
    -> unit Lwt.t

  (** The [limit] [released] files that were released or requeued the longest
      ago. *)
  val released : (_, [> `Read ]) Veins.Ctx.t -> limit:int -> Id.Storage.t list Lwt.t
end
