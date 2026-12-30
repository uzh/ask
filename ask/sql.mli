(** ask's SQL texts, per {!Veins.Dialect.kind}.

    [Requests] makes them static requests, rendered once per connection's
    dialect. Parameters are [?]. UUID columns are only selected or returned
    through {!Veins.Dialect.uuid_select_fragment} and compared or written
    through {!Veins.Dialect.uuid_value_fragment}: on MariaDB they are
    [BINARY(16)], and a raw value would reach the decoder as 16 bytes. The
    unit test [sql_uuid_columns_wrapped] checks every text in {!all}.

    Every UPDATE sets [updated] itself, since PostgreSQL has no [ON UPDATE]
    clause. *)

type t = Veins.Dialect.kind -> string

(** [in_list kind n]: [n] comma-separated UUID placeholders for an IN list,
    [n] one of {!Bucket.sizes}. *)
val in_list : Veins.Dialect.kind -> int -> string

(** {1 Templates} *)

(** The templates whose id or label is taken. Parameters: id, label. Rows: id,
    label. *)
val template_probe : t

(** {!template_probe} as a locking read: it returns the latest committed rows
    also on MariaDB, whose plain reads keep the first snapshot. *)
val template_probe_latest : t

(** Inserts a template. Parameters: id, label, description. Row: the internal
    id. On a conflict PostgreSQL returns no row ([ON CONFLICT DO NOTHING]) and
    the transaction stays usable; MariaDB raises a duplicate-key error that
    undoes only the statement (the repository turns it into no row). *)
val template_insert : t

(** A template with its questions, by id: one row per question, by order, or
    one row with NULL question columns when it has none. Parameter: id. Rows:
    id, label, description, then the question columns of {!load}. *)
val template_find : t

(** {!template_find} by exact label. Parameter: label. *)
val template_find_by_label : t

(** Locks a template row, serialising the writers of its question mappings.
    Parameter: id. Row: the internal id. *)
val template_lock : t

(** Whether a question id exists at all, and whether a template has a
    question at an order. Parameters: question id, internal template id,
    order. Row: two booleans. *)
val question_probe : t

(** Inserts a question. Parameters: id, text, label, help text, default
    value, regex, type, maximum file size, MIME types, options, allow_other.
    Row: the internal id. *)
val question_insert : t

(** Maps a question into a template. Parameters: mapping id, internal
    template id, internal question id, order, required. *)
val mapping_insert : t

(** The mapping of a question in a template. Parameters: template id,
    question id. Row: the internal mapping id. *)
val mapping_find : t

(** Sets [required] on a mapping. Parameters: required, internal mapping id.
    MariaDB 10.6 lacks [UPDATE … RETURNING], so {!mapping_find} finds the
    mapping first. *)
val mapping_set_required : t

(** {1 Questionnaires} *)

(** Whether a questionnaire id exists. Parameter: id. Row: a boolean. *)
val questionnaire_exists : t

(** Inserts a questionnaire of a template. Parameters: questionnaire id,
    template id. Row: the internal id; none, and nothing written, when the
    template doesn't exist. *)
val questionnaire_insert : t

(** Questionnaires with their template, questions and answers: one row per
    question (one with NULL question columns for a template without
    questions), by questionnaire and question order. Parameters: [n]
    questionnaire ids ({!in_list}). Columns:

    - questionnaire: internal id, internal template id, version, id,
      template id, label, description;
    - question: mapping id, order, question id, label, help text, text,
      required, default value, regex, type, maximum file size, MIME types,
      options, allow_other (NULLs read as the column defaults: required
      false, regex [.+], type text, allow_other false);
    - answer: text, storage id, filename, size, MIME type. *)
val load : int -> t

(** {!load} of one questionnaire, reading the latest committed rows: for a
    transaction that holds the questionnaire's lock but whose plain read was
    stale. MariaDB adds [LOCK IN SHARE MODE], as a locking read ignores the
    transaction's read view. PostgreSQL adds nothing: under READ COMMITTED
    each statement takes a fresh snapshot, here after the lock. Parameter: id.

    {b Writers don't read with this by default.} On MariaDB under REPEATABLE
    READ it takes shared next-key locks on the answers' unique index,
    including the gaps where a questionnaire has no answer yet. Writers of
    different questionnaires then wait for each other's inserts there, and
    InnoDB aborts one with a deadlock (errno 1213). So a writer locks with
    {!questionnaire_lock} and reads with the plain {!load}, whose read view
    starts after the lock unless a host's transaction read before. The lock's
    [version] tells the cases apart; only a stale plain read falls back to
    this one, gap locks and all. *)
val load_locked : t

(** Locks a questionnaire row, serialising every writer of its answers. As a
    locking read it sees the latest committed version on both dialects.
    Parameter: id. Row: internal id, internal template id, version. *)
val questionnaire_lock : t

(** Increments a questionnaire's [version] and sets [updated]. Every
    transaction that writes [ask_answers] holds {!questionnaire_lock} and bumps
    once before committing, so an unchanged [version] means unchanged answers.
    Deleting a questionnaire needs no bump: a later lock finds no row.
    Parameter: internal id. *)
val questionnaire_bump : t

(** Where a stored file belongs. Parameter: storage id. Row: questionnaire
    id, question id, storage id, filename, size, MIME type. *)
val file_find : t

(** Writes the answer to one question, replacing the stored one. An
    unchanged text (compared exactly) and file keep [updated]. Parameters: answer id (used only
    for a new row), internal questionnaire, template and mapping ids, text,
    storage id, filename, size, MIME type. *)
val answer_upsert : t

(** Deletes the answer to one question by the full unique key, so MariaDB
    locks that one row rather than a range. Parameters: internal
    questionnaire, template and mapping ids. *)
val answer_delete : t

(** Locks questionnaires. Parameters: [n] ids. Rows: the internal ids
    found. *)
val questionnaires_lock : int -> t

(** Moves the files of questionnaires' answers into the ledger as
    [released], in the transaction that deletes the questionnaires.
    Parameters: [n] ids. Rows: the storage ids. *)
val questionnaires_release_files : int -> t

(** Deletes questionnaires; their answers and integrator links go with them
    (ON DELETE CASCADE). Parameters: [n] ids. *)
val questionnaires_delete : int -> t

(** {1 Storage ledger} *)

(** Records a file about to be uploaded. Parameter: storage id. *)
val ledger_insert_pending : t

(** Records a file no committed answer references any more. Parameter:
    storage id. *)
val ledger_insert_released : t

(** Removes the [pending] rows of files an answer now references, in the
    transaction that writes the answer. A row the sweeper claimed meanwhile
    is [released] and not returned. Parameters: [n] storage ids. Rows: the
    storage ids removed. *)
val ledger_activate : int -> t

(** Removes the [released] row of a deleted file. Parameter: storage id. *)
val ledger_delete_released : t

(** Sets [updated] on the [released] row of a file whose delete failed, which
    moves it to the back of {!ledger_released}. Parameter: storage id. *)
val ledger_requeue_released : t

(** Marks [pending] rows older than a grace period [released], for the
    sweeper to delete. The cutoff uses the database clock, which also filled
    [created]. Parameter: the grace period in microseconds. *)
val ledger_claim_stale : t

(** The [released] rows with the oldest [updated] first. Parameter: limit. Rows: storage ids.
*)
val ledger_released : t

(** {1 Tests} *)

(** Every text above with its name, the IN-list ones for every size of
    {!Bucket.sizes}. *)
val all : (string * t) list
