(** Every SQL text of ask, per dialect.

    Each value renders the statement for one {!Veins.Dialect.kind}; [Requests]
    turns them into static requests, so Caqti renders each once per
    connection's dialect. Parameters are [?]. A UUID column is only ever
    selected or returned through {!Veins.Dialect.uuid_select_fragment} and
    compared or written through {!Veins.Dialect.uuid_value_fragment}: on
    MariaDB the columns are [BINARY(16)], and a raw value would reach the
    decoder as 16 bytes. The unit test [sql_uuid_columns_wrapped] checks this
    for every text in {!all}.

    Every UPDATE sets [updated] itself: the tables have no [ON UPDATE]
    clause, which PostgreSQL lacks. *)

type t = Veins.Dialect.kind -> string

(** [in_list kind n] is [n] UUID placeholders, comma-separated, for an IN
    list of {!Bucket.sizes}. *)
val in_list : Veins.Dialect.kind -> int -> string

(** {1 Templates} *)

(** The templates whose id or label is taken. Parameters: id, label. Rows: id,
    label. *)
val template_probe : t

(** {!template_probe} as a locking read, which returns the latest committed
    rows on MariaDB too, whose plain reads keep the first snapshot. *)
val template_probe_latest : t

(** Inserts a template. Parameters: id, label, description. Row: the internal
    id. On PostgreSQL a conflict returns no row ([ON CONFLICT DO NOTHING]),
    so the transaction stays usable; on MariaDB it raises a duplicate-key
    error, which only undoes the statement (the repository turns it into no
    row). *)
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
    MariaDB 10.6 has no [UPDATE … RETURNING], so the mapping is found with
    {!mapping_find} first. *)
val mapping_set_required : t

(** {1 Questionnaires} *)

(** Whether a questionnaire id exists. Parameter: id. Row: a boolean. *)
val questionnaire_exists : t

(** Inserts a questionnaire of a template. Parameters: questionnaire id,
    template id. Row: the internal id; none when the template doesn't exist,
    and then nothing was written. *)
val questionnaire_insert : t

(** The load statement: questionnaires with their template, questions and
    answers, one row per question (one with NULL question columns for a
    template without questions), ordered by questionnaire and question order.
    Parameters: [n] questionnaire ids ({!in_list}). Columns:

    - questionnaire: internal id, internal template id, version, id,
      template id, label, description;
    - question: mapping id, order, question id, label, help text, text,
      required, default value, regex, type, maximum file size, MIME types,
      options, allow_other (NULLs read as QLU did: required false, regex
      [.+], type text, allow_other false);
    - answer: text, storage id, filename, size, MIME type. *)
val load : int -> t

(** {!load} of one questionnaire that reads the latest committed rows, for
    a transaction that holds the questionnaire's lock and whose plain read
    turned out stale. MariaDB reads with [LOCK IN SHARE MODE]: a locking read
    sees the latest committed rows instead of the transaction's read view.
    PostgreSQL adds nothing: under READ COMMITTED each statement takes a
    fresh snapshot, here after the lock was granted. Parameter: id.

    {b Writers don't read with this by default.} On MariaDB under REPEATABLE
    READ the locking read takes shared next-key locks on the answers' unique
    index, also on the gaps where a questionnaire has no answer yet. Two
    writers of different questionnaires then wait for each other's inserts
    there, and InnoDB aborts one of them with a deadlock (errno 1213). A
    writer therefore locks the questionnaire with {!questionnaire_lock} and
    reads with the plain {!load}; the read view of its transaction starts at
    that first plain read, after the lock, unless a host's transaction read
    before. The [version] the lock returns tells the two cases apart, and only
    a stale plain read falls back to this one, gap locks and all. *)
val load_locked : t

(** Locks a questionnaire row, serialising every writer of its answers. Being
    a locking read, it sees the latest committed version on both dialects.
    Parameter: id. Row: internal id, internal template id, version. *)
val questionnaire_lock : t

(** Counts a change of a questionnaire's answers: increments [version] and
    sets [updated]. Every statement that writes [ask_answers] runs in a
    transaction that locked the questionnaire with {!questionnaire_lock} and
    bumps it once before the commit, so an unchanged [version] means
    unchanged answers. Deleting the questionnaire needs no bump: a later
    {!questionnaire_lock} finds no row. Parameter: internal id. *)
val questionnaire_bump : t

(** Where a stored file belongs. Parameter: storage id. Row: questionnaire
    id, question id, storage id, filename, size, MIME type. *)
val file_find : t

(** Writes the answer to one question, replacing the stored one. An
    unchanged text and file keep [updated] as it was. Parameters: answer id
    (used only for a new row), internal questionnaire, template and mapping
    ids, text, storage id, filename, size, MIME type. *)
val answer_upsert : t

(** Deletes the answer to one question, by the full unique key, so that
    MariaDB looks up that one row instead of locking a range. Parameters: internal questionnaire,
    template and mapping ids. *)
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
    storage ids whose row was removed. *)
val ledger_activate : int -> t

(** Removes the [released] row of a deleted file. Parameter: storage id. *)
val ledger_delete_released : t

(** Marks [pending] rows older than a grace period [released], so the
    sweeper deletes their files. The cutoff is computed on the database
    clock, which also filled [created]. Parameter: the grace period in
    microseconds. *)
val ledger_claim_stale : t

(** The oldest [released] rows. Parameter: limit. Rows: storage ids. *)
val ledger_released : t

(** {1 Tests} *)

(** Every text above with its name, the IN-list ones for every size of
    {!Bucket.sizes}. *)
val all : (string * t) list
