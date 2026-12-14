(** Every SQL text of the integrator, per dialect.

    As in ask: parameters are [?]; UUID columns are selected only through
    [Veins.Dialect.uuid_select_fragment] and compared or written through
    [Veins.Dialect.uuid_value_fragment]; every UPDATE sets [updated].

    {b Locks before reads.} A writer takes all its row locks ([FOR UPDATE],
    and the share lock on templates) before its first plain read. MariaDB's
    REPEATABLE READ opens the read view at that read, after the locks, so it
    sees what the previous holders committed; PostgreSQL's READ COMMITTED
    takes a fresh snapshot per statement. The reads are not locking reads
    ([LOCK IN SHARE MODE]): on MariaDB a locking read that finds no row takes
    a gap lock, and two writers holding the same gap lock deadlock on their
    inserts into it, as fresh handlers and questionnaires all fall into the
    last gap of the link indexes. *)

type t = Veins.Dialect.kind -> string

(** {1 Handlers}

    A handler read returns one row per link, or one row with NULL link
    columns for a handler without links, ordered by handler. Columns:
    handler id, member id, member label, created, updated, then the link's
    label, questionnaire id, template id and created. *)

(** By handler id. Parameter: id. *)
val handler_find : t

(** By internal id, for a writer that holds the handler's lock. Parameter:
    internal id. *)
val handler_find_internal : t

(** By member and member label. Parameters: member id, member label. *)
val handler_find_by_member : t

(** By member label and [n] member ids. Parameters: member
    label, then the ids. *)
val handler_find_by_members : int -> t

(** The handler that links a questionnaire. Parameter: questionnaire id. *)
val handler_find_by_questionnaire : t

(** Locks a handler row, serialising the writers of its links. Parameter:
    id. Row: the internal id. *)
val handler_lock : t

(** {!handler_lock} by member and member label. Parameters: member id,
    member label. Row: internal id, id. *)
val handler_lock_by_member : t

(** Inserts a handler unless the member has one under the member label,
    never raising, and leaves the row locked ([ON DUPLICATE KEY UPDATE] or
    [ON CONFLICT … DO UPDATE] of nothing). Parameters: id, member id, member
    label. *)
val handler_ensure : t

(** The handlers that use an id or a member and member label. Parameters:
    id, member id, member label. Rows: id, member id, member label. *)
val handler_probe : t

(** Inserts a handler. Parameters: id, member id, member label. Row: the
    internal id. On PostgreSQL a conflict returns no row
    ([ON CONFLICT DO NOTHING]) and the transaction stays usable; on MariaDB
    it raises, which the probe before it limits to races between calls. *)
val handler_insert : t

(** Sets [updated] of a handler to now. Parameter: internal id. *)
val handler_touch : t

(** Deletes a handler; its links go with it (ON DELETE CASCADE). Parameter:
    internal id. *)
val handler_delete : t

(** {1 Templates and questionnaires} *)

(** Share-locks templates, so none is deleted before the questionnaires of
    the transaction are instantiated. Parameters: [n] template ids. Rows:
    the template ids found. *)
val templates_lock : int -> t

(** Locks questionnaires, serialising the writers of their links.
    Parameters: [n] questionnaire ids. Rows: internal id, id. *)
val questionnaires_lock : int -> t

(** The questionnaires that are linked to a handler, for a writer that
    holds their locks. Parameters: [n] questionnaire ids. Rows: the ids. *)
val questionnaires_linked : int -> t

(** {1 Links} *)

(** The table and columns [Db.populate] fills with links: internal handler
    id, internal questionnaire id, label. No UUID column, which veins'
    MariaDB populate would store raw. *)
val links_table : string

val links_columns : string list

(** Inserts a link. Parameters: internal handler id, internal questionnaire
    id, label. *)
val link_insert : t

(** Renames a link of a handler. Parameters: new label, internal handler id,
    old label. *)
val link_relabel : t

(** Deletes a link of a handler. Parameters: internal handler id, label. *)
val link_delete : t

(** {1 Reads across members} *)

(** The questionnaire each member links under a label. Parameters: member
    label, questionnaire label, [n] member ids. Rows: member id,
    questionnaire id. *)
val member_questionnaires : int -> t

(** The text answers of the questionnaire each member links under a label.
    Parameters: questionnaire label, member label, [n] member ids. Rows:
    member id, question id, text. *)
val text_answers : int -> t

(** {1 Tests} *)

(** Every text above with its name, the IN-list ones for every size of
    [Bucket.sizes]. *)
val all : (string * t) list
