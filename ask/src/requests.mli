(** Every request of ask, built once at module initialisation.

    Each is a static request rendered from [Sql] for the dialect of the
    connection it runs on, with the rights it needs: reads need
    {!Needs.read}; writes, and the locking reads only writers take, need
    {!Needs.read} and {!Needs.write}. The IN-list lookups are functions of a
    size of {!Bucket.sizes} and raise [Invalid_argument] for any other.

    The parameters and rows are those documented in [Sql], typed by [Rows]. *)

type ('a, 'b, 'm, 'g) t = ('a, 'b, 'm, 'g) Veins.Request.t
  constraint 'm = [< `Zero | `One | `Many ]

type zero = [ `Zero ]
type one = [ `One ]

type zero_or_one =
  [ `Zero
  | `One
  ]

type many =
  [ `Zero
  | `One
  | `Many
  ]

type read = [ `Read ]

type write =
  [ `Read
  | `Write
  ]

(** {1 Templates} *)

val template_probe : (Id.Template.t * string, Id.Template.t * string, many, [> read ]) t

val template_probe_latest
  : (Id.Template.t * string, Id.Template.t * string, many, [> write ]) t

val template_insert
  : (Id.Template.t * string * string option, int, zero_or_one, [> write ]) t

val template_find : (Id.Template.t, Rows.template_row, many, [> read ]) t
val template_find_by_label : (string, Rows.template_row, many, [> read ]) t
val template_lock : (Id.Template.t, int, zero_or_one, [> write ]) t
val question_probe : (Id.Question.t * int * int, bool * bool, one, [> read ]) t
val question_insert : (Question.t, int, one, [> write ]) t
val mapping_insert : (string * Rows.mapping, unit, zero, [> write ]) t
val mapping_find : (Id.Template.t * Id.Question.t, int, zero_or_one, [> read ]) t
val mapping_set_required : (bool * int, unit, zero, [> write ]) t

(** {1 Questionnaires} *)

val questionnaire_exists : (Id.Questionnaire.t, bool, one, [> read ]) t

val questionnaire_insert
  : (Id.Questionnaire.t * Id.Template.t, int, zero_or_one, [> write ]) t

val load : int -> (string list, Rows.load, many, [> read ]) t
val load_locked : (Id.Questionnaire.t, Rows.load, many, [> write ]) t
val questionnaire_lock : (Id.Questionnaire.t, Rows.locked, zero_or_one, [> write ]) t
val questionnaire_bump : (int, unit, zero, [> write ]) t
val file_find : (Id.Storage.t, Rows.file_owner, zero_or_one, [> read ]) t
val answer_upsert : (string * Rows.answer, unit, zero, [> write ]) t
val answer_delete : (int * int * int, unit, zero, [> write ]) t
val questionnaires_lock : int -> (string list, int, many, [> write ]) t
val questionnaires_release_files : int -> (string list, Id.Storage.t, many, [> write ]) t
val questionnaires_delete : int -> (string list, unit, zero, [> write ]) t

(** {1 Storage ledger} *)

val ledger_insert_pending : (Id.Storage.t, unit, zero, [> write ]) t
val ledger_insert_released : (Id.Storage.t, unit, zero, [> write ]) t
val ledger_activate : int -> (string list, Id.Storage.t, many, [> write ]) t
val ledger_delete_released : (Id.Storage.t, unit, zero, [> write ]) t
val ledger_claim_stale : (int64, unit, zero, [> write ]) t
val ledger_released : (int, Id.Storage.t, many, [> read ]) t
