(** Every request of the integrator, built once at module initialisation.

    Each is a static request rendered from [Sql] for the dialect of the
    connection it runs on. Reads need {!Ask.Needs.read}; writes, and the
    locks only writers take, need {!Ask.Needs.read} and
    {!Ask.Needs.write}: the integrator's tables belong to the same host
    rights as ask's. The IN-list lookups are functions of a size of
    [Bucket.sizes] and raise [Invalid_argument] for any other.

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

(** Both rights, for the bulk insert of links ([Db.populate]), which takes
    no request. *)
val write : [> write ] Veins.Need.t

(** {1 Handlers} *)

val handler_find : (Id.Handler.t, Rows.handler_row, many, [> read ]) t
val handler_find_internal : (int, Rows.handler_row, many, [> read ]) t
val handler_find_by_member : (Id.Member.t * string, Rows.handler_row, many, [> read ]) t

val handler_find_by_members
  :  int
  -> (string * string list, Rows.handler_row, many, [> read ]) t

val handler_find_by_questionnaire
  : (Ask.Id.Questionnaire.t, Rows.handler_row, many, [> read ]) t

val handler_lock : (Id.Handler.t, int, zero_or_one, [> write ]) t
val handler_lock_by_member : (Id.Member.t * string, int * Id.Handler.t, one, [> write ]) t
val handler_ensure : (Id.Handler.t * Id.Member.t * string, unit, zero, [> write ]) t

val handler_probe
  : ( Id.Handler.t * Id.Member.t * string
      , Id.Handler.t * Id.Member.t * string
      , many
      , [> read ] )
      t

val handler_insert : (Id.Handler.t * Id.Member.t * string, int, zero_or_one, [> write ]) t
val handler_touch : (int, unit, zero, [> write ]) t
val handler_delete : (int, unit, zero, [> write ]) t

(** {1 Templates and questionnaires} *)

val templates_lock : int -> (string list, Ask.Id.Template.t, many, [> write ]) t

val questionnaires_lock
  :  int
  -> (string list, int * Ask.Id.Questionnaire.t, many, [> write ]) t

val questionnaires_linked
  :  int
  -> (string list, Ask.Id.Questionnaire.t, many, [> read ]) t

(** {1 Links} *)

val link_insert : (Rows.link, unit, zero, [> write ]) t
val link_relabel : (string * int * string, unit, zero, [> write ]) t
val link_delete : (int * string, unit, zero, [> write ]) t

(** {1 Reads across members} *)

val member_questionnaires
  :  int
  -> ( string * string * string list
       , Id.Member.t * Ask.Id.Questionnaire.t
       , many
       , [> read ] )
       t

val text_answers
  :  int
  -> ( string * string * string list
       , Id.Member.t * Ask.Id.Question.t * string
       , many
       , [> read ] )
       t
