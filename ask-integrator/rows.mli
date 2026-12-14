(** Caqti row types of the integrator's statements.

    Ids cross the wire as dashed strings, through [Sql]'s UUID fragments. A
    malformed id fails the statement with Caqti's decode error: a column was
    selected without its fragment.

    {b Populate.} [Db.populate] must not insert UUID columns: veins' MariaDB
    [populate] binds plain strings, which [BINARY(16)] truncates to 16
    bytes. {!link} has none. *)

(** {1 Ids} *)

val member_id : Id.Member.t Caqti.Template.Row_type.t
val handler_id : Id.Handler.t Caqti.Template.Row_type.t
val template_id : Ask.Id.Template.t Caqti.Template.Row_type.t
val questionnaire_id : Ask.Id.Questionnaire.t Caqti.Template.Row_type.t
val question_id : Ask.Id.Question.t Caqti.Template.Row_type.t

(** {1 Reads} *)

(** A row of a handler read: the handler's columns and one of its links,
    [None] for the row of a handler without links. *)
type handler_row =
  { id : Id.Handler.t
  ; member : Id.Member.t
  ; member_label : string
  ; created : Ptime.t
  ; updated : Ptime.t
  ; link : Handler.Link.t option
  }

val handler_row : handler_row Caqti.Template.Row_type.t

(** [(id, member, member label)], as [Sql.handler_probe] returns and
    [Sql.handler_insert] and [Sql.handler_ensure] bind them. *)
val handler_key : (Id.Handler.t * Id.Member.t * string) Caqti.Template.Row_type.t

(** [(internal id, id)] of a locked questionnaire. *)
val locked_questionnaire : (int * Ask.Id.Questionnaire.t) Caqti.Template.Row_type.t

(** A row of [Sql.text_answers]. The text needs no redaction: it is only a
    result, and a failing statement logs its parameters (ids and labels). *)
val text_answer : (Id.Member.t * Ask.Id.Question.t * string) Caqti.Template.Row_type.t

(** {1 Writes} *)

(** A link to insert, by internal ids. *)
type link =
  { handler : int
  ; questionnaire : int
  ; label : string
  }

(** In the order of [Sql.links_columns]. *)
val link : link Caqti.Template.Row_type.t
