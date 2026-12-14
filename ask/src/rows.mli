(** Caqti row types of ask's statements: what they bind and what they decode.

    Ids cross the wire as dashed strings, read and written through the UUID
    fragments of [Sql]. A malformed id fails the statement with Caqti's
    decode error: it means a column was selected without its fragment.

    Decoding stored definitions and answers is total: a legacy or unexpected
    combination of columns gives a usable value and a warning that names the
    question id only, never answer text.

    {b Populate.} [Db.populate] may only insert rows without UUID columns:
    veins' MariaDB [populate] binds every value as a plain string, which a
    [BINARY(16)] column would store as its first 16 bytes. *)

(** {1 Ids} *)

val template_id : Id.Template.t Caqti.Template.Row_type.t
val question_id : Id.Question.t Caqti.Template.Row_type.t
val questionnaire_id : Id.Questionnaire.t Caqti.Template.Row_type.t
val storage_id : Id.Storage.t Caqti.Template.Row_type.t

(** {1 Reads} *)

(** A question as the template and questionnaire reads return it, with its
    mapping into the template. *)
type question =
  { mapping : int (** Internal id of the template-question mapping. *)
  ; order : int
  ; question : Question.t
  }

(** The 14 question columns of [Sql.load] and [Sql.template_find]. [None]
    for the row of a template without questions.

    NULLs read as in QLU: no type is a text question, no regex is [.+], no
    [required] or [allow_other] is false. No options or MIME types are an
    empty list, which answers can't satisfy; no maximum file size is 0, which
    refuses every upload. Options and MIME types are split on commas, each
    piece trimmed, and empty pieces dropped. A type the CHECK constraint
    should have refused reads as a text question, with a warning. *)
val question : question option Caqti.Template.Row_type.t

(** A row of [Sql.template_find]. *)
type template_row =
  { template : Id.Template.t
  ; label : string
  ; description : string option
  ; question : question option
  }

val template_row : template_row Caqti.Template.Row_type.t

(** The questionnaire columns of a row of [Sql.load]. *)
type header =
  { internal_id : int
  ; internal_template : int
  ; version : int (** Counts the commits that changed its answers. *)
  ; questionnaire : Id.Questionnaire.t
  ; template : Id.Template.t
  ; label : string (** The template's. *)
  ; description : string option (** The template's. *)
  }

(** A row of [Sql.load]. The answer is decided by its columns, not by the
    question's kind, so a file is never lost from sight: a storage id gives
    [File] (filename the storage id when NULL), else a text gives [Text],
    else there is no answer. A file for a non-file question, or a text for a
    file question, is logged as a warning. *)
type load =
  { header : header
  ; question : question option
  ; answer : Answer.t option
  }

val load : load Caqti.Template.Row_type.t

(** A locked questionnaire: its internal ids and the latest committed
    version. *)
type locked =
  { id : int
  ; template : int
  ; version : int
  }

val locked : locked Caqti.Template.Row_type.t

(** A row of [Sql.file_find]. *)
type file_owner =
  { questionnaire : Id.Questionnaire.t
  ; question : Id.Question.t
  ; file : Answer.file
  }

val file_owner : file_owner Caqti.Template.Row_type.t

(** {1 Writes} *)

(** [(id, label, description)] of [Sql.template_insert]. *)
val template_insert : (Id.Template.t * string * string option) Caqti.Template.Row_type.t

(** The parameters of [Sql.question_insert]. Columns that mean nothing for
    the question's kind are NULL ([allow_other] FALSE), so a stored row reads
    back as the same question. *)
val question_insert : Question.t Caqti.Template.Row_type.t

(** The parameters of [Sql.mapping_insert] besides the mapping's own UUID. *)
type mapping =
  { template : int
  ; question : int
  ; order : int
  ; required : bool
  }

(** [(uuid, mapping)]. The UUID is internal and never read back; the caller
    passes a fresh one, so encoding stays free of side effects. *)
val mapping : (string * mapping) Caqti.Template.Row_type.t

(** What an answer stores. *)
type value =
  | Text of string
  | File of
      { storage_id : Id.Storage.t
      ; filename : string (** Sanitised. *)
      ; size : int (** Of the decoded bytes. *)
      ; mime : string (** Sniffed. *)
      }

(** The parameters of [Sql.answer_upsert] besides the answer's own UUID. *)
type answer =
  { questionnaire : int
  ; template : int
  ; mapping : int
  ; value : value
  }

(** [(uuid, answer)]. The UUID is internal, never read back, and used only
    when the row is new; the caller passes a fresh one.

    Text and filename are {!Caqti.Template.Row_type.redacted}: they may be
    personal data, and a failing statement's parameters reach the host's
    logs. *)
val answer : (string * answer) Caqti.Template.Row_type.t
