(** Caqti row types of ask's statements.

    Ids travel as dashed strings through [Sql]'s UUID fragments. A malformed id
    fails the statement with Caqti's decode error: a column was selected
    without its fragment.

    Decoding stored definitions and answers is total: legacy or unexpected
    columns give a usable value and a warning naming only the question id,
    never answer text.

    {b Populate.} [Db.populate] may only insert rows without UUID columns:
    veins' MariaDB [populate] binds every value as a plain string, which a
    [BINARY(16)] column stores as its first 16 bytes. *)

(** {1 Ids} *)

val template_id : Id.Template.t Caqti.Template.Row_type.t
val question_id : Id.Question.t Caqti.Template.Row_type.t
val questionnaire_id : Id.Questionnaire.t Caqti.Template.Row_type.t
val storage_id : Id.Storage.t Caqti.Template.Row_type.t

(** {1 Reads} *)

(** A question as template and questionnaire reads return it. *)
type question =
  { mapping : int (** Internal id of its mapping into the template. *)
  ; order : int
  ; question : Question.t
  }

(** The 14 question columns of [Sql.load] and [Sql.template_find]; [None]
    for the row of a template without questions.

    NULLs read as the column defaults: no type is text, no regex [.+], no
    [required] or [allow_other] false. No options or MIME types is an empty
    list, which no answer satisfies; no maximum file size is 0, which refuses
    every upload.
    Options and MIME types are split on commas, pieces trimmed and empty ones
    dropped. A type the CHECK constraint should have refused reads as text,
    with a warning. *)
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

(** A row of [Sql.load]. The answer follows its columns, not the question's
    kind, so no file goes unseen: a storage id gives [File] (a NULL filename
    becomes the storage id), else a text gives [Text], else no answer. An
    answer of the wrong kind is logged as a warning. *)
type load =
  { header : header
  ; question : question option
  ; answer : Answer.t option
  }

val load : load Caqti.Template.Row_type.t

(** A locked questionnaire: internal ids and latest committed version. *)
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
  ; file : Answer.File.t
  }

val file_owner : file_owner Caqti.Template.Row_type.t

(** {1 Writes} *)

(** [(id, label, description)] of [Sql.template_insert]. *)
val template_insert : (Id.Template.t * string * string option) Caqti.Template.Row_type.t

(** The parameters of [Sql.question_insert]. Columns meaningless for the
    kind are NULL ([allow_other] FALSE), so the row reads back as the same
    question. *)
val question_insert : Question.t Caqti.Template.Row_type.t

(** The parameters of [Sql.mapping_insert] besides the mapping's own UUID. *)
type mapping =
  { template : int
  ; question : int
  ; order : int
  ; required : bool
  }

(** [(uuid, mapping)]. The caller passes a fresh internal UUID (never read
    back), so encoding has no side effects. *)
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

(** [(uuid, answer)]. The caller passes a fresh internal UUID, never read
    back and used only for a new row.

    Text and filename are {!Caqti.Template.Row_type.redacted}: they may be
    personal data, and a failing statement's parameters reach the host's
    logs. *)
val answer : (string * answer) Caqti.Template.Row_type.t
