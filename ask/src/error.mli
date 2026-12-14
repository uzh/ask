(** Domain errors.

    ask raises no exception of its own: domain outcomes are [(_, t) result].
    Database failures pass through as veins' errors, and whatever the host's
    storage raises passes through after ask has compensated. *)

(** What is wrong with a template or question definition. *)
type definition =
  | Empty of string (** The named field is empty or blank. *)
  | Too_long of
      { field : string
      ; max : int (** In code points ({!Limits}). *)
      }
  | Invalid_encoding of string
  (** The named field is not valid UTF-8, or contains U+0000. *)
  | Invalid_regex of
      { regex : string
      ; reason : string
      }
  | No_options (** A select question without options. *)
  | Option_contains_comma of string
  (** Options are stored comma-joined, so an option can't contain a comma. *)
  | Option_not_trimmed of string
  (** An option starts or ends with white space. Stored options are read back
      trimmed, so the stored option would differ from the one defined. *)
  | Duplicate_option of string
  (** An option, or a file question's MIME type, is listed twice. *)
  | No_mime_types (** A file question that accepts no MIME type. *)
  | Invalid_mime_type of string (** Not of the form [type/subtype]. *)
  | Unsupported_mime_type of string
  (** ask can't recognise this type from a file's bytes ({!Mime.supported}). *)
  | Invalid_max_file_size of int (** Outside [1 .. Limits.max_file_size_mb]. *)
  | Invalid_order of int (** A question order below 0. *)
[@@deriving eq, show]

(** What is wrong with one answer. *)
type answer =
  | Required
  | Invalid_value (** A text question's regex did not match. *)
  | Invalid_encoding (** Not valid UTF-8, or contains U+0000. *)
  | Too_long of { max : int (** In code points. *) }
  | Not_an_option
  | Not_yes_no
  | Invalid_year
  | Invalid_date
  | Unknown_country
  | Wrong_kind (** Text for a file question, or a file for any other. *)
  | Unknown_question (** Not a question of this questionnaire. *)
  | Duplicate_answer (** The same question was answered twice in one call. *)
  | Empty_file
  | Invalid_base64
  | File_too_large of { max_bytes : int }
  | Mime_not_allowed of
      { detected : string option (** The sniffed type, if ask recognised one. *)
      ; allowed : string list
      }
  | Broken_definition
  (** The stored definition can't be validated against, e.g. a legacy
      regex that doesn't compile or a select question without options. *)
[@@deriving eq, show]

type t =
  | Template_not_found of Id.Template.t
  | Template_exists of Id.Template.t
  | Template_label_taken of string
  (** Compared exactly, after trimming, on both dialects. *)
  | Invalid_template of definition list
  | Question_exists of Id.Question.t
  | Question_not_in_template of
      { template : Id.Template.t
      ; question : Id.Question.t
      }
  | Question_order_taken of
      { template : Id.Template.t
      ; order : int
      }
  | Invalid_question of
      { question : Id.Question.t
      ; errors : definition list
      }
  | Questionnaire_exists of Id.Questionnaire.t
  | Questionnaire_not_found of Id.Questionnaire.t
  | Invalid_answers of (Id.Question.t * answer) list
  (** Never empty. Every error of the call, in question order; answers to
      unknown questions come last. *)
  | Conflict (** A sweeper claimed an upload that was still in flight. Retry the call. *)
[@@deriving eq, show]

(** An English text for an answer error, for showing next to the question.

    The texts are QLU's where QLU had one, so its forms read the same. They
    contain no ids, SQL or answer data:

    - [Required]: ["Required"];
    - [Invalid_value], [Invalid_encoding], [Unknown_country], [Wrong_kind],
      [Unknown_question], [Mime_not_allowed], [Broken_definition]:
      ["Invalid value provided"];
    - [Not_an_option]: ["Please select on of the options"] (QLU's wording);
    - [Not_yes_no]: ["Please answer with 'Yes' or 'No'"];
    - [Invalid_year]: ["Please enter a year in the format 1999"];
    - [Invalid_date]: ["Please enter a date in the format 1990-11-25"];
    - [File_too_large]: ["Asset file size too big (max. <n> MB)"];
    - [Too_long]: ["Too long (max. <n> characters)"];
    - [Empty_file]: ["The file is empty"];
    - [Invalid_base64]: ["The file could not be read"];
    - [Duplicate_answer]: ["Answered twice"]. *)
val message : answer -> string
