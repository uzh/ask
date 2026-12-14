(** Questions and their kinds. *)

type kind =
  | Text of
      { default : string option
      ; regex : string
        (** Must match the whole answer. [""] and [".+"] accept any answer that
            isn't blank. *)
      }
  | Country of
      { allow_other : bool
        (** Also accept {!Country.other}, the "other" choice QLU's form offers. *)
      }
  | Select of { options : string list }
  | Yes_no
  | Date
  | File of
      { mime_types : string list (** Among {!Mime.supported}. *)
      ; max_file_size_mb : int (** Decimal MB ({!Limits.bytes_per_mb}). *)
      }
  | Year
[@@deriving eq, show]

type t =
  { id : Id.Question.t
  ; label : string option
  ; help_text : string option
  ; text : string
  ; required : bool
    (** Stored per template mapping, as in QLU: the same question may be
        required in one template and optional in another. *)
  ; kind : kind
  }
[@@deriving eq, show]

(** [make ~text kind] is a question with a fresh id unless [id] is given.
    [required] defaults to [false]. *)
val make
  :  ?id:Id.Question.t
  -> ?label:string
  -> ?help_text:string
  -> ?required:bool
  -> text:string
  -> kind
  -> t

(** A [Text] kind. [regex] defaults to [".+"]. *)
val text_kind : ?default:string -> ?regex:string -> unit -> kind

(** The stored type name: ["text"], ["country"], ["select"], ["y/n"],
    ["date"], ["file"] or ["year"]. *)
val type_name : kind -> string

(** The label, else the text. *)
val display_label : t -> string

val is_file : t -> bool

(** [with_required required question] is [question] with [required] set. *)
val with_required : bool -> t -> t

(** Checks a definition before [Templates.add_question] stores it, and returns
    every problem:

    - the text is not blank; every text field is valid UTF-8 and fits its
      column ({!Limits});
    - a text question's regex compiles, its class ranges have ASCII
      endpoints, and it names at most 61 distinct non-ASCII characters
      (regexes match per character, see the README);
    - a select question has options, none of them blank, containing a comma,
      starting or ending with white space, or listed twice, and they fit {!Limits.options_joined} when joined;
    - a file question has MIME types, each valid, supported and listed once,
      that fit {!Limits.options_joined} when joined, and a maximum size in
      [1 .. Limits.max_file_size_mb]. *)
val check : t -> (unit, Error.definition list) result
