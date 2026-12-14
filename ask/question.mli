(** Questions and their kinds. *)

(** What a question asks for, and so which answers it accepts. *)
module Kind : sig
  type t =
    | Text of
        { default : string option
        ; regex : string
          (** Must match the whole answer. [""] and [".+"] accept any
              non-blank answer. *)
        }
    | Country of
        { allow_other : bool
          (** Also accept {!Country.other}, for a form's "other" choice. *)
        } (** The answer is a code of {!Country.all}. *)
    | Select of { options : string list }
    | Yes_no
    | Date
    | File of
        { mime_types : string list (** Among {!Mime.supported}. *)
        ; max_file_size_mb : int (** Decimal MB ({!Limits.bytes_per_mb}). *)
        }
    | Year
  [@@deriving eq, show]

  (** A [Text] kind. [regex] defaults to [".+"], any non-blank answer. *)
  val create_text : ?default:string -> ?regex:string -> unit -> t

  (** A [Country] kind. [allow_other] defaults to [false]. *)
  val create_country : ?allow_other:bool -> unit -> t

  (** [create_select options] is a [Select] kind. *)
  val create_select : string list -> t

  (** A [File] kind. *)
  val create_file : mime_types:string list -> max_file_size_mb:int -> t

  (** The stored type name: ["text"], ["country"], ["select"], ["y/n"],
      ["date"], ["file"] or ["year"]. *)
  val type_name : t -> string
end

type t =
  { id : Id.Question.t
  ; label : string option
  ; help_text : string option
  ; text : string
  ; required : bool
    (** Stored per template mapping, as in ask 0.2: a question may be
        required in one template and optional in another. *)
  ; kind : Kind.t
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
  -> Kind.t
  -> t

(** The label, else the text. *)
val display_label : t -> string

val is_file : t -> bool

(** [with_required required question] is [question] with [required] set. *)
val with_required : bool -> t -> t

(** Checks a definition before [Templates.add_question] stores it; returns
    every problem:

    - the text is not blank; every text field is valid UTF-8 and fits its
      column ({!Limits});
    - a text question's regex compiles, its class ranges have ASCII
      endpoints, and it names at most 61 distinct non-ASCII characters
      (regexes match per character, see the README);
    - a select question has options, none blank, containing a comma, with
      leading or trailing white space, or listed twice, that fit
      {!Limits.options_joined} when joined;
    - a file question has MIME types, each valid, supported and listed once,
      that fit {!Limits.options_joined} when joined, and a maximum size in
      [1 .. Limits.max_file_size_mb]. *)
val check : t -> (unit, Error.Definition.t list) result
