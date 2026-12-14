(** What a caller submits for one question.

    There is no declared size or MIME type: ask measures the size and sniffs
    the type from the decoded bytes. *)

type t =
  | Text of string
  (** A blank text ([String.trim s = ""]) changes nothing, for every kind of
      question: a required question that has no answer yet reports
      [Required], and any other keeps its stored answer. *)
  | File of
      { filename : string (** As the client named it; ask sanitises it. *)
      ; base64 : string (** The content, in standard base64 with padding. *)
      }
  | Clear
  (** Removes the stored answer and deletes its file. [Required] for a
      required question; nothing to do when there is no answer. *)

val equal : t -> t -> bool

(** Prints ["<text, n chars>"], ["<file, n base64 chars>"] or ["<clear>"]:
    never the answer itself or the filename, so logs hold no personal data. *)
val pp : Format.formatter -> t -> unit
