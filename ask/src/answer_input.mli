(** What a caller submits for one question. Size and MIME type are not
    declared: ask measures and sniffs them from the decoded bytes. *)

type t =
  | Text of string
  (** A blank text ([String.trim s = ""]) changes nothing, for any kind of
      question: an unanswered required question reports [Required], any
      other keeps its answer. *)
  | File of
      { filename : string (** As the client named it; ask sanitises it. *)
      ; base64 : string (** The content, in standard base64 with padding. *)
      }
  | Clear
  (** Removes the stored answer and deletes its file. [Required] for a
      required question; a no-op without an answer. *)

val equal : t -> t -> bool

(** Prints ["<text, n chars>"], ["<file, n base64 chars>"] or ["<clear>"],
    never the answer or filename, so logs hold no personal data. *)
val pp : Format.formatter -> t -> unit
