(** Answer validation, shared by {!Questionnaire.validate} and the service's
    plan, so a dry run and a real call apply the same rules. *)

(** A file that passed every check, ready to be stored. *)
type file =
  { storage_id : Id.Storage.t (** Fresh, used for this file only. *)
  ; filename : string (** Sanitised. *)
  ; size : int (** Of the decoded bytes. *)
  ; mime : string (** Sniffed from the decoded bytes. *)
  ; base64 : string (** As submitted, for [Storage.upload]. *)
  }

type input =
  | Submitted of Answer_input.t
  | Uploaded of file
  (** A file validated and stored before the transaction. Planning again
      under the lock checks it against the reloaded definition without
      decoding it again. *)

type change =
  | Set_text of string
  | Set_file of file
  | Remove (** Delete the stored answer, and release its file if it has one. *)

type planned =
  { question : Question.t
  ; current : Answer.t option
  ; change : change
  }

(** [changes ~required items inputs] decides what [inputs] change in a
    questionnaire whose questions and current answers are [items], in question
    order.

    The result lists only real changes, in question order: blank texts,
    unchanged texts and clears of missing answers write nothing. On failure it
    lists every error, in question order, followed by the inputs for unknown
    questions in input order. [required] says which unlisted questions must
    already be answered: none ([`Listed]), the required non-file ones
    ([`Except_files]) or every required one ([`All]). *)
val changes
  :  required:[ `Listed | `Except_files | `All ]
  -> (Question.t * Answer.t option) list
  -> (Id.Question.t * input) list
  -> (planned list, (Id.Question.t * Error.answer) list) result
