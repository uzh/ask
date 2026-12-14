(** What a call of [answer] or [answer_texts] writes, decided from the
    questionnaire as stored.

    The service plans twice when files are submitted: once on a load before
    the transaction, which decides what to upload, and once on the reload
    under the questionnaire's lock, which decides what to write. Both apply
    {!Validation.changes}, so the second plan only differs when the
    questionnaire changed in between. *)

type write =
  | Upsert of Rows.answer (** Insert or replace the answer to one question. *)
  | Delete of
      { questionnaire : int (** Internal id. *)
      ; template : int (** Internal id of the questionnaire's template. *)
      ; mapping : int (** Internal id of the question's mapping. *)
      } (** Delete the answer to one question. *)

type t =
  { writes : write list (** In question order; only real changes. *)
  ; uploads : (Id.Question.t * Validation.file) list
    (** The new files the writes store, by question: their pending ledger
        rows must be activated in the transaction that writes them. *)
  ; releases : Id.Storage.t list
    (** Stored files the writes replace or remove: they get a [released]
        ledger row in that transaction, and are deleted after it committed. *)
  }

(** [make ~required loaded inputs] plans [inputs] against [loaded]. The error
    is [Invalid_answers] with every problem, as {!Validation.changes} lists
    them. *)
val make
  :  required:Questionnaire.required
  -> Repo.loaded
  -> (Id.Question.t * Validation.input) list
  -> (t, Error.t) result
