(** What [answer] or [answer_texts] writes, planned against the stored
    questionnaire.

    With files, the service plans twice: before the transaction, to decide
    the uploads, and under the questionnaire's lock, to decide the writes.
    Both use {!Validation.changes}, so they only differ if the questionnaire
    changed in between. *)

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
    (** New files the writes store, by question; their pending ledger rows
        must be activated in the writing transaction. *)
  ; releases : Id.Storage.t list
    (** Stored files the writes replace or remove; they get a [released]
        ledger row in that transaction and are deleted after the commit. *)
  }

(** [make ~required loaded inputs] plans [inputs] against [loaded]. The error
    is [Invalid_answers] with every problem, as {!Validation.changes} lists
    them. *)
val make
  :  required:Questionnaire.Required.t
  -> Repo.loaded
  -> (Id.Question.t * Validation.input) list
  -> (t, Error.t) result
