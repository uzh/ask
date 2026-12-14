(** Questionnaires: a template's questions with one person's answers. *)

(** A question with its answer. *)
module Item : sig
  type t =
    { question : Question.t
    ; answer : Answer.t option
    }
  [@@deriving eq, show]
end

type t = private
  { id : Id.Questionnaire.t
  ; template_id : Id.Template.t
  ; label : string (** The template's. *)
  ; description : string option (** The template's. *)
  ; items : Item.t list (** By question order. *)
  }
[@@deriving eq, show]

(** Which questions must be answered after a call, besides those it lists:

    - [`Listed]: none; only the listed questions are checked;
    - [`Except_files]: every required question that is not a file question
      (as ask 0.2 checked a form);
    - [`All]: every required question.

    A missing answer is reported as [(question, Required)]. *)
module Required : sig
  type t =
    [ `Listed
    | `Except_files
    | `All
    ]
end

(** [create ~id template answers] is the questionnaire [id] of [template],
    each item with its answer from [answers]; answers to other questions are
    ignored. It stores nothing. *)
val create : id:Id.Questionnaire.t -> Template.t -> (Id.Question.t * Answer.t) list -> t

val find_item : Id.Question.t -> t -> Item.t option

(** The answer to a question as text: the text, or the file's name. *)
val text : Id.Question.t -> t -> string option

(** The required questions without an answer, in question order.
    [except_files] (default [false]) leaves out file questions. *)
val missing_required : ?except_files:bool -> t -> Id.Question.t list

(** Whether every required question has an answer. *)
val is_complete : t -> bool

(** [with_submitted inputs questionnaire] shows [inputs] as if stored, to
    re-render a rejected form: [Text s] becomes [Some (Answer.Text s)], [Clear]
    becomes [None], [File] leaves the item unchanged. Inputs for other
    questions are ignored.

    [Questionnaires.answer] reloads the definitions by id, so this overlay
    can't change what is accepted. *)
val with_submitted : (Id.Question.t * Answer_input.t) list -> t -> t

(** A dry run of [Questionnaires.answer]: same rules, no I/O (files are still
    decoded and sniffed). The error is [Invalid_answers] with every
    problem. *)
val validate
  :  required:Required.t
  -> t
  -> (Id.Question.t * Answer_input.t) list
  -> (unit, Error.t) result

(** The questions whose answer [Questionnaires.answer] would write or delete
    for [inputs], in question order. Inputs that change nothing are left out:
    blank texts, texts equal to the stored one, clears of missing answers.
    Fails as {!validate} does. *)
val changes
  :  required:Required.t
  -> t
  -> (Id.Question.t * Answer_input.t) list
  -> ((Id.Question.t * [ `Write | `Delete ]) list, Error.t) result
