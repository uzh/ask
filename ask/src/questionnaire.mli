(** Questionnaires: a template's questions with one person's answers. *)

type item =
  { question : Question.t
  ; answer : Answer.t option
  }
[@@deriving eq, show]

type t = private
  { id : Id.Questionnaire.t
  ; template_id : Id.Template.t
  ; label : string (** The template's. *)
  ; description : string option (** The template's. *)
  ; items : item list (** By question order. *)
  }
[@@deriving eq, show]

(** Which questions must be answered after a call, besides those it lists:

    - [`Listed]: none; only the listed questions are checked;
    - [`Except_files]: every required question that is not a file question
      (the semantics of QLU's form);
    - [`All]: every required question.

    A missing answer is reported as [(question, Required)]. *)
type required =
  [ `Listed
  | `Except_files
  | `All
  ]

(** [create ~id template answers] is the questionnaire [id] of [template].
    Each item takes the answer [answers] has for its question; answers to
    other questions are ignored. It builds the read model; it stores
    nothing. *)
val create : id:Id.Questionnaire.t -> Template.t -> (Id.Question.t * Answer.t) list -> t

val find_item : Id.Question.t -> t -> item option

(** The answer to a question as text: the text, or the file's name. *)
val text : Id.Question.t -> t -> string option

(** The required questions without an answer, in question order.
    [except_files] (default [false]) leaves out file questions. *)
val missing_required : ?except_files:bool -> t -> Id.Question.t list

(** Whether every required question has an answer. *)
val is_complete : t -> bool

(** [with_submitted inputs questionnaire] shows [inputs] as if they were
    stored, for re-rendering a rejected form: [Text s] becomes
    [Some (Answer.Text s)], [Clear] becomes [None], and [File] leaves the item
    unchanged. Inputs for other questions are ignored.

    [Questionnaires.answer] never reads a questionnaire value back: it reloads
    the definitions by id, so this overlay can't change what is accepted. *)
val with_submitted : (Id.Question.t * Answer_input.t) list -> t -> t

(** A dry run of [Questionnaires.answer] with the same rules and no I/O: files
    are fully decoded and sniffed. The error is [Invalid_answers] with every
    problem. *)
val validate
  :  required:required
  -> t
  -> (Id.Question.t * Answer_input.t) list
  -> (unit, Error.t) result

(** What [Questionnaires.answer] would do with [inputs]: the questions whose
    answer it would write or delete, in question order. Inputs that change
    nothing are left out: blank texts, texts equal to the stored one, and
    clears of missing answers. Fails as {!validate} does. *)
val changes
  :  required:required
  -> t
  -> (Id.Question.t * Answer_input.t) list
  -> ((Id.Question.t * [ `Write | `Delete ]) list, Error.t) result
