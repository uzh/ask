(** Templates: a label and an ordered list of questions. *)

type t = private
  { id : Id.Template.t
  ; label : string
  ; description : string option
  ; questions : (int * Question.t) list (** [(order, question)], by order. *)
  }
[@@deriving eq, show]

(** [create ~id ~label questions] is a template, with [questions] sorted by
    order. It builds the read model; it stores nothing and checks nothing. *)
val create
  :  id:Id.Template.t
  -> label:string
  -> ?description:string
  -> (int * Question.t) list
  -> t
