type t =
  { id : Id.Template.t
  ; label : string
  ; description : string option
  ; questions : (int * Question.t) list
  }
[@@deriving eq, show]

let create ~id ~label ?description questions =
  let questions = List.stable_sort (fun (a, _) (b, _) -> Int.compare a b) questions in
  { id; label; description; questions }
;;
