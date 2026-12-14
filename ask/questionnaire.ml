module Item = struct
  type t =
    { question : Question.t
    ; answer : Answer.t option
    }
  [@@deriving eq, show]
end

type t =
  { id : Id.Questionnaire.t
  ; template_id : Id.Template.t
  ; label : string
  ; description : string option
  ; items : Item.t list
  }
[@@deriving eq, show]

module Required = struct
  type t =
    [ `Listed
    | `Except_files
    | `All
    ]
end

let create ~id (template : Template.t) answers =
  let answers =
    List.fold_left
      (fun map (question, answer) -> Id.Question.Map.add question answer map)
      Id.Question.Map.empty
      answers
  in
  let items =
    List.map
      (fun (_, (question : Question.t)) ->
         ({ question; answer = Id.Question.Map.find_opt question.id answers } : Item.t))
      template.questions
  in
  { id
  ; template_id = template.id
  ; label = template.label
  ; description = template.description
  ; items
  }
;;

let find_item id questionnaire =
  List.find_opt
    (fun (item : Item.t) -> Id.Question.equal item.question.id id)
    questionnaire.items
;;

let text id questionnaire =
  Option.bind (find_item id questionnaire) (fun (item : Item.t) ->
    Option.map Answer.text item.answer)
;;

let missing_required ?(except_files = false) questionnaire =
  List.filter_map
    (fun ({ question; answer } : Item.t) ->
       if
         question.required
         && Option.is_none answer
         && not (except_files && Question.is_file question)
       then Some question.id
       else None)
    questionnaire.items
;;

let is_complete questionnaire = List.is_empty (missing_required questionnaire)

let with_submitted inputs questionnaire =
  let inputs =
    List.fold_left
      (fun map (id, input) -> Id.Question.Map.add id input map)
      Id.Question.Map.empty
      inputs
  in
  let item ({ question; _ } as item : Item.t) =
    match Id.Question.Map.find_opt question.id inputs with
    | Some (Answer_input.Text text) -> { item with answer = Some (Answer.Text text) }
    | Some Clear -> { item with answer = None }
    | Some (File _) | None -> item
  in
  { questionnaire with items = List.map item questionnaire.items }
;;

let changes ~required questionnaire inputs =
  let items =
    List.map (fun ({ question; answer } : Item.t) -> question, answer) questionnaire.items
  in
  let inputs = List.map (fun (id, input) -> id, Validation.Submitted input) inputs in
  match Validation.changes ~required items inputs with
  | Error errors -> Error (Error.Invalid_answers errors)
  | Ok planned ->
    Ok
      (List.map
         (fun ({ question; change; _ } : Validation.planned) ->
            ( question.id
            , match change with
              | Set_text _ | Set_file _ -> `Write
              | Remove -> `Delete ))
         planned)
;;

let validate ~required questionnaire inputs =
  Result.map ignore (changes ~required questionnaire inputs)
;;
