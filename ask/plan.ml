type write =
  | Upsert of Rows.answer
  | Delete of
      { questionnaire : int
      ; template : int
      ; mapping : int
      }

type t =
  { writes : write list
  ; uploads : (Id.Question.t * Validation.file) list
  ; releases : Id.Storage.t list
  }

let value : Validation.change -> Rows.value option = function
  | Set_text text -> Some (Text text)
  | Set_file { storage_id; filename; size; mime; base64 = _ } ->
    Some (File { storage_id; filename; size; mime })
  | Remove -> None
;;

(* Any change replaces or removes the stored answer, so a stored file is
   always released; a new file has a fresh storage id, never the old one. *)
let released (current : Answer.t option) =
  match current with
  | Some (File { storage_id; _ }) -> Some storage_id
  | Some (Text _) | None -> None
;;

let write (loaded : Repo.loaded) mapping (change : Validation.change) =
  match value change with
  | Some value ->
    Upsert { questionnaire = loaded.id; template = loaded.template; mapping; value }
  | None -> Delete { questionnaire = loaded.id; template = loaded.template; mapping }
;;

let of_planned (loaded : Repo.loaded) (planned : Validation.planned list) =
  let writes, uploads, releases, unmapped =
    List.fold_left
      (fun (writes, uploads, releases, unmapped)
        ({ question; current; change } : Validation.planned) ->
         match Id.Question.Map.find_opt question.id loaded.mappings with
         | None ->
           (* Can't happen (questions and mappings come from the same rows);
              reported, not raised. *)
           ( writes
           , uploads
           , releases
           , (question.id, Error.Answer.Unknown_question) :: unmapped )
         | Some mapping ->
           let uploads =
             match change with
             | Set_file file -> (question.id, file) :: uploads
             | Set_text _ | Remove -> uploads
           in
           ( write loaded mapping change :: writes
           , uploads
           , Option.to_list (released current) @ releases
           , unmapped ))
      ([], [], [], [])
      planned
  in
  match unmapped with
  | [] ->
    Ok
      { writes = List.rev writes
      ; uploads = List.rev uploads
      ; releases = List.rev releases
      }
  | errors -> Error (Error.Invalid_answers (List.rev errors))
;;

let make ~required (loaded : Repo.loaded) inputs =
  let items =
    List.map
      (fun ({ question; answer } : Questionnaire.Item.t) -> question, answer)
      loaded.questionnaire.items
  in
  match Validation.changes ~required items inputs with
  | Error errors -> Error (Error.Invalid_answers errors)
  | Ok planned -> of_planned loaded planned
;;
