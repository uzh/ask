open Lwt.Syntax

let handler_of_rows (first : Rows.handler_row) (rows : Rows.handler_row list) =
  (Handler.create [@alert "-integrator_internal"])
    ~id:first.id
    ~member:first.member
    ~member_label:first.member_label
    ~created:first.created
    ~updated:first.updated
    (List.filter_map (fun ({ link; _ } : Rows.handler_row) -> link) rows)
;;

(* A handler read orders its rows by handler, so each handler's rows are
   consecutive. *)
let handlers_of_rows (rows : Rows.handler_row list) =
  let close group =
    match List.rev group with
    | [] -> None
    | first :: _ as rows -> Some (handler_of_rows first rows)
  in
  let rec split done_ group = function
    | [] -> List.rev (Option.to_list (close group) @ done_)
    | (row : Rows.handler_row) :: rest ->
      (match group with
       | (previous : Rows.handler_row) :: _ when not (Id.Handler.equal previous.id row.id)
         -> split (Option.to_list (close group) @ done_) [ row ] rest
       | _ -> split done_ (row :: group) rest)
  in
  split [] [] rows
;;

let first_handler rows = List.nth_opt (handlers_of_rows rows) 0

module Make (Db : Veins.Pools_sig.Sig) = struct
  (* Runs [request size chunk] for every chunk of [ids], one after the other,
     and concatenates the rows. [input] adds the other parameters. *)
  let per_chunk ctx to_string request ~input ids =
    let+ rows =
      Lwt_list.map_s
        (fun chunk -> Db.collect ctx (request (List.length chunk)) (input chunk))
        (Bucket.chunks (List.map to_string ids))
    in
    List.concat rows
  ;;

  let find ctx id =
    let+ rows = Db.collect ctx Requests.handler_find id in
    first_handler rows
  ;;

  let find_internal ctx internal =
    let+ rows = Db.collect ctx Requests.handler_find_internal internal in
    first_handler rows
  ;;

  let find_by_member ctx member ~member_label =
    let+ rows = Db.collect ctx Requests.handler_find_by_member (member, member_label) in
    first_handler rows
  ;;

  let find_by_members ctx members ~member_label =
    let+ rows =
      per_chunk
        ctx
        Id.Member.to_string
        Requests.handler_find_by_members
        ~input:(fun chunk -> member_label, chunk)
        members
    in
    let found =
      List.fold_left
        (fun found (handler : Handler.t) ->
           Id.Member.Map.add handler.member handler found)
        Id.Member.Map.empty
        (handlers_of_rows rows)
    in
    (* Each member once, at its first position in [members]. *)
    let _, handlers =
      List.fold_left
        (fun (seen, handlers) member ->
           if Id.Member.Set.mem member seen
           then seen, handlers
           else (
             let seen = Id.Member.Set.add member seen in
             match Id.Member.Map.find_opt member found with
             | Some handler -> seen, handler :: handlers
             | None -> seen, handlers))
        (Id.Member.Set.empty, [])
        members
    in
    List.rev handlers
  ;;

  let find_by_questionnaire ctx questionnaire =
    let+ rows = Db.collect ctx Requests.handler_find_by_questionnaire questionnaire in
    first_handler rows
  ;;

  let lock ctx id = Db.find_opt ctx Requests.handler_lock id

  let lock_by_member ctx member ~member_label =
    Db.find ctx Requests.handler_lock_by_member (member, member_label)
  ;;

  let ensure ctx id ~member ~member_label =
    Db.exec ctx Requests.handler_ensure (id, member, member_label)
  ;;

  let probe ctx id ~member ~member_label =
    Db.collect ctx Requests.handler_probe (id, member, member_label)
  ;;

  let insert ctx id ~member ~member_label =
    Db.find_opt ctx Requests.handler_insert (id, member, member_label)
  ;;

  let touch ctx internal = Db.exec ctx Requests.handler_touch internal
  let delete ctx internal = Db.exec ctx Requests.handler_delete internal

  let lock_templates ctx templates =
    per_chunk
      ctx
      Ask.Id.Template.to_string
      Requests.templates_lock
      ~input:Fun.id
      templates
  ;;

  let lock_questionnaires ctx questionnaires =
    per_chunk
      ctx
      Ask.Id.Questionnaire.to_string
      Requests.questionnaires_lock
      ~input:Fun.id
      questionnaires
  ;;

  let linked ctx questionnaires =
    per_chunk
      ctx
      Ask.Id.Questionnaire.to_string
      Requests.questionnaires_linked
      ~input:Fun.id
      questionnaires
  ;;

  let insert_link ctx link = Db.exec ctx Requests.link_insert link

  let insert_links ctx = function
    | [] -> Lwt.return_unit
    | links ->
      Db.populate
        ~needs:Requests.write
        ctx
        Sql.links_table
        Sql.links_columns
        Rows.link
        links
  ;;

  let relabel ctx ~handler ~from ~to_ =
    Db.exec ctx Requests.link_relabel (to_, handler, from)
  ;;

  let delete_link ctx ~handler ~label = Db.exec ctx Requests.link_delete (handler, label)

  let member_questionnaires ctx members ~member_label ~questionnaire_label =
    per_chunk
      ctx
      Id.Member.to_string
      Requests.member_questionnaires
      ~input:(fun chunk -> member_label, questionnaire_label, chunk)
      members
  ;;

  let text_answers ctx members ~member_label ~questionnaire_label =
    per_chunk
      ctx
      Id.Member.to_string
      Requests.text_answers
      ~input:(fun chunk -> questionnaire_label, member_label, chunk)
      members
  ;;
end
