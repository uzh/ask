open Lwt.Syntax

type loaded =
  { questionnaire : Questionnaire.t
  ; id : int
  ; template : int
  ; version : int
  ; mappings : int Id.Question.Map.t
  }

type question_probe =
  { question_exists : bool
  ; order_taken : bool
  }

(* Mappings and answers have UUIDs of their own that ask never reads back. One
   generator serves both; ask runs on Lwt in a single domain, so it is never
   used concurrently. *)
let generate = lazy (Uuidm.v4_gen (Random.State.make_self_init ()))
let fresh_uuid () = Uuidm.to_string (Lazy.force generate ())

let questions_of (rows : Rows.question option list) =
  List.filter_map Fun.id rows
  |> List.map (fun ({ order; question; _ } : Rows.question) -> order, question)
;;

let template_of_rows : Rows.template_row list -> Template.t option = function
  | [] -> None
  | ({ template; label; description; _ } : Rows.template_row) :: _ as rows ->
    Some
      (Template.create
         ~id:template
         ~label
         ?description
         (questions_of
            (List.map (fun ({ question; _ } : Rows.template_row) -> question) rows)))
;;

let loaded_of_rows (header : Rows.header) (rows : Rows.load list) =
  let questions = List.filter_map (fun ({ question; _ } : Rows.load) -> question) rows in
  let template =
    Template.create
      ~id:header.template
      ~label:header.label
      ?description:header.description
      (questions_of (List.map Option.some questions))
  in
  let answers =
    List.filter_map
      (fun ({ question; answer; _ } : Rows.load) ->
         match question, answer with
         | Some { question; _ }, Some answer -> Some (question.id, answer)
         | None, _ | _, None -> None)
      rows
  in
  let mappings =
    List.fold_left
      (fun mappings ({ mapping; question; _ } : Rows.question) ->
         Id.Question.Map.add question.id mapping mappings)
      Id.Question.Map.empty
      questions
  in
  { questionnaire = Questionnaire.create ~id:header.questionnaire template answers
  ; id = header.internal_id
  ; template = header.internal_template
  ; version = header.version
  ; mappings
  }
;;

(* The load statement orders its rows by questionnaire, so each
   questionnaire's rows are consecutive. *)
let loaded_of_load_rows (rows : Rows.load list) =
  let close group =
    match List.rev group with
    | [] -> None
    | ({ header; _ } : Rows.load) :: _ as rows -> Some (loaded_of_rows header rows)
  in
  let rec split done_ group = function
    | [] -> List.rev (Option.to_list (close group) @ done_)
    | (row : Rows.load) :: rest ->
      (match group with
       | (previous : Rows.load) :: _
         when previous.header.internal_id <> row.header.internal_id ->
         split (Option.to_list (close group) @ done_) [ row ] rest
       | _ -> split done_ (row :: group) rest)
  in
  split [] [] rows
;;

(* The grace period in whole microseconds, the unit of the cutoff in SQL. *)
let microseconds span =
  if Ptime.Span.compare span Ptime.Span.zero <= 0
  then 0L
  else (
    let days, picoseconds = Ptime.Span.to_d_ps span in
    Int64.(add (mul (of_int days) 86_400_000_000L) (div picoseconds (of_int 1_000_000))))
;;

module Make (Db : Veins.Pools_sig.Sig) = struct
  (* Runs [request size chunk] for every chunk of [ids], one after the other,
     and concatenates the rows. *)
  let per_chunk ctx to_string request ids =
    let+ rows =
      Lwt_list.map_s
        (fun chunk -> Db.collect ctx (request (List.length chunk)) chunk)
        (Bucket.chunks (List.map to_string ids))
    in
    List.concat rows
  ;;

  let probe_template ctx id ~label = Db.collect ctx Requests.template_probe (id, label)

  let probe_template_latest ctx id ~label =
    Db.collect ctx Requests.template_probe_latest (id, label)
  ;;

  (* PostgreSQL skips a conflicting row (ON CONFLICT DO NOTHING). MariaDB has
     no such clause without also ignoring other errors (INSERT IGNORE), so its
     duplicate-key error is caught: InnoDB undoes only the statement, and the
     transaction goes on. *)
  let insert_template ctx id ~label ~description =
    Lwt.catch
      (fun () -> Db.find_opt ctx Requests.template_insert (id, label, description))
      (fun exn ->
         match Veins.Error.cause_of_exn exn with
         | Some `Unique_violation -> Lwt.return_none
         | Some _ | None -> Lwt.reraise exn)
  ;;

  let find_template ctx id =
    let+ rows = Db.collect ctx Requests.template_find id in
    template_of_rows rows
  ;;

  let find_template_by_label ctx label =
    let+ rows = Db.collect ctx Requests.template_find_by_label label in
    template_of_rows rows
  ;;

  let lock_template ctx id = Db.find_opt ctx Requests.template_lock id

  let probe_question ctx ~template id ~order =
    let+ question_exists, order_taken =
      Db.find ctx Requests.question_probe (id, template, order)
    in
    { question_exists; order_taken }
  ;;

  let insert_question ctx question = Db.find ctx Requests.question_insert question

  let insert_mapping ctx ~template ~question ~order ~required =
    Db.exec
      ctx
      Requests.mapping_insert
      (fresh_uuid (), { Rows.template; question; order; required })
  ;;

  let find_mapping ctx ~template question =
    Db.find_opt ctx Requests.mapping_find (template, question)
  ;;

  let set_required ctx ~mapping required =
    Db.exec ctx Requests.mapping_set_required (required, mapping)
  ;;

  let questionnaire_exists ctx id = Db.find ctx Requests.questionnaire_exists id

  let insert_questionnaire ctx id ~template =
    Db.find_opt ctx Requests.questionnaire_insert (id, template)
  ;;

  let load_many ctx ids =
    let+ rows = per_chunk ctx Id.Questionnaire.to_string Requests.load ids in
    let found =
      List.fold_left
        (fun found loaded ->
           Id.Questionnaire.Map.add loaded.questionnaire.id loaded found)
        Id.Questionnaire.Map.empty
        (loaded_of_load_rows rows)
    in
    (* Each id once, at its first position in [ids]. *)
    let _, loaded =
      List.fold_left
        (fun (seen, loaded) id ->
           if Id.Questionnaire.Set.mem id seen
           then seen, loaded
           else (
             let seen = Id.Questionnaire.Set.add id seen in
             match Id.Questionnaire.Map.find_opt id found with
             | Some questionnaire -> seen, questionnaire :: loaded
             | None -> seen, loaded))
        (Id.Questionnaire.Set.empty, [])
        ids
    in
    List.rev loaded
  ;;

  let load ctx id =
    let+ loaded = load_many ctx [ id ] in
    List.nth_opt loaded 0
  ;;

  let load_locked ctx id =
    let+ rows = Db.collect ctx Requests.load_locked id in
    List.nth_opt (loaded_of_load_rows rows) 0
  ;;

  let lock_questionnaire ctx id = Db.find_opt ctx Requests.questionnaire_lock id
  let bump_version ctx id = Db.exec ctx Requests.questionnaire_bump id
  let find_file ctx id = Db.find_opt ctx Requests.file_find id
  let upsert_answer ctx answer = Db.exec ctx Requests.answer_upsert (fresh_uuid (), answer)

  let delete_answer ctx ~questionnaire ~template ~mapping =
    Db.exec ctx Requests.answer_delete (questionnaire, template, mapping)
  ;;

  let lock_questionnaires ctx ids =
    let+ found =
      per_chunk ctx Id.Questionnaire.to_string Requests.questionnaires_lock ids
    in
    List.length found
  ;;

  let release_questionnaire_files ctx ids =
    per_chunk ctx Id.Questionnaire.to_string Requests.questionnaires_release_files ids
  ;;

  let delete_questionnaires ctx ids =
    Lwt_list.iter_s
      (fun chunk ->
         Db.exec ctx (Requests.questionnaires_delete (List.length chunk)) chunk)
      (Bucket.chunks (List.map Id.Questionnaire.to_string ids))
  ;;

  let insert_pending ctx id = Db.exec ctx Requests.ledger_insert_pending id
  let insert_released ctx id = Db.exec ctx Requests.ledger_insert_released id
  let activate ctx ids = per_chunk ctx Id.Storage.to_string Requests.ledger_activate ids
  let delete_released ctx id = Db.exec ctx Requests.ledger_delete_released id

  (* veins' statements don't report the affected rows, which is the count the
     sweeper reports; MariaDB 10.6 has no [UPDATE … RETURNING] to count them
     otherwise. Every matched row changes its state, so MariaDB's count of
     changed rows is the count of claimed rows. *)
  let claim_stale ctx ~grace =
    let request = Requests.ledger_claim_stale in
    Db.query
      ~needs:(Veins.Request.needs request)
      ctx
      (fun (module Connection : Caqti_lwt.CONNECTION) ->
         let* result =
           Connection.exec_with_affected_count
             (Veins.Request.caqti request)
             (microseconds grace)
         in
         match result with
         | Ok count -> Lwt.return_ok count
         | Error (#Caqti.Error.t as error) -> Lwt.return_error error
         | Error `Unsupported ->
           (* Both drivers ask supports count affected rows. *)
           Lwt.fail (Veins.Error.Exn (Unsupported "affected row count")))
  ;;

  let released ctx ~limit = Db.collect ctx Requests.ledger_released (max 0 limit)
end
