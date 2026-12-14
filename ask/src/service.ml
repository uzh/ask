open Lwt.Syntax

type file_owner =
  { questionnaire : Id.Questionnaire.t
  ; question : Id.Question.t
  ; file : Answer.file
  }
[@@deriving eq, show]

type report =
  { claimed : int
  ; deleted : int
  ; failed : int
  }
[@@deriving eq, show]

module type S = sig
  module Db : Veins.Pools_sig.Sig

  module Templates : sig
    val create
      :  (_, [> `Read | `Write ]) Veins.Ctx.t
      -> ?id:Id.Template.t
      -> label:string
      -> ?description:string
      -> unit
      -> (Id.Template.t, Error.t) result Lwt.t

    val find : (_, [> `Read ]) Veins.Ctx.t -> Id.Template.t -> Template.t option Lwt.t
    val find_by_label : (_, [> `Read ]) Veins.Ctx.t -> string -> Template.t option Lwt.t

    val add_question
      :  (_, [> `Read | `Write ]) Veins.Ctx.t
      -> template:Id.Template.t
      -> order:int
      -> Question.t
      -> (unit, Error.t) result Lwt.t

    val set_required
      :  (_, [> `Read | `Write ]) Veins.Ctx.t
      -> template:Id.Template.t
      -> Id.Question.t
      -> bool
      -> (unit, Error.t) result Lwt.t
  end

  module Questionnaires : sig
    val instantiate
      :  (_, [> `Read | `Write ]) Veins.Ctx.t
      -> ?id:Id.Questionnaire.t
      -> Id.Template.t
      -> (Id.Questionnaire.t, Error.t) result Lwt.t

    val find
      :  (_, [> `Read ]) Veins.Ctx.t
      -> Id.Questionnaire.t
      -> Questionnaire.t option Lwt.t

    val find_many
      :  (_, [> `Read ]) Veins.Ctx.t
      -> Id.Questionnaire.t list
      -> Questionnaire.t list Lwt.t

    type nonrec file_owner = file_owner =
      { questionnaire : Id.Questionnaire.t
      ; question : Id.Question.t
      ; file : Answer.file
      }

    val find_file : (_, [> `Read ]) Veins.Ctx.t -> Id.Storage.t -> file_owner option Lwt.t

    val answer
      :  (Veins.Ctx.no_transaction, [> `Read | `Write ]) Veins.Ctx.t
      -> required:Questionnaire.required
      -> Id.Questionnaire.t
      -> (Id.Question.t * Answer_input.t) list
      -> (unit, Error.t) result Lwt.t

    val answer_texts
      :  (_, [> `Read | `Write ]) Veins.Ctx.t
      -> required:Questionnaire.required
      -> Id.Questionnaire.t
      -> (Id.Question.t * string option) list
      -> (unit, Error.t) result Lwt.t

    val delete
      :  (_, [> `Read | `Write ]) Veins.Ctx.t
      -> Id.Questionnaire.t list
      -> unit Lwt.t
  end

  module Maintenance : sig
    type nonrec report = report =
      { claimed : int
      ; deleted : int
      ; failed : int
      }

    val pp_report : Format.formatter -> report -> unit
    val show_report : report -> string

    val sweep
      :  (Veins.Ctx.no_transaction, [> `Read | `Write ]) Veins.Ctx.t
      -> ?grace:Ptime.Span.t
      -> ?limit:int
      -> unit
      -> report Lwt.t

    val flush : unit -> unit Lwt.t
  end
end

(* The problems of one text field of a template, at most one: an invalid
   encoding makes the length meaningless. *)
let check_field ~field ~max value : Error.definition list =
  match Utf8.length value with
  | None -> [ Error.Invalid_encoding field ]
  | Some length when length > max -> [ Error.Too_long { field; max } ]
  | Some _ -> []
;;

(* [label] is trimmed already. *)
let check_template ~label ~description =
  let label =
    if String.equal label ""
    then [ Error.Empty "label" ]
    else check_field ~field:"label" ~max:Limits.template_label label
  in
  let description =
    match description with
    | None -> []
    | Some description ->
      check_field ~field:"description" ~max:Limits.template_description description
  in
  match label @ description with
  | [] -> Ok ()
  | errors -> Error (Error.Invalid_template errors)
;;

(* Which of [id] and [label] the templates [probed] already use. The id is
   reported first: a caller that retries with the same id and label sees the
   template it created before. *)
let template_taken id ~label probed =
  if List.exists (fun (found, _) -> Id.Template.equal found id) probed
  then Some (Error.Template_exists id)
  else if List.exists (fun (_, found) -> String.equal found label) probed
  then Some (Error.Template_label_taken label)
  else None
;;

let check_question (question : Question.t) ~order =
  let definition =
    match Question.check question with
    | Ok () -> []
    | Error errors -> errors
  in
  match definition @ if order < 0 then [ Error.Invalid_order order ] else [] with
  | [] -> Ok ()
  | errors -> Error (Error.Invalid_question { question = question.id; errors })
;;

let submitted inputs =
  List.map (fun (question, input) -> question, Validation.Submitted input) inputs
;;

let has_file inputs =
  List.exists
    (fun (_, (input : Answer_input.t)) ->
       match input with
       | File _ -> true
       | Text _ | Clear -> false)
    inputs
;;

(* The inputs of the second plan, under the lock: each submitted file is the
   one stored under the first plan, so it is checked against the reloaded
   definition without being decoded again. *)
let with_uploaded uploads inputs =
  let uploaded =
    List.fold_left
      (fun uploaded (question, file) -> Id.Question.Map.add question file uploaded)
      Id.Question.Map.empty
      uploads
  in
  List.map
    (fun (question, (input : Answer_input.t)) ->
       match input, Id.Question.Map.find_opt question uploaded with
       | File _, Some file -> question, Validation.Uploaded file
       | (File _ | Text _ | Clear), _ -> question, Validation.Submitted input)
    inputs
;;

let report_of ({ claimed; deleted; failed } : Ledger.report) =
  { claimed; deleted; failed }
;;

let questionnaire_of ({ questionnaire; _ } : Repo.loaded) = questionnaire

let storage_ids uploads =
  List.map (fun (_, (file : Validation.file)) -> file.storage_id) uploads
;;

module Make (Db : Veins.Pools_sig.Sig) (St : Storage.S) = struct
  module Db = Db
  module Repo = Repo.Make (Db)
  module Ledger = Ledger.Make (Db) (St)
  module Tx = Tx.Make (Db)

  module Templates = struct
    let create ctx ?(id = Id.Template.create ()) ~label ?description () =
      let label = Sanitize.label label in
      match check_template ~label ~description with
      | Error _ as error -> Lwt.return error
      | Ok () ->
        Tx.run ctx (fun tx ->
          let* probed = Repo.probe_template tx id ~label in
          match template_taken id ~label probed with
          | Some error -> Lwt.return_error error
          | None ->
            let* inserted = Repo.insert_template tx id ~label ~description in
            (match inserted with
             | Some (_ : int) -> Lwt.return_ok id
             | None ->
               (* PostgreSQL only: a concurrent call took the id or the label
                  after the probe, and nothing was written. That call has
                  committed, so probing again finds it. *)
               let+ probed = Repo.probe_template tx id ~label in
               Error
                 (Option.value
                    (template_taken id ~label probed)
                    ~default:(Error.Template_exists id))))
    ;;

    let find ctx id = Repo.find_template ctx id
    let find_by_label ctx label = Repo.find_template_by_label ctx (Sanitize.label label)

    let add_question ctx ~template ~order (question : Question.t) =
      match check_question question ~order with
      | Error _ as error -> Lwt.return error
      | Ok () ->
        Tx.run ctx (fun tx ->
          (* The template's lock serialises the writers of its mappings, so
             the probe still holds when the mapping is inserted. *)
          let* locked = Repo.lock_template tx template in
          match locked with
          | None -> Lwt.return_error (Error.Template_not_found template)
          | Some internal ->
            let* probe = Repo.probe_question tx ~template:internal question.id ~order in
            if probe.question_exists
            then Lwt.return_error (Error.Question_exists question.id)
            else if probe.order_taken
            then Lwt.return_error (Error.Question_order_taken { template; order })
            else
              let* question_id = Repo.insert_question tx question in
              let+ () =
                Repo.insert_mapping
                  tx
                  ~template:internal
                  ~question:question_id
                  ~order
                  ~required:question.required
              in
              Ok ())
    ;;

    let set_required ctx ~template question required =
      let* mapping = Repo.find_mapping ctx ~template question in
      match mapping with
      | None -> Lwt.return_error (Error.Question_not_in_template { template; question })
      | Some mapping ->
        let+ () = Repo.set_required ctx ~mapping required in
        Ok ()
    ;;
  end

  module Questionnaires = struct
    type nonrec file_owner = file_owner =
      { questionnaire : Id.Questionnaire.t
      ; question : Id.Question.t
      ; file : Answer.file
      }

    let insert ctx id ~template =
      let+ inserted = Repo.insert_questionnaire ctx id ~template in
      match inserted with
      | Some (_ : int) -> Ok id
      | None -> Error (Error.Template_not_found template)
    ;;

    let instantiate ctx ?id template =
      match id with
      | None -> insert ctx (Id.Questionnaire.create ()) ~template
      | Some id ->
        let* exists = Repo.questionnaire_exists ctx id in
        if exists
        then Lwt.return_error (Error.Questionnaire_exists id)
        else insert ctx id ~template
    ;;

    let find ctx id =
      let+ loaded = Repo.load ctx id in
      Option.map questionnaire_of loaded
    ;;

    let find_many ctx ids =
      let+ loaded = Repo.load_many ctx ids in
      List.map questionnaire_of loaded
    ;;

    let find_file ctx id =
      let+ found = Repo.find_file ctx id in
      Option.map
        (fun ({ questionnaire; question; file } : Rows.file_owner) ->
           { questionnaire; question; file })
        found
    ;;

    let apply tx : Plan.write -> unit Lwt.t = function
      | Upsert answer -> Repo.upsert_answer tx answer
      | Delete { questionnaire; template; mapping } ->
        Repo.delete_answer tx ~questionnaire ~template ~mapping
    ;;

    (* Reloads the questionnaire for [write], which holds its lock [locked].

       The plain read comes first. On MariaDB a locking read of the answers
       would take shared gap locks on their unique index, where concurrent
       writers of other questionnaires insert, and deadlock them. The plain
       read is current when the transaction's read view starts at it, after
       the lock, which is the case in every transaction ask starts. A host's
       transaction that read before may have a view from before the lock,
       and then the answers may be stale. Every writer bumps the version
       under the lock, so the same internal id and version as the lock's
       mean the answers are the committed ones. Otherwise, on MariaDB only
       and only in such a host transaction, the locking read reloads them,
       and its gap locks are accepted on that rare path.

       Template and questions come from the same read view as the answers.
       When the view is older, they may predate a concurrent [add_question]
       or [set_required]. The write is then ordered before that change, which
       reads no answers, so the outcome is still one of a serial order. *)
    let reload tx id (locked : Rows.locked) =
      let* loaded = Repo.load tx id in
      match loaded with
      | Some loaded
        when Int.equal loaded.id locked.id && Int.equal loaded.version locked.version ->
        Lwt.return_some loaded
      | Some _ | None -> Repo.load_locked tx id
    ;;

    (* Locks the questionnaire, reloads it, plans [inputs] against what is
       stored now and writes the plan, in one transaction, which bumps the
       questionnaire's version when it writes anything. Every error but
       [Conflict] is decided before the first write. [Conflict] comes from
       the activation of uploads, which only [answer] has, on a transaction
       of its own. Returns the files the writes released, to be deleted once
       the transaction committed. *)
    let write ctx ~required id inputs =
      Tx.run ctx (fun tx ->
        let* locked = Repo.lock_questionnaire tx id in
        let* loaded =
          match locked with
          | None -> Lwt.return_none
          | Some locked -> reload tx id locked
        in
        match loaded with
        | None -> Lwt.return_error (Error.Questionnaire_not_found id)
        | Some loaded ->
          (match Plan.make ~required loaded inputs with
           | Error _ as error -> Lwt.return error
           | Ok { writes; uploads; releases } ->
             let* activated =
               match uploads with
               | [] -> Lwt.return_ok ()
               | uploads -> Ledger.activate tx (storage_ids uploads)
             in
             (match activated with
              | Error _ as error -> Lwt.return error
              | Ok () ->
                let* () = Lwt_list.iter_s (apply tx) writes in
                let* () =
                  match writes with
                  | [] -> Lwt.return_unit
                  | _ :: _ -> Repo.bump_version tx loaded.id
                in
                let+ () = Ledger.add_released tx releases in
                Ok releases)))
    ;;

    let upload (file : Validation.file) =
      St.upload
        ~id:file.storage_id
        ~filename:file.filename
        ~size:file.size
        ~mime:file.mime
        ~base64:file.base64
    ;;

    (* Each upload gets a pending ledger row that commits before the file is
       stored, so a crash at any later point leaves the file in the ledger
       for the sweeper. Any failure until the answers are written deletes
       the files again; the ones never stored are deleted too, which the
       storage allows. *)
    let store_and_write ctx ~required id inputs uploads =
      let ids = storage_ids uploads in
      let* written =
        Lwt.catch
          (fun () ->
             let* () = Ledger.add_pending ctx ids in
             let* () = Lwt_list.iter_s (fun (_, file) -> upload file) uploads in
             write ctx ~required id (with_uploaded uploads inputs))
          (fun exn ->
             let* () = Ledger.discard ctx ids in
             Lwt.reraise exn)
      in
      match written with
      | Ok releases ->
        let+ () = Ledger.release_now ctx releases in
        Ok ()
      | Error _ as error ->
        let+ () = Ledger.discard ctx ids in
        error
    ;;

    let answer ctx ~required id inputs =
      if not (has_file inputs)
      then
        let* written = write ctx ~required id (submitted inputs) in
        match written with
        | Error _ as error -> Lwt.return error
        | Ok releases ->
          let+ () = Ledger.release_now ctx releases in
          Ok ()
      else
        (* Files are validated in full before anything is stored, on a load
           that takes no lock: the uploads must not run inside the
           transaction. The plan under the lock checks them again. *)
        let* loaded = Repo.load ctx id in
        match loaded with
        | None -> Lwt.return_error (Error.Questionnaire_not_found id)
        | Some loaded ->
          (match Plan.make ~required loaded (submitted inputs) with
           | Error _ as error -> Lwt.return error
           | Ok { uploads; _ } -> store_and_write ctx ~required id inputs uploads)
    ;;

    let answer_texts ctx ~required id texts =
      let inputs =
        List.map
          (fun (question, text) ->
             ( question
             , match text with
               | Some text -> Answer_input.Text text
               | None -> Answer_input.Clear ))
          texts
      in
      let* written = write ctx ~required id (submitted inputs) in
      match written with
      | Error _ as error -> Lwt.return error
      | Ok releases ->
        let+ () = Ledger.release ctx releases in
        Ok ()
    ;;

    let delete ctx ids =
      match ids with
      | [] -> Lwt.return_unit
      | ids ->
        (* Locking first keeps a concurrent [answer] from adding a file
           between the collection of the files and the delete. *)
        let* released =
          Db.with_transaction ctx (fun tx ->
            let* (_ : int) = Repo.lock_questionnaires tx ids in
            let* released = Repo.release_questionnaire_files tx ids in
            let+ () = Repo.delete_questionnaires tx ids in
            released)
        in
        Ledger.release ctx released
    ;;
  end

  module Maintenance = struct
    type nonrec report = report =
      { claimed : int
      ; deleted : int
      ; failed : int
      }

    let pp_report = pp_report
    let show_report = show_report

    let sweep ctx ?grace ?limit () =
      let+ report = Ledger.sweep ctx ?grace ?limit () in
      report_of report
    ;;

    let flush = Ledger.flush
  end
end
