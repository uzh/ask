open Lwt.Syntax

module type S = sig
  module Ask_service : Ask.S

  val find_or_create
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> member:Id.Member.t
    -> member_label:string
    -> templates:(string * Ask.Id.Template.t) list
    -> (Handler.t, Error.t) result Lwt.t

  val create
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> ?id:Id.Handler.t
    -> member:Id.Member.t
    -> member_label:string
    -> (string * Ask.Id.Questionnaire.t) list
    -> (Handler.t, Error.t) result Lwt.t

  val find : (_, [> `Read ]) Veins.Ctx.t -> Id.Handler.t -> Handler.t option Lwt.t

  val find_by_member
    :  (_, [> `Read ]) Veins.Ctx.t
    -> Id.Member.t
    -> member_label:string
    -> Handler.t option Lwt.t

  val find_by_members
    :  (_, [> `Read ]) Veins.Ctx.t
    -> Id.Member.t list
    -> member_label:string
    -> Handler.t list Lwt.t

  val find_by_questionnaire
    :  (_, [> `Read ]) Veins.Ctx.t
    -> Ask.Id.Questionnaire.t
    -> Handler.t option Lwt.t

  val questionnaires
    :  (_, [> `Read ]) Veins.Ctx.t
    -> Handler.t
    -> (string * Ask.Questionnaire.t) list Lwt.t

  val find_questionnaire
    :  (_, [> `Read ]) Veins.Ctx.t
    -> Id.Member.t
    -> member_label:string
    -> questionnaire_label:string
    -> Ask.Questionnaire.t option Lwt.t

  val find_questionnaires
    :  (_, [> `Read ]) Veins.Ctx.t
    -> Id.Member.t list
    -> member_label:string
    -> questionnaire_label:string
    -> (Id.Member.t * Ask.Questionnaire.t) list Lwt.t

  val text_answers
    :  (_, [> `Read ]) Veins.Ctx.t
    -> Id.Member.t list
    -> member_label:string
    -> questionnaire_label:string
    -> questions:Ask.Id.Question.t list
    -> (Id.Member.t * Ask.Id.Question.t * string) list Lwt.t

  val link
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> Id.Handler.t
    -> label:string
    -> Ask.Id.Questionnaire.t
    -> (Handler.t, Error.t) result Lwt.t

  val relabel
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> Id.Handler.t
    -> from:string
    -> to_:string
    -> (Handler.t, Error.t) result Lwt.t

  val unlink
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> ?delete_questionnaire:bool
    -> Id.Handler.t
    -> label:string
    -> (Handler.t, Error.t) result Lwt.t

  val delete
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> ?keep_questionnaires:bool
    -> Id.Handler.t
    -> (unit, Error.t) result Lwt.t
end

module String_set = Set.Make (String)

(* Raised inside a transaction to roll it back with a domain error, and always
   caught by [Make.transaction]. ask's own equivalent is private to ask and
   carries ask's errors. *)
exception Abort of Error.t

(* Both label columns are VARCHAR(255), which counts code points. U+0000 counts
   as invalid, as in ask: PostgreSQL can't store it in text. *)
let max_label = 255

let utf_8_length s =
  let rec count i n =
    if i >= String.length s
    then Some n
    else (
      let decoded = String.get_utf_8_uchar s i in
      if Uchar.utf_decode_is_valid decoded && not (Char.equal s.[i] '\000')
      then count (i + Uchar.utf_decode_length decoded) (n + 1)
      else None)
  in
  count 0 0
;;

let check_label ~allow_empty label =
  let label = Ask.Sanitize.label label in
  match utf_8_length label with
  | Some length when length <= max_label && (allow_empty || length > 0) -> Ok label
  | Some _ | None -> Error (Error.Invalid_label label)
;;

let check_member_label = check_label ~allow_empty:true
let check_questionnaire_label = check_label ~allow_empty:false

(* The pairs with their labels checked and trimmed. Labels are unique per
   handler, so a label listed twice is taken by the first. *)
let check_labelled pairs =
  let rec check seen checked = function
    | [] -> Ok (List.rev checked)
    | (label, value) :: rest ->
      (match check_questionnaire_label label with
       | Error _ as error -> error
       | Ok label when String_set.mem label seen -> Error (Error.Label_taken label)
       | Ok label -> check (String_set.add label seen) ((label, value) :: checked) rest)
  in
  check String_set.empty [] pairs
;;

let ( let*? ) result f =
  match result with
  | Ok value -> f value
  | Error _ as error -> Lwt.return error
;;

let find_link label (handler : Handler.t) =
  List.find_opt (fun (link : Handler.link) -> String.equal link.label label) handler.links
;;

let has_label label handler = Option.is_some (find_link label handler)

(* The first label of [templates] that the handler links to a questionnaire
   of another template. *)
let mismatch handler templates =
  List.find_map
    (fun (label, expected) ->
       match find_link label handler with
       | Some link when not (Ask.Id.Template.equal link.template expected) ->
         Some (Error.Template_mismatch { label; expected })
       | Some _ | None -> None)
    templates
;;

let missing handler templates =
  List.filter (fun (label, _) -> not (has_label label handler)) templates
;;

let first_duplicate equal items =
  let rec find seen = function
    | [] -> None
    | item :: rest ->
      if List.exists (equal item) seen then Some item else find (item :: seen) rest
  in
  find [] items
;;

(* The member key is reported first: a caller that retries with the same id
   and member sees the handler it created before. *)
let handler_taken id ~member ~member_label probed =
  let same_key (_, found_member, found_label) =
    Id.Member.equal found_member member && String.equal found_label member_label
  in
  let same_id (found, _, _) = Id.Handler.equal found id in
  match List.find_opt same_key probed, List.find_opt same_id probed with
  | Some _, _ -> Some (Error.Handler_exists { member; member_label })
  | None, Some (_, member, member_label) ->
    Some (Error.Handler_exists { member; member_label })
  | None, None -> None
;;

(* The positions of the first occurrence of each key, for ordering results as
   the caller listed the keys. *)
let positions
      (type key map)
      ~(add : key -> int -> map -> map)
      ~(mem : key -> map -> bool)
      ~empty
      keys
  : map
  =
  let _, positions =
    List.fold_left
      (fun (index, positions) key ->
         if mem key positions
         then index + 1, positions
         else index + 1, add key index positions)
      (0, empty)
      keys
  in
  positions
;;

let member_positions =
  positions ~add:Id.Member.Map.add ~mem:Id.Member.Map.mem ~empty:Id.Member.Map.empty
;;

let question_positions =
  positions
    ~add:Ask.Id.Question.Map.add
    ~mem:Ask.Id.Question.Map.mem
    ~empty:Ask.Id.Question.Map.empty
;;

let in_transaction (type maybe_txn) (ctx : (maybe_txn, _) Veins.Ctx.t) =
  match Veins.Ctx.txn ctx with
  | Yes -> true
  | No -> false
;;

module Make (Ask_service : Ask.S) = struct
  module Ask_service = Ask_service
  module Db = Ask_service.Db
  module Repo = Repo.Make (Db)

  (* veins' with_transaction commits when its function returns, also with an
     [Error], and rolls back only when it raises. Raising [Abort] rolls an
     [Error] back in every transaction the integrator starts. In a host's
     transaction it only unwinds the integrator's part, which is why every
     operation decides its errors before its first write. *)
  let transaction ctx f =
    Lwt.catch
      (fun () ->
         let+ value =
           Db.with_transaction ctx (fun tx ->
             let* result = f tx in
             match result with
             | Ok value -> Lwt.return value
             | Error error -> Lwt.fail (Abort error))
         in
         Ok value)
      (function
        | Abort error -> Lwt.return_error error
        | exn -> Lwt.reraise exn)
  ;;

  (* The handler as it is now. Every operation takes its row locks before
     its first plain read, so this read, under the handler's lock, sees what
     the previous holders of the lock committed (see [Sql]). The lock keeps
     the row; [None] means a host transaction read before the integrator
     locked, and its snapshot predates the handler. *)
  let reread tx ~internal ~id =
    let+ handler = Repo.find_internal tx internal in
    Option.to_result handler ~none:(Error.Handler_not_found id)
  ;;

  (* Locks the handler, which serialises every writer of its links, then
     takes the operation's other locks ([lock_more]), and only then reads
     the handler. *)
  let with_locks tx id ~lock_more f =
    let* internal = Repo.lock tx id in
    match internal with
    | None -> Lwt.return_error (Error.Handler_not_found id)
    | Some internal ->
      let* more = lock_more () in
      let* handler = reread tx ~internal ~id in
      let*? handler = handler in
      f internal handler more
  ;;

  let with_locked tx id f =
    with_locks tx id ~lock_more:Lwt.return (fun internal handler () -> f internal handler)
  ;;

  let instantiate_all tx templates =
    let rec instantiate done_ = function
      | [] -> Lwt.return_ok (List.rev done_)
      | (label, template) :: rest ->
        let* instantiated = Ask_service.Questionnaires.instantiate tx template in
        (match instantiated with
         | Ok questionnaire -> instantiate ((label, questionnaire) :: done_) rest
         | Error error -> Lwt.return_error (Error.Ask error))
    in
    instantiate [] templates
  ;;

  (* The links of [labelled] by internal ids, which [locked] maps the
     questionnaires to. *)
  let links_of ~handler ~locked labelled =
    List.filter_map
      (fun (label, questionnaire) ->
         List.find_map
           (fun (internal, found) ->
              if Ask.Id.Questionnaire.equal found questionnaire
              then Some { Rows.handler; questionnaire = internal; label }
              else None)
           locked)
      labelled
  ;;

  (* Under the handler's lock: instantiates and links the labels that are
     still missing. A concurrent call that created them first held the lock
     until it committed, so this one finds them and writes nothing. *)
  let complete tx ~internal ~id templates =
    let* handler = reread tx ~internal ~id in
    let*? handler = handler in
    match mismatch handler templates, missing handler templates with
    | Some error, _ -> Lwt.return_error error
    | None, [] -> Lwt.return_ok handler
    | None, missing ->
      let* instantiated = instantiate_all tx missing in
      let*? labelled = instantiated in
      (* [instantiate] returns the public ids only. The rows are this
         transaction's own, so their locks wait for no one. *)
      let* locked = Repo.lock_questionnaires tx (List.map snd labelled) in
      let* () = Repo.insert_links tx (links_of ~handler:internal ~locked labelled) in
      let* () = Repo.touch tx internal in
      reread tx ~internal ~id
  ;;

  let find_or_create ctx ~member ~member_label ~templates =
    let*? member_label = check_member_label member_label in
    let*? templates = check_labelled templates in
    (* In a transaction the fast path would be the transaction's first plain
       read, before the handler's lock, and on MariaDB the slow path would
       then read that stale snapshot. *)
    let* found =
      if in_transaction ctx
      then Lwt.return_none
      else Repo.find_by_member ctx member ~member_label
    in
    match found with
    | Some handler when List.is_empty (missing handler templates) ->
      Lwt.return
        (Option.fold (mismatch handler templates) ~none:(Ok handler) ~some:Result.error)
    | Some _ | None ->
      transaction ctx (fun tx ->
        (* The share lock keeps the templates until they are instantiated, so
           Template_not_found is decided here, before the first write. *)
        let* existing = Repo.lock_templates tx (List.map snd templates) in
        match
          List.find_opt
            (fun (_, template) ->
               not (List.exists (Ask.Id.Template.equal template) existing))
            templates
        with
        | Some (_, template) ->
          Lwt.return_error (Error.Ask (Ask.Error.Template_not_found template))
        | None ->
          (* Neither form raises when the handler exists, so concurrent calls
             don't abort, and both leave the handler locked: concurrent calls
             serialise here, and no delete can come between this and the
             lock that returns its ids. When the handler existed, nothing
             was changed. *)
          let* () = Repo.ensure tx (Id.Handler.create ()) ~member ~member_label in
          let* internal, id = Repo.lock_by_member tx member ~member_label in
          complete tx ~internal ~id templates)
  ;;

  let create ctx ?(id = Id.Handler.create ()) ~member ~member_label links =
    let*? member_label = check_member_label member_label in
    let*? links = check_labelled links in
    let questionnaires = List.map snd links in
    match first_duplicate Ask.Id.Questionnaire.equal questionnaires with
    | Some questionnaire -> Lwt.return_error (Error.Questionnaire_linked questionnaire)
    | None ->
      transaction ctx (fun tx ->
        let* locked = Repo.lock_questionnaires tx questionnaires in
        let found questionnaire =
          List.exists
            (fun (_, found) -> Ask.Id.Questionnaire.equal found questionnaire)
            locked
        in
        match
          List.find_opt (fun questionnaire -> not (found questionnaire)) questionnaires
        with
        | Some questionnaire ->
          Lwt.return_error (Error.Questionnaire_not_found questionnaire)
        | None ->
          let* linked = Repo.linked tx questionnaires in
          (match
             List.find_opt
               (fun questionnaire ->
                  List.exists (Ask.Id.Questionnaire.equal questionnaire) linked)
               questionnaires
           with
           | Some questionnaire ->
             Lwt.return_error (Error.Questionnaire_linked questionnaire)
           | None ->
             let* probed = Repo.probe tx id ~member ~member_label in
             (match handler_taken id ~member ~member_label probed with
              | Some error -> Lwt.return_error error
              | None ->
                let* inserted = Repo.insert tx id ~member ~member_label in
                (match inserted with
                 | None ->
                   (* PostgreSQL only: a concurrent call took the id or the
                      member key after the probe, and nothing was written. That
                      call has committed, so probing again finds it. *)
                   let+ probed = Repo.probe tx id ~member ~member_label in
                   Error
                     (Option.value
                        (handler_taken id ~member ~member_label probed)
                        ~default:(Error.Handler_exists { member; member_label }))
                 | Some internal ->
                   let* () =
                     Repo.insert_links tx (links_of ~handler:internal ~locked links)
                   in
                   reread tx ~internal ~id))))
  ;;

  let find ctx id = Repo.find ctx id

  let find_by_member ctx member ~member_label =
    Repo.find_by_member ctx member ~member_label:(Ask.Sanitize.label member_label)
  ;;

  let find_by_members ctx members ~member_label =
    Repo.find_by_members ctx members ~member_label:(Ask.Sanitize.label member_label)
  ;;

  let find_by_questionnaire ctx questionnaire =
    Repo.find_by_questionnaire ctx questionnaire
  ;;

  let questionnaires ctx (handler : Handler.t) =
    let+ found =
      Ask_service.Questionnaires.find_many
        ctx
        (List.map (fun (link : Handler.link) -> link.questionnaire) handler.links)
    in
    List.filter_map
      (fun (link : Handler.link) ->
         List.find_opt
           (fun (questionnaire : Ask.Questionnaire.t) ->
              Ask.Id.Questionnaire.equal questionnaire.id link.questionnaire)
           found
         |> Option.map (fun questionnaire -> link.label, questionnaire))
      handler.links
  ;;

  let find_questionnaires ctx members ~member_label ~questionnaire_label =
    let* owned =
      Repo.member_questionnaires
        ctx
        members
        ~member_label:(Ask.Sanitize.label member_label)
        ~questionnaire_label:(Ask.Sanitize.label questionnaire_label)
    in
    let+ found = Ask_service.Questionnaires.find_many ctx (List.map snd owned) in
    let by_id =
      List.fold_left
        (fun by_id (questionnaire : Ask.Questionnaire.t) ->
           Ask.Id.Questionnaire.Map.add questionnaire.id questionnaire by_id)
        Ask.Id.Questionnaire.Map.empty
        found
    in
    let by_member =
      List.fold_left
        (fun by_member (member, questionnaire) ->
           match Ask.Id.Questionnaire.Map.find_opt questionnaire by_id with
           | Some questionnaire -> Id.Member.Map.add member questionnaire by_member
           | None -> by_member)
        Id.Member.Map.empty
        owned
    in
    (* Each member once, at its first position in [members]. *)
    member_positions members
    |> Id.Member.Map.bindings
    |> List.sort (fun (_, a) (_, b) -> Int.compare a b)
    |> List.filter_map (fun (member, _) ->
      Id.Member.Map.find_opt member by_member
      |> Option.map (fun questionnaire -> member, questionnaire))
  ;;

  let find_questionnaire ctx member ~member_label ~questionnaire_label =
    let+ found = find_questionnaires ctx [ member ] ~member_label ~questionnaire_label in
    Option.map snd (List.nth_opt found 0)
  ;;

  let text_answers ctx members ~member_label ~questionnaire_label ~questions =
    match members, questions with
    | [], _ | _, [] -> Lwt.return []
    | members, questions ->
      let+ answers =
        Repo.text_answers
          ctx
          members
          ~member_label:(Ask.Sanitize.label member_label)
          ~questionnaire_label:(Ask.Sanitize.label questionnaire_label)
      in
      let members = member_positions members in
      let questions = question_positions questions in
      List.filter_map
        (fun ((member, question, _) as answer) ->
           match
             ( Id.Member.Map.find_opt member members
             , Ask.Id.Question.Map.find_opt question questions )
           with
           | Some member, Some question -> Some ((member, question), answer)
           | None, _ | _, None -> None)
        answers
      |> List.stable_sort (fun ((member_a, question_a), _) ((member_b, question_b), _) ->
        match Int.compare member_a member_b with
        | 0 -> Int.compare question_a question_b
        | order -> order)
      |> List.map snd
  ;;

  let link ctx id ~label questionnaire =
    let*? label = check_questionnaire_label label in
    transaction ctx (fun tx ->
      with_locks
        tx
        id
        ~lock_more:(fun () -> Repo.lock_questionnaires tx [ questionnaire ])
        (fun internal handler locked ->
           if has_label label handler
           then Lwt.return_error (Error.Label_taken label)
           else (
             match locked with
             | [] -> Lwt.return_error (Error.Questionnaire_not_found questionnaire)
             | (internal_questionnaire, _) :: _ ->
               let* linked = Repo.linked tx [ questionnaire ] in
               if not (List.is_empty linked)
               then Lwt.return_error (Error.Questionnaire_linked questionnaire)
               else
                 let* () =
                   Repo.insert_link
                     tx
                     { handler = internal; questionnaire = internal_questionnaire; label }
                 in
                 let* () = Repo.touch tx internal in
                 reread tx ~internal ~id)))
  ;;

  let relabel ctx id ~from ~to_ =
    let*? to_ = check_questionnaire_label to_ in
    let from = Ask.Sanitize.label from in
    transaction ctx (fun tx ->
      with_locked tx id (fun internal handler ->
        if not (has_label from handler)
        then Lwt.return_error (Error.Label_not_found from)
        else if String.equal from to_
        then Lwt.return_ok handler
        else if has_label to_ handler
        then Lwt.return_error (Error.Label_taken to_)
        else
          let* () = Repo.relabel tx ~handler:internal ~from ~to_ in
          let* () = Repo.touch tx internal in
          reread tx ~internal ~id))
  ;;

  let unlink ctx ?(delete_questionnaire = false) id ~label =
    let label = Ask.Sanitize.label label in
    transaction ctx (fun tx ->
      with_locked tx id (fun internal handler ->
        match find_link label handler with
        | None -> Lwt.return_error (Error.Label_not_found label)
        | Some link ->
          (* Deleting the questionnaire removes the link by cascade, and
             releases its files after the commit. *)
          let* () =
            if delete_questionnaire
            then Ask_service.Questionnaires.delete tx [ link.questionnaire ]
            else Repo.delete_link tx ~handler:internal ~label
          in
          let* () = Repo.touch tx internal in
          reread tx ~internal ~id))
  ;;

  let delete ctx ?(keep_questionnaires = false) id =
    transaction ctx (fun tx ->
      with_locked tx id (fun internal (handler : Handler.t) ->
        let* () =
          if keep_questionnaires
          then Lwt.return_unit
          else
            Ask_service.Questionnaires.delete
              tx
              (List.map (fun (link : Handler.link) -> link.questionnaire) handler.links)
        in
        let+ () = Repo.delete tx internal in
        Ok ()))
  ;;
end
