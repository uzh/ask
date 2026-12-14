open Lwt.Syntax
module T = Caqti.Templater.T
module Handler = Ask_integrator.Handler
module Member = Ask_integrator.Id.Member
module Handler_id = Ask_integrator.Id.Handler

let error = Alcotest.testable Ask_integrator.Error.pp Ask_integrator.Error.equal
let ask_error = Alcotest.testable Ask.Error.pp Ask.Error.equal
let handler = Alcotest.testable Handler.pp Handler.equal
let member = Alcotest.testable Member.pp Member.equal
let question_id = Alcotest.testable Ask.Id.Question.pp Ask.Id.Question.equal
let storage_id = Alcotest.testable Ask.Id.Storage.pp Ask.Id.Storage.equal
let template_id = Alcotest.testable Ask.Id.Template.pp Ask.Id.Template.equal

let questionnaire_id =
  Alcotest.testable Ask.Id.Questionnaire.pp Ask.Id.Questionnaire.equal
;;

let ptime = Alcotest.testable Ptime.pp Ptime.equal

let get name = function
  | Ok value -> value
  | Error e -> Alcotest.failf "%s: %a" name Ask_integrator.Error.pp e
;;

let get_ask name = function
  | Ok value -> value
  | Error e -> Alcotest.failf "%s: %a" name Ask.Error.pp e
;;

let unit result = Result.map (fun (_ : _) -> ()) result

let check_error name expected result =
  Alcotest.(check (result unit error)) name (Error expected) (unit result)
;;

let expect_exn name f check =
  Lwt.try_bind
    f
    (fun (_ : _) -> Alcotest.failf "%s: expected an exception" name)
    (fun exn -> Lwt.return (check exn))
;;

let injected name = function
  | Faulty.Injected -> ()
  | exn ->
    Alcotest.failf
      "%s: expected the injected failure, got %s"
      name
      (Printexc.to_string exn)
;;

let labels (handler : Handler.t) =
  List.map (fun (link : Handler.link) -> link.label) handler.links
;;

let check_labels name expected handler =
  Alcotest.(check (list string)) (name ^ ": labels") expected (labels handler)
;;

let link_of name label (handler : Handler.t) =
  match
    List.find_opt
      (fun (link : Handler.link) -> String.equal link.label label)
      handler.links
  with
  | Some link -> link
  | None -> Alcotest.failf "%s: nothing linked under %S" name label
;;

let linked name label handler = (link_of name label handler).questionnaire

let three name = function
  | [ a; b; c ] -> a, b, c
  | items -> Alcotest.failf "%s: %d items, expected 3" name (List.length items)
;;

let pair name = function
  | [ a; b ] -> a, b
  | items -> Alcotest.failf "%s: %d items, expected 2" name (List.length items)
;;

let int_query sql =
  Caqti.Templater.direct T.(unit -->! int) sql |> Veins.Request.create ~needs:Setup.admin
;;

(* The member label QLU uses. Every handler of the tests has it, the noise
   handlers' too, so a lookup that ignored it would still be caught by the
   member, and the other way round. *)
let member_label = "qlu_attribute"

(* The tables as [Cleanup.tables] names them, for the row deltas. *)
let links_table = "ask_integration_questionnaire_mappings"
let handlers_table = "ask_integration_service_mappings"

let text_question ?(text = "Name") () =
  Ask.Question.make ~text (Ask.Question.text_kind ())
;;

let file_question () =
  Ask.Question.make
    ~text:"CV"
    (File { mime_types = [ "application/pdf" ]; max_file_size_mb = 1 })
;;

let pdf body : Ask.Answer_input.t =
  File { filename = "cv.pdf"; base64 = Base64.encode_string ("%PDF-1.4\n" ^ body) }
;;

(* A host's call that ends in an error, to run on any context. *)
type failing_call =
  { name : string
  ; expected : Ask_integrator.Error.t
  ; call :
      'maybe_txn.
      ('maybe_txn, [ `Read | `Write ]) Veins.Ctx.t
      -> (unit, Ask_integrator.Error.t) result Lwt.t
  }

module Make (Db : Veins.Pools_sig.Sig) = struct
  module Storage =
    Pooled_storage.Make
      (Db)
      (struct
        let label = Setup.label
        let login = Setup.writer_login
      end)

  module Ask_service = Ask.Make (Db) (Storage)
  module Handlers = Ask_integrator.Make (Ask_service)
  module Counted = Counting.Make (Db)
  module Counted_handlers = Ask_integrator.Make (Ask.Make (Counted) (Storage))
  module Faulty_db = Faulty.Make (Db)
  module Faulty_handlers = Ask_integrator.Make (Ask.Make (Faulty_db) (Storage))
  module Cleanup_db = Cleanup.Make (Db)

  let ctx () = Db.label_ctx ~role:Setup.writer Setup.label
  let owner_ctx () = Db.label_ctx ~role:Setup.owner Setup.label

  (* {2 Helpers} *)

  (* Template labels are unique. The counter keeps them apart within a test;
     the cleaner deletes them between tests. *)
  let templates_made = ref 0

  let template ?(questions = [ text_question () ]) () =
    incr templates_made;
    let* created =
      Ask_service.Templates.create
        (ctx ())
        ~label:(Format.asprintf "Template %d" !templates_made)
        ()
    in
    let id = get_ask "create a template" created in
    let+ () =
      Lwt_list.iteri_s
        (fun order question ->
           let+ added =
             Ask_service.Templates.add_question (ctx ()) ~template:id ~order question
           in
           get_ask "add a question" added)
        questions
    in
    id
  ;;

  let instantiate template =
    let+ created = Ask_service.Questionnaires.instantiate (ctx ()) template in
    get_ask "instantiate" created
  ;;

  let instantiate_n template n =
    Lwt_list.map_s (fun () -> instantiate template) (List.init n (fun _ -> ()))
  ;;

  let create ?(member = Member.create ()) links =
    let+ created = Handlers.create (ctx ()) ~member ~member_label links in
    get "create a handler" created
  ;;

  let find_or_create member templates =
    let+ found = Handlers.find_or_create (ctx ()) ~member ~member_label ~templates in
    get "find_or_create" found
  ;;

  let find id =
    let+ found = Handlers.find (ctx ()) id in
    match found with
    | Some found -> found
    | None -> Alcotest.fail "the handler is missing"
  ;;

  (* Two handlers, each linking two fresh questionnaires under "a" and
     "b". *)
  let two_handlers () =
    let* template = template () in
    let* handlers =
      Lwt_list.map_s
        (fun () ->
           let* questionnaires = instantiate_n template 2 in
           create (List.combine [ "a"; "b" ] questionnaires))
        [ (); () ]
    in
    Lwt.return (pair "two handlers" handlers)
  ;;

  (* Two handlers of other members, under the labels the tests use, made
     before the tested ones (see the interface). *)
  let noise () =
    let+ first, second = two_handlers () in
    [ first; second ]
  ;;

  (* The noise handlers, re-read: no test may change them. *)
  let check_noise name noise =
    let+ found = Lwt_list.map_s (fun (h : Handler.t) -> find h.id) noise in
    Alcotest.(check (list handler)) (name ^ ": other handlers untouched") noise found
  ;;

  let count_rows table =
    Db.find (owner_ctx ()) (int_query ("SELECT COUNT(*) FROM " ^ table)) ()
  ;;

  let row_counts () =
    Lwt_list.map_s
      (fun table ->
         let+ n = count_rows table in
         table, n)
      Cleanup.tables
  ;;

  (* [rows_added f] is [f ()]'s value with the number of rows it added
     (or removed) per table, in the order of [Cleanup.tables], leaving out
     the tables it didn't change. *)
  let rows_added f =
    let* before = row_counts () in
    let* value = f () in
    let+ after = row_counts () in
    ( value
    , List.filter_map
        (fun ((table, before), (_, after)) ->
           if before = after then None else Some (table, after - before))
        (List.combine before after) )
  ;;

  let check_rows_added name expected added =
    Alcotest.(check (list (pair string int))) (name ^ ": rows added") expected added
  ;;

  let check_objects name expected =
    Alcotest.(check (list storage_id))
      (name ^ ": stored files")
      (List.sort Ask.Id.Storage.compare expected)
      (Storage.objects ())
  ;;

  let answer questionnaire inputs =
    let+ answered =
      Ask_service.Questionnaires.answer (ctx ()) ~required:`Listed questionnaire inputs
    in
    Alcotest.(check (result unit ask_error)) "answer" (Ok ()) answered
  ;;

  (* A questionnaire of [template] with a text and a file answer, and the
     file's storage id. *)
  let answered_questionnaire template ~(text : Ask.Question.t) ~(file : Ask.Question.t) =
    let* questionnaire = instantiate template in
    let* () = answer questionnaire [ text.id, Text "Ada"; file.id, pdf "cv" ] in
    let+ found = Ask_service.Questionnaires.find (ctx ()) questionnaire in
    match Option.bind found (Ask.Questionnaire.find_item file.id) with
    | Some { answer = Some (File stored); _ } -> questionnaire, stored.storage_id
    | Some _ | None -> Alcotest.fail "expected a file answer"
  ;;

  (* Runs [f] in a host transaction that then rolls back. *)
  let rolled_back f =
    Lwt.catch
      (fun () ->
         Db.transaction_ctx ~role:Setup.writer Setup.label (fun tx ->
           let* () = f tx in
           Lwt.fail Exit))
      (function
        | Exit -> Lwt.return_unit
        | exn -> Lwt.reraise exn)
  ;;

  (* Long enough for the database clock to move on, so that a bumped
     [updated] is later than the one before. *)
  let pause () = Lwt_unix.sleep 0.05
  let flush = Ask_service.Maintenance.flush

  (* {2 Handlers} *)

  let test_create () =
    let* noise = noise () in
    let* template = template () in
    let* questionnaires = instantiate_n template 3 in
    let q1, q2, q3 = three "questionnaires" questionnaires in
    let owner = Member.create () in
    let* created =
      Handlers.create
        (ctx ())
        ~member:owner
        ~member_label
        [ " sample ", q2; "personal_details", q1 ]
    in
    let h = get "create" created in
    check_labels "trimmed, by label" [ "personal_details"; "sample" ] h;
    Alcotest.check member "member" owner h.member;
    Alcotest.(check string) "member label" member_label h.member_label;
    Alcotest.(check (option questionnaire_id))
      "sample"
      (Some q2)
      (Handler.questionnaire " sample" h);
    Alcotest.(check (list template_id))
      "templates"
      [ template; template ]
      (List.map (fun (link : Handler.link) -> link.template) h.links);
    let* found = Handlers.find (ctx ()) h.id in
    Alcotest.(check (option handler)) "find" (Some h) found;
    let* found = Handlers.find_by_member (ctx ()) owner ~member_label in
    Alcotest.(check (option handler)) "find_by_member" (Some h) found;
    let* found = Handlers.find_by_member (ctx ()) owner ~member_label:"other" in
    Alcotest.(check (option handler)) "another member label" None found;
    let* again = Handlers.create (ctx ()) ~member:owner ~member_label [ "general", q3 ] in
    check_error "the same member" (Handler_exists { member = owner; member_label }) again;
    let* again =
      Handlers.create (ctx ()) ~id:h.id ~member:(Member.create ()) ~member_label []
    in
    check_error "the same id" (Handler_exists { member = owner; member_label }) again;
    let* other =
      Handlers.create (ctx ()) ~member:owner ~member_label:"other" [ "general", q3 ]
    in
    let other = get "another member label" other in
    Alcotest.(check bool) "another handler" false (Handler_id.equal h.id other.id);
    let* found = Handlers.find_by_member (ctx ()) owner ~member_label in
    Alcotest.(check (option handler)) "the first one unchanged" (Some h) found;
    check_noise "create" noise
  ;;

  (* A handler without links is found, by every lookup: its read is a real
     LEFT JOIN. *)
  let test_empty_handler_found () =
    let* noise = noise () in
    let first_noise = List.hd noise in
    let owner = Member.create () in
    let* h = create ~member:owner [] in
    check_labels "no links" [] h;
    let* found = Handlers.find (ctx ()) h.id in
    Alcotest.(check (option handler)) "find" (Some h) found;
    let* found = Handlers.find_by_member (ctx ()) owner ~member_label in
    Alcotest.(check (option handler)) "find_by_member" (Some h) found;
    let* found =
      Handlers.find_by_members
        (ctx ())
        [ owner; Member.create (); first_noise.member; owner ]
        ~member_label
    in
    Alcotest.(check (list handler)) "find_by_members" [ h; first_noise ] found;
    let* questionnaires = Handlers.questionnaires (ctx ()) h in
    Alcotest.(check int) "no questionnaires" 0 (List.length questionnaires);
    check_noise "empty handler" noise
  ;;

  let test_find_or_create () =
    let* noise = noise () in
    let* t1 = template () in
    let* t2 = template () in
    let* t3 = template () in
    let templates = [ "personal_details", t1; "sample", t2; "general", t3 ] in
    let owner = Member.create () in
    let* h, added = rows_added (fun () -> find_or_create owner templates) in
    check_rows_added
      "created"
      [ links_table, 3; handlers_table, 1; "ask_questionnaires", 3 ]
      added;
    check_labels "created" [ "general"; "personal_details"; "sample" ] h;
    List.iter
      (fun (label, template) ->
         Alcotest.check template_id label template (link_of "created" label h).template)
      templates;
    let* again, added = rows_added (fun () -> find_or_create owner templates) in
    check_rows_added "found" [] added;
    Alcotest.check handler "the same handler" h again;
    (* Labels missing on an existing handler are added; the others keep
       their questionnaires. *)
    let partial = Member.create () in
    let* first = find_or_create partial [ "personal_details", t1 ] in
    let* () = pause () in
    let* completed, added = rows_added (fun () -> find_or_create partial templates) in
    check_rows_added "completed" [ links_table, 2; "ask_questionnaires", 2 ] added;
    check_labels "completed" [ "general"; "personal_details"; "sample" ] completed;
    Alcotest.check
      questionnaire_id
      "kept"
      (linked "first" "personal_details" first)
      (linked "completed" "personal_details" completed);
    Alcotest.check ptime "created kept" first.created completed.created;
    Alcotest.(check bool)
      "updated bumped"
      true
      (Ptime.is_later completed.updated ~than:first.updated);
    (* It composes with a host's transaction. *)
    let in_host = Member.create () in
    let* created =
      Db.transaction_ctx ~role:Setup.writer Setup.label (fun tx ->
        Handlers.find_or_create tx ~member:in_host ~member_label ~templates)
    in
    let created = get "in a host transaction" created in
    let* found = Handlers.find_by_member (ctx ()) in_host ~member_label in
    Alcotest.(check (option handler)) "committed" (Some created) found;
    check_noise "find_or_create" noise
  ;;

  (* Concurrent calls for one member serialise on the handler's row: one
     handler, one questionnaire per label, nothing orphaned. *)
  let test_find_or_create_concurrent () =
    let* noise = noise () in
    let* t1 = template () in
    let* t2 = template () in
    let* t3 = template () in
    let templates = [ "personal_details", t1; "sample", t2; "general", t3 ] in
    let owner = Member.create () in
    let* results, added =
      rows_added (fun () ->
        Lwt_list.map_p
          (fun () ->
             Handlers.find_or_create (ctx ()) ~member:owner ~member_label ~templates)
          (List.init 4 (fun _ -> ())))
    in
    let handlers = List.map (get "a concurrent call") results in
    check_rows_added
      "one handler, three links, no extra questionnaire"
      [ links_table, 3; handlers_table, 1; "ask_questionnaires", 3 ]
      added;
    let* found = Handlers.find_by_member (ctx ()) owner ~member_label in
    List.iter
      (fun h -> Alcotest.(check (option handler)) "every call returns it" found (Some h))
      handlers;
    check_noise "concurrent find_or_create" noise
  ;;

  let test_template_mismatch () =
    let* noise = noise () in
    let* t1 = template () in
    let* t2 = template () in
    let owner = Member.create () in
    let* h = find_or_create owner [ "personal_details", t1 ] in
    let expected : Ask_integrator.Error.t =
      Template_mismatch { label = "personal_details"; expected = t2 }
    in
    let* (), added =
      rows_added (fun () ->
        let* found =
          Handlers.find_or_create
            (ctx ())
            ~member:owner
            ~member_label
            ~templates:[ "personal_details", t2 ]
        in
        check_error "all labels there" expected found;
        let* found =
          Handlers.find_or_create
            (ctx ())
            ~member:owner
            ~member_label
            ~templates:[ "personal_details", t2; "sample", t1 ]
        in
        check_error "a label missing" expected found;
        let+ found =
          Db.transaction_ctx ~role:Setup.writer Setup.label (fun tx ->
            Handlers.find_or_create
              tx
              ~member:owner
              ~member_label
              ~templates:[ "personal_details", t2 ])
        in
        check_error "in a host transaction" expected found)
    in
    check_rows_added "nothing written" [] added;
    let* found = find h.id in
    Alcotest.check handler "unchanged" h found;
    check_noise "template mismatch" noise
  ;;

  let test_link () =
    let* noise = noise () in
    let* template = template () in
    let* questionnaires = instantiate_n template 3 in
    let q1, q2, q3 = three "questionnaires" questionnaires in
    let* h = create [ "personal_details", q1 ] in
    let* linked_h = Handlers.link (ctx ()) h.id ~label:" sample " q2 in
    let linked_h = get "link" linked_h in
    check_labels "linked" [ "personal_details"; "sample" ] linked_h;
    Alcotest.check questionnaire_id "sample" q2 (linked "link" "sample" linked_h);
    let* found = find h.id in
    Alcotest.check handler "the handler as stored" found linked_h;
    let* result = Handlers.link (ctx ()) h.id ~label:"sample" q3 in
    check_error "the label is taken" (Label_taken "sample") result;
    let foreign = linked "noise" "a" (List.hd noise) in
    let* result = Handlers.link (ctx ()) h.id ~label:"general" foreign in
    check_error "a foreign questionnaire" (Questionnaire_linked foreign) result;
    let* result = Handlers.link (ctx ()) h.id ~label:"general" q1 in
    check_error "its own questionnaire" (Questionnaire_linked q1) result;
    let unknown = Ask.Id.Questionnaire.create () in
    let* result = Handlers.link (ctx ()) h.id ~label:"general" unknown in
    check_error "an unknown questionnaire" (Questionnaire_not_found unknown) result;
    let missing = Handler_id.create () in
    let* result = Handlers.link (ctx ()) missing ~label:"general" q3 in
    check_error "an unknown handler" (Handler_not_found missing) result;
    let* result = Handlers.link (ctx ()) h.id ~label:"  " q3 in
    check_error "a blank label" (Invalid_label "") result;
    let* found = find h.id in
    Alcotest.check handler "unchanged by the errors" linked_h found;
    check_noise "link" noise
  ;;

  (* QLU updated links by the wrong column; with the noise handlers first,
     no handler's id equals one of its links' ids, so that would show. *)
  let test_relabel_with_offset_ids () =
    let* noise = noise () in
    let* first, second = two_handlers () in
    let a = linked "second" "a" second in
    let* relabelled = Handlers.relabel (ctx ()) second.id ~from:"a" ~to_:" c " in
    let relabelled = get "relabel" relabelled in
    check_labels "relabelled" [ "b"; "c" ] relabelled;
    Alcotest.check questionnaire_id "the same questionnaire" a (linked "c" "c" relabelled);
    Alcotest.check
      ptime
      "linked when it was"
      (link_of "a" "a" second).linked
      (link_of "c" "c" relabelled).linked;
    let* found = find first.id in
    Alcotest.check handler "the other handler" first found;
    let* result = Handlers.relabel (ctx ()) second.id ~from:"a" ~to_:"d" in
    check_error "from a missing label" (Label_not_found "a") result;
    let* result = Handlers.relabel (ctx ()) second.id ~from:"b" ~to_:"c" in
    check_error "to a taken label" (Label_taken "c") result;
    let* result = Handlers.relabel (ctx ()) second.id ~from:"b" ~to_:"" in
    check_error "to a blank label" (Invalid_label "") result;
    let missing = Handler_id.create () in
    let* result = Handlers.relabel (ctx ()) missing ~from:"b" ~to_:"d" in
    check_error "an unknown handler" (Handler_not_found missing) result;
    let* same = Handlers.relabel (ctx ()) second.id ~from:"c" ~to_:"c" in
    Alcotest.check handler "to its own label" relabelled (get "to its own label" same);
    (* Swapping two labels goes through a free one. *)
    let a = linked "first" "a" first in
    let b = linked "first" "b" first in
    let relabel ~from ~to_ =
      let+ relabelled = Handlers.relabel (ctx ()) first.id ~from ~to_ in
      get (Format.asprintf "%s to %s" from to_) relabelled
    in
    let* (_ : Handler.t) = relabel ~from:"a" ~to_:"swap" in
    let* (_ : Handler.t) = relabel ~from:"b" ~to_:"a" in
    let* swapped = relabel ~from:"swap" ~to_:"b" in
    check_labels "swapped" [ "a"; "b" ] swapped;
    Alcotest.check questionnaire_id "a" b (linked "swapped" "a" swapped);
    Alcotest.check questionnaire_id "b" a (linked "swapped" "b" swapped);
    let* found = find second.id in
    Alcotest.check handler "the other handler" relabelled found;
    check_noise "relabel" noise
  ;;

  let test_unlink_one_of_two () =
    let* noise = noise () in
    let* first, second = two_handlers () in
    let a = linked "second" "a" second in
    let* unlinked, added =
      rows_added (fun () -> Handlers.unlink (ctx ()) second.id ~label:" a")
    in
    let unlinked = get "unlink" unlinked in
    check_rows_added "the link" [ links_table, -1 ] added;
    check_labels "unlinked" [ "b" ] unlinked;
    let* found = find first.id in
    Alcotest.check handler "the other handler" first found;
    let* found = Ask_service.Questionnaires.find (ctx ()) a in
    Alcotest.(check bool) "the questionnaire is kept" true (Option.is_some found);
    let* owner = Handlers.find_by_questionnaire (ctx ()) a in
    Alcotest.(check (option handler)) "and has no owner" None owner;
    let* result = Handlers.unlink (ctx ()) second.id ~label:"a" in
    check_error "unlinked already" (Label_not_found "a") result;
    let missing = Handler_id.create () in
    let* result = Handlers.unlink (ctx ()) missing ~label:"b" in
    check_error "an unknown handler" (Handler_not_found missing) result;
    let* relinked = Handlers.link (ctx ()) first.id ~label:"c" a in
    check_labels "free to link again" [ "a"; "b"; "c" ] (get "link again" relinked);
    (* With [delete_questionnaire], the answers and the file go too. *)
    let text = text_question () in
    let file = file_question () in
    let* template = template ~questions:[ text; file ] () in
    let* cv, (_ : Ask.Id.Storage.t) = answered_questionnaire template ~text ~file in
    let* with_cv = Handlers.link (ctx ()) second.id ~label:"cv" cv in
    check_labels "linked" [ "b"; "cv" ] (get "link the cv" with_cv);
    let* deleted, added =
      rows_added (fun () ->
        let* deleted =
          Handlers.unlink (ctx ()) ~delete_questionnaire:true second.id ~label:"cv"
        in
        let+ () = flush () in
        deleted)
    in
    check_labels "deleted" [ "b" ] (get "unlink and delete" deleted);
    check_rows_added
      "the link, the questionnaire and its answers"
      [ links_table, -1; "ask_answers", -2; "ask_questionnaires", -1 ]
      added;
    check_objects "the file is deleted after the commit" [];
    check_noise "unlink" noise
  ;;

  (* [updated] moves with every change of the links, and only then; [created]
     and each link's time stay. *)
  let test_handler_updated_bumps () =
    let* noise = noise () in
    let* template = template () in
    let* questionnaires = instantiate_n template 3 in
    let q1, q2, q3 = three "questionnaires" questionnaires in
    let* h = create [ "a", q1 ] in
    let check_bumped name ~(before : Handler.t) (after : Handler.t) =
      Alcotest.check ptime (name ^ ": created") before.created after.created;
      Alcotest.(check bool)
        (name ^ ": updated")
        true
        (Ptime.is_later after.updated ~than:before.updated)
    in
    let* () = pause () in
    let* linked = Handlers.link (ctx ()) h.id ~label:"b" q2 in
    let linked = get "link" linked in
    check_bumped "link" ~before:h linked;
    Alcotest.check
      ptime
      "the other link's time"
      (link_of "h" "a" h).linked
      (link_of "linked" "a" linked).linked;
    let* () = pause () in
    let* relabelled = Handlers.relabel (ctx ()) h.id ~from:"b" ~to_:"c" in
    let relabelled = get "relabel" relabelled in
    check_bumped "relabel" ~before:linked relabelled;
    let* () = pause () in
    let* same = Handlers.relabel (ctx ()) h.id ~from:"c" ~to_:"c" in
    Alcotest.check handler "no change, no bump" relabelled (get "no change" same);
    let* failed = Handlers.link (ctx ()) h.id ~label:"c" q3 in
    check_error "a failed link" (Label_taken "c") failed;
    let* found = find h.id in
    Alcotest.check handler "a failure bumps nothing" relabelled found;
    let* unlinked = Handlers.unlink (ctx ()) h.id ~label:"c" in
    let unlinked = get "unlink" unlinked in
    check_bumped "unlink" ~before:relabelled unlinked;
    let* found = find h.id in
    Alcotest.check handler "as returned" unlinked found;
    check_noise "updated bumps" noise
  ;;

  let test_delete () =
    let* noise = noise () in
    let text = text_question () in
    let file = file_question () in
    let* template = template ~questions:[ text; file ] () in
    let* q1, f1 = answered_questionnaire template ~text ~file in
    let* q2, f2 = answered_questionnaire template ~text ~file in
    let* h = create [ "a", q1; "b", q2 ] in
    let* (), added =
      rows_added (fun () ->
        let* () =
          rolled_back (fun tx ->
            let+ deleted = Handlers.delete tx h.id in
            get "delete, then roll back" deleted)
        in
        flush ())
    in
    check_rows_added "rolled back" [] added;
    check_objects "rolled back" [ f1; f2 ];
    let* deleted, added =
      rows_added (fun () ->
        let* deleted = Handlers.delete (ctx ()) h.id in
        let+ () = flush () in
        deleted)
    in
    get "delete" deleted;
    check_rows_added
      "the handler, its links, questionnaires and answers"
      [ links_table, -2; handlers_table, -1; "ask_answers", -4; "ask_questionnaires", -2 ]
      added;
    check_objects "the files are deleted after the commit" [];
    let* found = Handlers.find (ctx ()) h.id in
    Alcotest.(check (option handler)) "deleted" None found;
    let* result = Handlers.delete (ctx ()) h.id in
    check_error "deleted already" (Handler_not_found h.id) result;
    (* [keep_questionnaires] keeps them, with their answers and files. *)
    let* q3, f3 = answered_questionnaire template ~text ~file in
    let* kept = create [ "a", q3 ] in
    let* deleted, added =
      rows_added (fun () ->
        let* deleted = Handlers.delete (ctx ()) ~keep_questionnaires:true kept.id in
        let+ () = flush () in
        deleted)
    in
    get "delete, keeping the questionnaires" deleted;
    check_rows_added
      "the handler and its link"
      [ links_table, -1; handlers_table, -1 ]
      added;
    check_objects "the file is kept" [ f3 ];
    let* found = Ask_service.Questionnaires.find (ctx ()) q3 in
    Alcotest.(check bool) "the questionnaire is kept" true (Option.is_some found);
    let* owner = Handlers.find_by_questionnaire (ctx ()) q3 in
    Alcotest.(check (option handler)) "without an owner" None owner;
    check_noise "delete" noise
  ;;

  (* A download route's authorisation: the file's questionnaire, then that
     questionnaire's handler. *)
  let test_find_file_owner () =
    let* noise = noise () in
    let text = text_question () in
    let file = file_question () in
    let* template = template ~questions:[ text; file ] () in
    let* q, f = answered_questionnaire template ~text ~file in
    let* h = create [ "cv", q ] in
    let* owner = Ask_service.Questionnaires.find_file (ctx ()) f in
    let owner =
      match owner with
      | Some owner -> owner
      | None -> Alcotest.fail "find_file: no owner"
    in
    Alcotest.check questionnaire_id "the file's questionnaire" q owner.questionnaire;
    let* found = Handlers.find_by_questionnaire (ctx ()) owner.questionnaire in
    Alcotest.(check (option handler)) "its handler" (Some h) found;
    Alcotest.(check bool) "has it" true (Handler.has_questionnaire q h);
    Alcotest.(check bool)
      "another handler hasn't"
      false
      (Handler.has_questionnaire q (List.hd noise));
    let* found =
      Handlers.find_by_questionnaire (ctx ()) (Ask.Id.Questionnaire.create ())
    in
    Alcotest.(check (option handler)) "an unknown questionnaire" None found;
    let* unlinked = instantiate template in
    let* found = Handlers.find_by_questionnaire (ctx ()) unlinked in
    Alcotest.(check (option handler)) "an unlinked questionnaire" None found;
    check_noise "find_file owner" noise
  ;;

  let test_questionnaires_of_members () =
    let* noise = noise () in
    let* t1 = template () in
    let* t2 = template () in
    let templates = [ "personal_details", t1; "sample", t2 ] in
    let m1 = Member.create () in
    let m2 = Member.create () in
    let without = Member.create () in
    let* h1 = find_or_create m1 templates in
    let* h2 = find_or_create m2 templates in
    let* questionnaires = Handlers.questionnaires (ctx ()) h1 in
    Alcotest.(check (list (pair string questionnaire_id)))
      "a handler's questionnaires"
      (List.map (fun (link : Handler.link) -> link.label, link.questionnaire) h1.links)
      (List.map (fun (label, (q : Ask.Questionnaire.t)) -> label, q.id) questionnaires);
    let find_one member questionnaire_label =
      let+ found =
        Handlers.find_questionnaire (ctx ()) member ~member_label ~questionnaire_label
      in
      Option.map (fun (q : Ask.Questionnaire.t) -> q.id) found
    in
    let* found = find_one m1 "sample" in
    Alcotest.(check (option questionnaire_id))
      "find_questionnaire"
      (Some (linked "h1" "sample" h1))
      found;
    let* found = find_one m1 "general" in
    Alcotest.(check (option questionnaire_id)) "an unknown label" None found;
    let* found = find_one without "sample" in
    Alcotest.(check (option questionnaire_id)) "a member without a handler" None found;
    let* found =
      Handlers.find_questionnaires
        (ctx ())
        [ m2; without; m1; m2 ]
        ~member_label
        ~questionnaire_label:"personal_details"
    in
    Alcotest.(check (list (pair member questionnaire_id)))
      "find_questionnaires: in order, each once"
      [ m2, linked "h2" "personal_details" h2; m1, linked "h1" "personal_details" h1 ]
      (List.map (fun (member, (q : Ask.Questionnaire.t)) -> member, q.id) found);
    let* found = Handlers.find_by_members (ctx ()) [ m2; without; m1 ] ~member_label in
    Alcotest.(check (list handler)) "find_by_members" [ h2; h1 ] found;
    check_noise "questionnaires of members" noise
  ;;

  (* QLU's participation list: first and last names of many members in one
     statement. *)
  let test_text_answers () =
    let* noise = noise () in
    let firstname = text_question ~text:"First name" () in
    let lastname = text_question ~text:"Last name" () in
    let cv = file_question () in
    let other = text_question ~text:"Other" () in
    let* details = template ~questions:[ firstname; lastname; cv ] () in
    let* sample = template ~questions:[ other ] () in
    let templates = [ "personal_details", details; "sample", sample ] in
    let m1 = Member.create () in
    let m2 = Member.create () in
    let m3 = Member.create () in
    let without = Member.create () in
    let* h1 = find_or_create m1 templates in
    let* h2 = find_or_create m2 templates in
    let* (_ : Handler.t) = find_or_create m3 templates in
    let* () =
      answer
        (linked "h1" "personal_details" h1)
        [ firstname.id, Text "Ada"; lastname.id, Text "Lovelace"; cv.id, pdf "cv" ]
    in
    let* () = answer (linked "h1" "sample" h1) [ other.id, Text "Not a name" ] in
    let* () = answer (linked "h2" "personal_details" h2) [ lastname.id, Text "Hopper" ] in
    let text_answers ?(member_label = member_label) members questions =
      Handlers.text_answers
        (ctx ())
        members
        ~member_label
        ~questionnaire_label:"personal_details"
        ~questions
    in
    let answers = Alcotest.(list (triple member question_id string)) in
    let* found =
      text_answers
        [ m2; without; m1; m3; m1 ]
        [ lastname.id; firstname.id; cv.id; other.id ]
    in
    Alcotest.check
      answers
      "by member, then by question, as listed"
      [ m2, lastname.id, "Hopper"; m1, lastname.id, "Lovelace"; m1, firstname.id, "Ada" ]
      found;
    let* found = text_answers [ m1 ] [ firstname.id ] in
    Alcotest.check answers "one question" [ m1, firstname.id, "Ada" ] found;
    let* found = text_answers ~member_label:"other" [ m1; m2 ] [ firstname.id ] in
    Alcotest.check answers "another member label" [] found;
    let* found = text_answers [] [ firstname.id ] in
    Alcotest.check answers "no members" [] found;
    let* found = text_answers [ m1 ] [] in
    Alcotest.check answers "no questions" [] found;
    check_noise "text answers" noise
  ;;

  (* {2 Statements and atomicity} *)

  let test_statement_counts () =
    let* (_ : Handler.t list) = noise () in
    let* t1 = template () in
    let* t2 = template () in
    let* t3 = template () in
    let templates = [ "personal_details", t1; "sample", t2; "general", t3 ] in
    let owner = Member.create () in
    let count name expected f =
      let+ value, n = Counted.count f in
      Alcotest.(check int) name expected n;
      value
    in
    (* The fast path's read; then, in the transaction: the templates' lock,
       the handler's upsert, its lock, its read, one insert per
       questionnaire, the questionnaires' lock, one insert of every link,
       the bump and the final read. *)
    let* created =
      count "find_or_create: three new links" 12 (fun () ->
        Counted_handlers.find_or_create (ctx ()) ~member:owner ~member_label ~templates)
    in
    let h = get "find_or_create" created in
    let* (_ : (Handler.t, Ask_integrator.Error.t) result) =
      count "find_or_create: all there" 1 (fun () ->
        Counted_handlers.find_or_create (ctx ()) ~member:owner ~member_label ~templates)
    in
    let* (_ : Handler.t option) =
      count "find" 1 (fun () -> Counted_handlers.find (ctx ()) h.id)
    in
    let* (_ : Handler.t option) =
      count "find_by_member" 1 (fun () ->
        Counted_handlers.find_by_member (ctx ()) owner ~member_label)
    in
    let* (_ : Handler.t option) =
      count "find_by_questionnaire" 1 (fun () ->
        Counted_handlers.find_by_questionnaire (ctx ()) (linked "h" "sample" h))
    in
    let* (_ : (string * Ask.Questionnaire.t) list) =
      count "questionnaires of a handler" 1 (fun () ->
        Counted_handlers.questionnaires (ctx ()) h)
    in
    (* [create] inserts every link with one statement: the count doesn't
       grow with them. The questionnaires' lock, the probe for linked ones,
       the probe of the member, the handler's insert, the links' insert and
       the read. *)
    let* questionnaires = instantiate_n t1 4 in
    let* (_ : (Handler.t, Ask_integrator.Error.t) result) =
      count "create with one link" 6 (fun () ->
        Counted_handlers.create
          (ctx ())
          ~member:(Member.create ())
          ~member_label
          [ "a", List.hd questionnaires ])
    in
    let* (_ : (Handler.t, Ask_integrator.Error.t) result) =
      count "create with three links" 6 (fun () ->
        Counted_handlers.create
          (ctx ())
          ~member:(Member.create ())
          ~member_label
          (List.combine [ "a"; "b"; "c" ] (List.tl questionnaires)))
    in
    (* In a transaction the fast path's read is skipped: it would be the
       transaction's first plain read, before the handler's lock. *)
    let* (_ : (Handler.t, Ask_integrator.Error.t) result) =
      count "find_or_create in a transaction: no fast path" 11 (fun () ->
        Counted.transaction_ctx ~role:Setup.writer Setup.label (fun tx ->
          Counted_handlers.find_or_create
            tx
            ~member:(Member.create ())
            ~member_label
            ~templates))
    in
    (* The handler's lock, the questionnaire's lock, the handler's read, the
       probe for the questionnaire's links, the link's insert, the bump and
       the final read. The atomicity test of [link] injects its failure by
       this order. *)
    let* extra = instantiate_n t2 1 in
    let* (_ : (Handler.t, Ask_integrator.Error.t) result) =
      count "link" 7 (fun () ->
        Counted_handlers.link (ctx ()) h.id ~label:"extra" (List.hd extra))
    in
    (* 100 members are two chunks of at most 64. *)
    let members = List.init 100 (fun _ -> Member.create ()) in
    let* linked = instantiate_n t1 100 in
    let* () =
      Lwt_list.iter_s
        (fun (member, questionnaire) ->
           let+ (_ : Handler.t) = create ~member [ "personal_details", questionnaire ] in
           ())
        (List.combine members linked)
    in
    let* found =
      count "find_by_members of 100" 2 (fun () ->
        Counted_handlers.find_by_members (ctx ()) members ~member_label)
    in
    Alcotest.(check int) "100 handlers" 100 (List.length found);
    let* found =
      count "find_questionnaires of 100" 4 (fun () ->
        Counted_handlers.find_questionnaires
          (ctx ())
          members
          ~member_label
          ~questionnaire_label:"personal_details")
    in
    Alcotest.(check int) "100 questionnaires" 100 (List.length found);
    let* (_ : (Member.t * Ask.Id.Question.t * string) list) =
      count "text_answers of 100" 2 (fun () ->
        Counted_handlers.text_answers
          (ctx ())
          members
          ~member_label
          ~questionnaire_label:"personal_details"
          ~questions:[ Ask.Id.Question.create () ])
    in
    Lwt.return_unit
  ;;

  (* A link whose transaction fails after its insert leaves nothing; nor does
     a [find_or_create] that fails after it instantiated questionnaires. *)
  let test_link_failure_rolls_back () =
    let* noise = noise () in
    let* t1 = template () in
    let* t2 = template () in
    let* questionnaires = instantiate_n t1 2 in
    let q1, q2 = pair "questionnaires" questionnaires in
    let* h = create [ "a", q1 ] in
    (* The handler's lock, the questionnaire's lock, the read, the probe for
       a link, the insert; then the bump fails. *)
    Faulty_db.fail_at 6;
    let* (), added =
      rows_added (fun () ->
        expect_exn
          "link"
          (fun () -> Faulty_handlers.link (ctx ()) h.id ~label:"b" q2)
          (injected "link"))
    in
    check_rows_added "link" [] added;
    let* found = find h.id in
    Alcotest.check handler "unchanged" h found;
    let* owner = Handlers.find_by_questionnaire (ctx ()) q2 in
    Alcotest.(check (option handler)) "not linked" None owner;
    (* As counted in [test_statement_counts]: the fast path's read, the
       templates' lock, the upsert, the lock, the read, two instantiations,
       the questionnaires' lock; then the links' insert fails. *)
    Faulty_db.fail_at 9;
    let owner = Member.create () in
    let* (), added =
      rows_added (fun () ->
        expect_exn
          "find_or_create"
          (fun () ->
             Faulty_handlers.find_or_create
               (ctx ())
               ~member:owner
               ~member_label
               ~templates:[ "a", t1; "b", t2 ])
          (injected "find_or_create"))
    in
    check_rows_added "find_or_create: no handler, no orphan questionnaire" [] added;
    check_noise "failures" noise
  ;;

  (* Every [Error] is decided before the first write: on a label context and
     inside a host's transaction that commits, it leaves every table, ask's
     and the integrator's, as it was. *)
  let test_error_paths_leave_no_rows () =
    let* noise = noise () in
    let* other_template = template () in
    let* template = template () in
    let* questionnaires = instantiate_n template 3 in
    let mine, also_mine, free = three "questionnaires" questionnaires in
    let owner = Member.create () in
    let* h = create ~member:owner [ "a", mine; "b", also_mine ] in
    let foreign = linked "noise" "a" (List.hd noise) in
    let missing_handler = Handler_id.create () in
    let missing_questionnaire = Ask.Id.Questionnaire.create () in
    let missing_template = Ask.Id.Template.create () in
    let too_long = String.make 256 'x' in
    let create ?id ?(member = Member.create ()) ?(member_label = member_label) links ctx =
      let+ r = Handlers.create ctx ?id ~member ~member_label links in
      unit r
    in
    let find_or_create ?(member = owner) templates ctx =
      let+ r = Handlers.find_or_create ctx ~member ~member_label ~templates in
      unit r
    in
    let link handler ~label questionnaire ctx =
      let+ r = Handlers.link ctx handler ~label questionnaire in
      unit r
    in
    let relabel handler ~from ~to_ ctx =
      let+ r = Handlers.relabel ctx handler ~from ~to_ in
      unit r
    in
    let unlink ?delete_questionnaire handler ~label ctx =
      let+ r = Handlers.unlink ctx ?delete_questionnaire handler ~label in
      unit r
    in
    let mismatch : Ask_integrator.Error.t =
      Template_mismatch { label = "a"; expected = other_template }
    in
    let calls =
      [ { name = "create: blank label"
        ; expected = Invalid_label ""
        ; call = (fun ctx -> create [ " ", free ] ctx)
        }
      ; { name = "create: NUL in a label"
        ; expected = Invalid_label "a\000"
        ; call = (fun ctx -> create [ "a\000", free ] ctx)
        }
      ; { name = "create: NUL in the member label"
        ; expected = Invalid_label "m\000"
        ; call = (fun ctx -> create ~member_label:"m\000" [] ctx)
        }
      ; { name = "create: long member label"
        ; expected = Invalid_label too_long
        ; call = (fun ctx -> create ~member_label:too_long [] ctx)
        }
      ; { name = "create: label twice"
        ; expected = Label_taken "x"
        ; call = (fun ctx -> create [ "x", free; " x", missing_questionnaire ] ctx)
        }
      ; { name = "create: questionnaire twice"
        ; expected = Questionnaire_linked free
        ; call = (fun ctx -> create [ "x", free; "y", free ] ctx)
        }
      ; { name = "create: unknown questionnaire"
        ; expected = Questionnaire_not_found missing_questionnaire
        ; call = (fun ctx -> create [ "x", free; "y", missing_questionnaire ] ctx)
        }
      ; { name = "create: linked questionnaire"
        ; expected = Questionnaire_linked foreign
        ; call = (fun ctx -> create [ "x", free; "y", foreign ] ctx)
        }
      ; { name = "create: member"
        ; expected = Handler_exists { member = owner; member_label }
        ; call = (fun ctx -> create ~member:owner [ "x", free ] ctx)
        }
      ; { name = "create: id"
        ; expected = Handler_exists { member = owner; member_label }
        ; call = (fun ctx -> create ~id:h.id [ "x", free ] ctx)
        }
      ; { name = "find_or_create: blank label"
        ; expected = Invalid_label ""
        ; call = (fun ctx -> find_or_create [ "", template ] ctx)
        }
      ; { name = "find_or_create: label twice"
        ; expected = Label_taken "x"
        ; call = (fun ctx -> find_or_create [ "x", template; "x", other_template ] ctx)
        }
      ; { name = "find_or_create: unknown template, new member"
        ; expected = Ask (Template_not_found missing_template)
        ; call =
            (fun ctx ->
              find_or_create
                ~member:(Member.create ())
                [ "x", template; "y", missing_template ]
                ctx)
        }
      ; { name = "find_or_create: unknown template"
        ; expected = Ask (Template_not_found missing_template)
        ; call = (fun ctx -> find_or_create [ "a", template; "x", missing_template ] ctx)
        }
      ; { name = "find_or_create: mismatch"
        ; expected = mismatch
        ; call = (fun ctx -> find_or_create [ "a", other_template ] ctx)
        }
      ; { name = "find_or_create: mismatch, a label missing"
        ; expected = mismatch
        ; call = (fun ctx -> find_or_create [ "x", template; "a", other_template ] ctx)
        }
      ; { name = "link: blank label"
        ; expected = Invalid_label ""
        ; call = (fun ctx -> link h.id ~label:"" free ctx)
        }
      ; { name = "link: handler"
        ; expected = Handler_not_found missing_handler
        ; call = (fun ctx -> link missing_handler ~label:"x" free ctx)
        }
      ; { name = "link: label"
        ; expected = Label_taken "a"
        ; call = (fun ctx -> link h.id ~label:"a" free ctx)
        }
      ; { name = "link: unknown questionnaire"
        ; expected = Questionnaire_not_found missing_questionnaire
        ; call = (fun ctx -> link h.id ~label:"x" missing_questionnaire ctx)
        }
      ; { name = "link: linked questionnaire"
        ; expected = Questionnaire_linked foreign
        ; call = (fun ctx -> link h.id ~label:"x" foreign ctx)
        }
      ; { name = "relabel: blank label"
        ; expected = Invalid_label ""
        ; call = (fun ctx -> relabel h.id ~from:"a" ~to_:" " ctx)
        }
      ; { name = "relabel: handler"
        ; expected = Handler_not_found missing_handler
        ; call = (fun ctx -> relabel missing_handler ~from:"a" ~to_:"x" ctx)
        }
      ; { name = "relabel: from"
        ; expected = Label_not_found "x"
        ; call = (fun ctx -> relabel h.id ~from:"x" ~to_:"y" ctx)
        }
      ; { name = "relabel: to"
        ; expected = Label_taken "b"
        ; call = (fun ctx -> relabel h.id ~from:"a" ~to_:"b" ctx)
        }
      ; { name = "unlink: handler"
        ; expected = Handler_not_found missing_handler
        ; call = (fun ctx -> unlink missing_handler ~label:"a" ctx)
        }
      ; { name = "unlink: label"
        ; expected = Label_not_found "x"
        ; call = (fun ctx -> unlink h.id ~label:"x" ctx)
        }
      ; { name = "unlink and delete: label"
        ; expected = Label_not_found "x"
        ; call = (fun ctx -> unlink ~delete_questionnaire:true h.id ~label:"x" ctx)
        }
      ; { name = "delete: handler"
        ; expected = Handler_not_found missing_handler
        ; call = (fun ctx -> Handlers.delete ctx missing_handler)
        }
      ; { name = "delete, keeping the questionnaires: handler"
        ; expected = Handler_not_found missing_handler
        ; call =
            (fun ctx -> Handlers.delete ctx ~keep_questionnaires:true missing_handler)
        }
      ]
    in
    let* before = row_counts () in
    let check_call how call result =
      let name = Format.asprintf "%s (%s)" call.name how in
      check_error name call.expected result;
      let+ after = row_counts () in
      Alcotest.(check (list (pair string int))) (name ^ ": rows") before after
    in
    let* () =
      Lwt_list.iter_s
        (fun call ->
           let* result = call.call (ctx ()) in
           check_call "label context" call result)
        calls
    in
    let* () =
      Lwt_list.iter_s
        (fun call ->
           let* result =
             Db.transaction_ctx ~role:Setup.writer Setup.label (fun tx -> call.call tx)
           in
           check_call "host transaction" call result)
        calls
    in
    let* found = find h.id in
    Alcotest.check handler "the handler unchanged" h found;
    check_noise "error paths" noise
  ;;

  (* {2 Running} *)

  let reset () =
    Storage.reset ();
    Faulty_db.disarm ();
    Setup.clear_failures ();
    Cleanup_db.run ()
  ;;

  let case name f =
    Alcotest_lwt.test_case name `Quick (fun (_ : Lwt_switch.t) () ->
      let* () = reset () in
      f ())
  ;;

  let tests =
    [ ( "integrator"
      , [ case "create" test_create
        ; case "empty handler found" test_empty_handler_found
        ; case "find_or_create" test_find_or_create
        ; case "concurrent find_or_create" test_find_or_create_concurrent
        ; case "template mismatch" test_template_mismatch
        ; case "link" test_link
        ; case "relabel with offset ids" test_relabel_with_offset_ids
        ; case "unlink one of two" test_unlink_one_of_two
        ; case "updated bumps" test_handler_updated_bumps
        ; case "delete" test_delete
        ; case "find_file owner" test_find_file_owner
        ; case "questionnaires of members" test_questionnaires_of_members
        ; case "text answers" test_text_answers
        ] )
    ; ( "integrator atomicity"
      , [ case "statement counts" test_statement_counts
        ; case "failure rolls back" test_link_failure_rolls_back
        ; case "error paths leave no rows" test_error_paths_leave_no_rows
        ] )
    ]
  ;;
end
