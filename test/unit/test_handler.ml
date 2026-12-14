(* The integrator's model and migration values, without a database. *)

let ptime = Alcotest.testable Ptime.pp Ptime.equal
let at s = Veins.Migration.ptime_of_string s
let questionnaire = Ask.Id.Questionnaire.create ()
let template = Ask.Id.Template.create ()

let link ?(questionnaire = Ask.Id.Questionnaire.create ()) label
  : Ask_integrator.Handler.link
  =
  { label; questionnaire; template; linked = at "2026-12-11T12:00:00Z" }
;;

let handler
      ?(id =
        Ask_integrator.Id.Handler.of_string_exn "8c2b37a5-5a1f-4b4e-9d1e-0c6f2f0a4d11")
      links
  =
  (* The tests build handlers without a database, as only the integrator
     itself may. *)
  (Ask_integrator.Handler.create [@alert "-integrator_internal"])
    ~id
    ~member:
      (Ask_integrator.Id.Member.of_string_exn "5d2a0e43-3c6e-4f0b-a51a-6f1f8e8b9c22")
    ~member_label:"qlu_attribute"
    ~created:(at "2026-12-11T12:00:00Z")
    ~updated:(at "2026-12-11T12:00:00Z")
    links
;;

(* QLU's Handler.equal used List.for_all2, which raises on lists of different
   lengths (#66). The derived equality is total. *)
let handler_equal_lengths () =
  let shared = link ~questionnaire "personal_details" in
  let one = handler [ shared ] in
  let two = handler [ shared; link "sample" ] in
  Alcotest.(check bool) "1 vs 2 links" false (Ask_integrator.Handler.equal one two);
  Alcotest.(check bool) "2 vs 1 links" false (Ask_integrator.Handler.equal two one);
  Alcotest.(check bool)
    "0 vs 1 links"
    false
    (Ask_integrator.Handler.equal (handler []) one);
  Alcotest.(check bool)
    "same links"
    true
    (Ask_integrator.Handler.equal one (handler [ shared ]))
;;

let links_sorted_by_label () =
  let labels (h : Ask_integrator.Handler.t) =
    List.map (fun (link : Ask_integrator.Handler.link) -> link.label) h.links
  in
  Alcotest.(check (list string))
    "bytewise"
    [ "B"; "a"; "general"; "personal_details" ]
    (labels (handler [ link "personal_details"; link "a"; link "general"; link "B" ]))
;;

let lookups () =
  let h = handler [ link ~questionnaire "personal_details"; link "sample" ] in
  let questionnaire_id =
    Alcotest.testable Ask.Id.Questionnaire.pp Ask.Id.Questionnaire.equal
  in
  Alcotest.(check (option questionnaire_id))
    "by label"
    (Some questionnaire)
    (Ask_integrator.Handler.questionnaire "personal_details" h);
  Alcotest.(check (option questionnaire_id))
    "by label, trimmed"
    (Some questionnaire)
    (Ask_integrator.Handler.questionnaire " personal_details " h);
  Alcotest.(check (option questionnaire_id))
    "unknown label"
    None
    (Ask_integrator.Handler.questionnaire "general" h);
  Alcotest.(check bool)
    "has_questionnaire"
    true
    (Ask_integrator.Handler.has_questionnaire questionnaire h);
  Alcotest.(check bool)
    "has no other"
    false
    (Ask_integrator.Handler.has_questionnaire (Ask.Id.Questionnaire.create ()) h)
;;

(* Ids of the integrator are their own types, parsed strictly like ask's. *)
let ids () =
  let s = "5D2A0E43-3C6E-4F0B-A51A-6F1F8E8B9C22" in
  let member = Ask_integrator.Id.Member.of_string s in
  Alcotest.(check (option string))
    "any case, printed lowercase"
    (Some (String.lowercase_ascii s))
    (Option.map Ask_integrator.Id.Member.to_string member);
  Alcotest.(check bool)
    "trailing characters"
    true
    (Option.is_none (Ask_integrator.Id.Handler.of_string (s ^ "0")));
  Alcotest.(check bool)
    "fresh ids differ"
    false
    (Ask_integrator.Id.Handler.equal
       (Ask_integrator.Id.Handler.create ())
       (Ask_integrator.Id.Handler.create ()))
;;

let migration = Ask_integrator.Migration.handlers

let namespace () =
  Alcotest.(check string)
    "namespace"
    "ask_integrator_202612111201"
    Ask_integrator.Migration.namespace;
  Alcotest.(check string)
    "the migration's namespace"
    Ask_integrator.Migration.namespace
    (Veins.Migration.Namespace.value migration.namespace);
  Alcotest.check ptime "written_at" (at "2026-12-11T12:01:00Z") migration.written_at;
  Alcotest.(check (list string))
    "labels"
    [ "service_mappings"; "questionnaire_mappings" ]
    (List.map (fun (step : Veins.Migration.Step.t) -> step.label) migration.steps)
;;

(* The ids are what the state table records. A change here means a deployed
   database would run the steps again, so they are pinned literally. *)
let step_ids_pinned () =
  Alcotest.(check (list string))
    "step ids"
    [ "8b0eb8e4-146b-570b-876e-c1ede334a2dd"; "4579c574-23d8-5ee8-9828-4e99b87240bf" ]
    (List.map Veins.Migration.Id.value (Veins.Migration.step_ids migration))
;;

let both_dialects_written () =
  List.iter
    (fun (step : Veins.Migration.Step.t) ->
       List.iter
         (fun kind ->
            Alcotest.(check bool)
              step.label
              true
              (Veins.Migration.Sql.written step.up kind))
         [ Veins.Dialect.Mariadb; Postgresql ])
    migration.steps
;;

let sql_of (step : Veins.Migration.Step.t) kind =
  match Veins.Migration.Sql.for_kind step.up kind with
  | Some sql -> sql
  | None -> Alcotest.failf "step %S has no SQL for a dialect" step.label
;;

let dialects = [ Veins.Dialect.Mariadb, "mariadb"; Postgresql, "postgresql" ]
let contains ~sub s = Re.execp (Re.compile (Re.str sub)) s

(* As for ask's steps: one statement per step, so a failure on MariaDB can't
   leave a step half applied, and no IF NOT EXISTS, so an existing table fails
   the step. *)
let one_plain_statement_per_step () =
  List.iter
    (fun (step : Veins.Migration.Step.t) ->
       List.iter
         (fun (kind, name) ->
            let sql = sql_of step kind in
            let label = Printf.sprintf "%s: %s" step.label name in
            Alcotest.(check bool) (label ^ " has no ;") false (String.contains sql ';');
            Alcotest.(check bool)
              (label ^ " has no IF NOT EXISTS")
              false
              (contains ~sub:"IF NOT EXISTS" sql))
         dialects)
    migration.steps
;;

let tables () =
  Alcotest.(check (list string))
    "children before parents"
    [ "ask_integration_questionnaire_mappings"; "ask_integration_service_mappings" ]
    Ask_integrator.Migration.tables
;;

(* The cleaner's list must name every table the migration creates, and only
   those. *)
let tables_created () =
  let created kind =
    List.filter_map
      (fun step ->
         let sql = sql_of step kind in
         List.find_opt
           (fun table -> contains ~sub:(Printf.sprintf "CREATE TABLE %s (" table) sql)
           Ask_integrator.Migration.tables)
      migration.steps
  in
  List.iter
    (fun (kind, name) ->
       Alcotest.(check (list string))
         name
         (List.sort String.compare Ask_integrator.Migration.tables)
         (List.sort String.compare (created kind)))
    dialects
;;

let namespaces migrations =
  List.map
    (fun (m : Veins.Migration.t) -> Veins.Migration.Namespace.value m.namespace)
    migrations
;;

(* The integrator's tables refer to ask's, so in any set the integrator's
   migrations must run after ask's, also when a host lists them the other way
   round or moves both with shift_written_at. *)
let integrator_ordered_after_ask () =
  let expected = namespaces Ask.Migration.all @ namespaces Ask_integrator.Migration.all in
  Alcotest.(check (list string))
    "as written"
    expected
    (namespaces
       (Veins.Migration.order (Ask_integrator.Migration.all @ Ask.Migration.all)));
  List.iter
    (fun moved_to ->
       let shifted = Ask_integrator.Migration.shift_written_at (at moved_to) in
       Alcotest.(check (list string))
         ("shifted to " ^ moved_to)
         expected
         (namespaces (Veins.Migration.order (List.rev shifted)));
       Alcotest.(check (list ptime))
         ("written_at after shifting to " ^ moved_to)
         [ at moved_to
         ; Option.get (Ptime.add_span (at moved_to) (Ptime.Span.of_int_s 60))
         ]
         (List.map (fun (m : Veins.Migration.t) -> m.written_at) shifted))
    [ "2027-01-01T00:00:00Z"; "2020-06-30T23:59:30Z" ]
;;

let registers_next_to_ask () =
  let open Veins.Migration in
  register
    (create
       (Namespace.create "attributes")
       ~written_at:(ptime_of_string "2021-01-01T00:00:00Z")
     |> add_step (Step.create ~label:"qlu" (Sql.any "SELECT 1")));
  List.iter register (Ask.Migration.all @ Ask_integrator.Migration.all)
;;

let error_show () =
  let error = Ask_integrator.Error.Ask (Ask.Error.Template_not_found template) in
  Alcotest.(check bool)
    "equal"
    true
    (Ask_integrator.Error.equal error (Ask (Template_not_found template)));
  Alcotest.(check bool)
    "shows the ask error"
    true
    (Re.execp
       (Re.compile (Re.str "Template_not_found"))
       (Ask_integrator.Error.show error))
;;

let () =
  Alcotest.run
    "handler"
    [ ( "model"
      , [ Alcotest.test_case "handler_equal_lengths" `Quick handler_equal_lengths
        ; Alcotest.test_case "links_sorted_by_label" `Quick links_sorted_by_label
        ; Alcotest.test_case "lookups" `Quick lookups
        ; Alcotest.test_case "ids" `Quick ids
        ; Alcotest.test_case "error_show" `Quick error_show
        ] )
    ; ( "migration"
      , [ Alcotest.test_case "namespace" `Quick namespace
        ; Alcotest.test_case "step_ids_pinned" `Quick step_ids_pinned
        ; Alcotest.test_case "both_dialects_written" `Quick both_dialects_written
        ; Alcotest.test_case
            "one_plain_statement_per_step"
            `Quick
            one_plain_statement_per_step
        ; Alcotest.test_case "tables" `Quick tables
        ; Alcotest.test_case "tables_created" `Quick tables_created
        ; Alcotest.test_case
            "integrator_ordered_after_ask"
            `Quick
            integrator_ordered_after_ask
        ; Alcotest.test_case "registers_next_to_ask" `Quick registers_next_to_ask
        ] )
    ]
;;
