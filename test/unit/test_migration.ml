(* ask's migration values, without a database. The DDL itself is applied on
   both dialects by the integration suites. *)

let migration = Ask.Migration.questionnaires
let steps = migration.steps
let dialects = [ Veins.Dialect.Mariadb, "mariadb"; Postgresql, "postgresql" ]

let sql_of (step : Veins.Migration.Step.t) kind =
  match Veins.Migration.Sql.for_kind step.up kind with
  | Some sql -> sql
  | None -> Alcotest.failf "step %S has no SQL for a dialect" step.label
;;

let contains ~sub s = Re.execp (Re.compile (Re.str sub)) s

let namespace () =
  Alcotest.(check string) "namespace" "ask_202612111200" Ask.Migration.namespace;
  Alcotest.(check string)
    "the migration's namespace"
    Ask.Migration.namespace
    (Veins.Migration.Namespace.value migration.namespace);
  Alcotest.(check (list string))
    "all"
    [ Ask.Migration.namespace ]
    (List.map
       (fun (m : Veins.Migration.t) -> Veins.Migration.Namespace.value m.namespace)
       Ask.Migration.all)
;;

let written_at () =
  Alcotest.(check (testable Ptime.pp Ptime.equal))
    "written_at"
    (Veins.Migration.ptime_of_string "2026-12-11T12:00:00Z")
    migration.written_at
;;

let step_labels () =
  Alcotest.(check (list string))
    "labels"
    [ "templates"
    ; "questions"
    ; "template_question_mappings"
    ; "template_question_mappings_question"
    ; "questionnaires"
    ; "questionnaires_template"
    ; "answers"
    ; "answers_mapping"
    ; "storage_ledger"
    ; "storage_ledger_state"
    ; "storage_ledger_created"
    ]
    (List.map (fun (step : Veins.Migration.Step.t) -> step.label) steps)
;;

(* The ids are what the state table records. A change here means a deployed
   database would run the steps again, so they are pinned literally. *)
let step_ids_pinned () =
  Alcotest.(check (list string))
    "step ids"
    [ "311a0802-8455-59da-8d3f-835726caa594"
    ; "9fdfebcf-8a7c-57ff-b1df-23e0f277a584"
    ; "5b7f0c3e-e04f-597b-a740-054a1da43e6a"
    ; "f28a8ae2-031b-5ed1-ace5-a8eb83ff5e5b"
    ; "5e09737e-6452-5408-a44b-736dba2afb55"
    ; "2aba9b40-eb7c-5283-b999-d13f0ceff14c"
    ; "3e6da66f-4c0c-561f-9c92-b182c452130a"
    ; "cc357aa3-8b3f-543b-a61d-f8ea437b73f1"
    ; "c9dcb94d-bd97-5651-a594-1e736507c520"
    ; "56406d30-38fe-5caa-9b4f-90a1b9ac28d3"
    ; "3ad11d51-dde2-542e-aac3-4eea677d0cb9"
    ]
    (List.map Veins.Migration.Id.value (Veins.Migration.step_ids migration))
;;

(* A step without SQL for a dialect would block [migrate] on every database
   of that dialect. *)
let both_dialects_written () =
  List.iter
    (fun (step : Veins.Migration.Step.t) ->
       List.iter
         (fun (kind, name) ->
            Alcotest.(check bool)
              (Printf.sprintf "%s: %s" step.label name)
              true
              (Veins.Migration.Sql.written step.up kind))
         dialects)
    steps
;;

(* One statement per step, so a failure on MariaDB can't leave a step half
   applied, and no IF NOT EXISTS, so an existing table fails the step. *)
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
    steps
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
           Ask.Migration.tables)
      steps
  in
  List.iter
    (fun (kind, name) ->
       Alcotest.(check (list string))
         name
         (List.sort String.compare Ask.Migration.tables)
         (List.sort String.compare (created kind)))
    dialects;
  Alcotest.(check (list string))
    "children before parents"
    [ "ask_answers"
    ; "ask_storage_ledger"
    ; "ask_questionnaires"
    ; "ask_template_question_mappings"
    ; "ask_questions"
    ; "ask_templates"
    ]
    Ask.Migration.tables
;;

(* QLU registers its own migration under the namespace "attributes", which ask
   0.2 used too. Registering ask's migrations next to it must not raise. *)
let registers_next_to_attributes () =
  let open Veins.Migration in
  register
    (create
       (Namespace.create "attributes")
       ~written_at:(ptime_of_string "2021-01-01T00:00:00Z")
     |> add_step (Step.create ~label:"qlu" (Sql.any "SELECT 1")));
  List.iter register Ask.Migration.all
;;

let () =
  Alcotest.run
    "migration"
    [ ( "migration"
      , [ Alcotest.test_case "namespace" `Quick namespace
        ; Alcotest.test_case "written_at" `Quick written_at
        ; Alcotest.test_case "step_labels" `Quick step_labels
        ; Alcotest.test_case "step_ids_pinned" `Quick step_ids_pinned
        ; Alcotest.test_case "both_dialects_written" `Quick both_dialects_written
        ; Alcotest.test_case
            "one_plain_statement_per_step"
            `Quick
            one_plain_statement_per_step
        ; Alcotest.test_case "tables_created" `Quick tables_created
        ; Alcotest.test_case
            "registers_next_to_attributes"
            `Quick
            registers_next_to_attributes
        ] )
    ]
;;
