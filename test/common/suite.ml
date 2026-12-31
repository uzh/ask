open Lwt.Syntax
module T = Caqti.Templater.T

module type DIALECT = sig
  module Db : Veins.Pools_sig.Sig
  module Db_single : Veins.Pools_sig.Sig
  module Db_wide : Veins.Pools_sig.Sig

  val env : string
  val kind : Veins.Dialect.kind
end

let error = Alcotest.testable Ask.Error.pp Ask.Error.equal
let answer_value = Alcotest.testable Ask.Answer.pp Ask.Answer.equal
let question = Alcotest.testable Ask.Question.pp Ask.Question.equal
let storage_id = Alcotest.testable Ask.Id.Storage.pp Ask.Id.Storage.equal

let questionnaire_id =
  Alcotest.testable Ask.Id.Questionnaire.pp Ask.Id.Questionnaire.equal
;;

let ptime = Alcotest.testable Ptime.pp Ptime.equal

let get name = function
  | Ok value -> value
  | Error e -> Alcotest.failf "%s: %a" name Ask.Error.pp e
;;

let check_ok name result = Alcotest.(check (result unit error)) name (Ok ()) result

let check_error name expected result =
  Alcotest.(check (result unit error)) name (Error expected) result
;;

let invalid_answers errors = Ask.Error.Invalid_answers errors

let expect_exn name f check =
  Lwt.try_bind
    f
    (fun (_ : _) -> Alcotest.failf "%s: expected an exception" name)
    (fun exn -> Lwt.return (check exn))
;;

let database_failure name = function
  | Veins.Error.Failed (_ : Veins.Error.failure) -> ()
  | exn ->
    Alcotest.failf "%s: expected Veins.Error.Failed, got %s" name (Printexc.to_string exn)
;;

let contains ~sub s =
  let n = String.length sub in
  let rec from i =
    i + n <= String.length s && (String.equal (String.sub s i n) sub || from (i + 1))
  in
  from 0
;;

(* {1 Fixtures} *)

let text_question ?required ?(text = "Name") () =
  Ask.Question.make ?required ~text (Ask.Question.Kind.create_text ())
;;

let file_kind : Ask.Question.Kind.t =
  File { mime_types = [ "application/pdf"; "image/png" ]; max_file_size_mb = 1 }
;;

let file_question ?required () = Ask.Question.make ?required ~text:"CV" file_kind
let pdf_bytes body = "%PDF-1.4\n" ^ body

let pdf ?(filename = "cv.pdf") body : Ask.Answer_input.t =
  File { filename; base64 = Base64.encode_string (pdf_bytes body) }
;;

(* The longest text answer, in four-byte code points. *)
let longest_text = String.concat "" (List.init Ask.Limits.answer_text (fun _ -> "😀"))

(* {1 Raw statements}

   Run as the owner, behind ask's back. [Direct] requests: they are few and
   their SQL depends on arguments. *)

let raw request_type sql =
  Veins.Dialect.request Caqti.Template.Request.Direct request_type sql
  |> Veins.Request.create ~needs:Setup.admin
;;

let uuid_param kind = Veins.Dialect.uuid_value_fragment kind "?"
let uuid_column kind field = Veins.Dialect.uuid_select_fragment kind ~field

(* The database user a context's statements run as. *)
let current_user_request =
  Veins.Dialect.request
    Caqti.Template.Request.Direct
    T.(unit -->! string)
    (function
      | Mariadb -> "SELECT CURRENT_USER()"
      | Postgresql -> "SELECT CURRENT_USER")
  |> Veins.Request.create ~needs:Ask.Needs.read
;;

let ledger_rows_request =
  raw
    T.(unit -->* t2 string string)
    (fun kind ->
       Format.asprintf
         "SELECT %s, state FROM ask_storage_ledger ORDER BY id"
         (uuid_column kind "storage_id"))
;;

let insert_pending_request =
  raw
    T.(string -->. unit)
    (fun kind ->
       Format.asprintf
         "INSERT INTO ask_storage_ledger (storage_id, state) VALUES (%s, 'pending')"
         (uuid_param kind))
;;

let back_date_request =
  raw
    T.(string -->. unit)
    (fun kind ->
       let interval =
         match kind with
         | Mariadb -> "INTERVAL 2 HOUR"
         | Postgresql -> "INTERVAL '2 hours'"
       in
       Format.asprintf
         "UPDATE ask_storage_ledger SET created = created - %s, updated = updated - %s \
          WHERE storage_id = %s"
         interval
         interval
         (uuid_param kind))
;;

let answer_updated_request =
  raw
    T.(t2 string string -->! ptime)
    (fun kind ->
       Format.asprintf
         {sql|SELECT a.updated FROM ask_answers a
  JOIN ask_questionnaires qn ON qn.id = a.ask_questionnaire
  JOIN ask_template_question_mappings m ON m.id = a.ask_template_question_mapping
  JOIN ask_questions q ON q.id = m.ask_question
WHERE qn.uuid = %s AND q.uuid = %s|sql}
         (uuid_param kind)
         (uuid_param kind))
;;

(* An answer row as a legacy import could write it: any questionnaire with
   any question, no metadata. *)
let insert_answer_request =
  raw
    T.(t5 string (option string) (option string) string string -->. unit)
    (fun kind ->
       Format.asprintf
         {sql|INSERT INTO ask_answers
  (uuid, ask_questionnaire, ask_template, ask_template_question_mapping, text, storage_handle)
SELECT %s, qn.id, qn.ask_template, m.id, ?, %s
FROM ask_questionnaires qn,
  ask_template_question_mappings m JOIN ask_questions q ON q.id = m.ask_question
WHERE qn.uuid = %s AND q.uuid = %s|sql}
         (uuid_param kind)
         (uuid_param kind)
         (uuid_param kind)
         (uuid_param kind))
;;

let version_request =
  raw
    T.(string -->! int)
    (fun kind ->
       Format.asprintf
         "SELECT version FROM ask_questionnaires WHERE uuid = %s"
         (uuid_param kind))
;;

let columns_request =
  raw
    T.(unit -->* t4 string int string string)
    (function
      | Mariadb ->
        "SELECT table_name, ordinal_position, column_name, is_nullable FROM \
         information_schema.columns WHERE table_schema = DATABASE()"
      | Postgresql ->
        "SELECT table_name::text, ordinal_position::integer, column_name::text, \
         is_nullable::text FROM information_schema.columns WHERE table_schema = \
         current_schema()")
;;

let exec_sql sql = raw T.(unit -->. unit) (fun (_ : Veins.Dialect.kind) -> sql)

let int_query sql =
  Caqti.Templater.direct T.(unit -->! int) sql |> Veins.Request.create ~needs:Setup.admin
;;

(* Every column of ask's and the integrator's tables, one list for both
   dialects so they can't drift apart. *)
let expected_columns =
  let table name columns =
    List.map (fun (column, nullable) -> name, column, nullable) columns
  in
  let no column = column, "NO" in
  let yes column = column, "YES" in
  List.concat
    [ table
        "ask_answers"
        [ no "id"
        ; no "uuid"
        ; no "ask_questionnaire"
        ; no "ask_template"
        ; no "ask_template_question_mapping"
        ; yes "text"
        ; yes "storage_handle"
        ; yes "asset_filename"
        ; yes "asset_size"
        ; yes "asset_mime"
        ; no "created"
        ; no "updated"
        ]
    ; table
        "ask_integration_questionnaire_mappings"
        [ no "id"
        ; no "ask_integration_service_mapping"
        ; no "ask_questionnaire"
        ; no "questionnaire_label"
        ; no "created"
        ; no "updated"
        ]
    ; table
        "ask_integration_service_mappings"
        [ no "id"
        ; no "uuid"
        ; no "member_uuid"
        ; no "member_label"
        ; no "created"
        ; no "updated"
        ]
    ; table
        "ask_questionnaires"
        [ no "id"
        ; no "uuid"
        ; no "ask_template"
        ; no "version"
        ; no "created"
        ; no "updated"
        ]
    ; table
        "ask_questions"
        [ no "id"
        ; no "uuid"
        ; no "text"
        ; yes "label"
        ; yes "help_text"
        ; yes "default_value"
        ; yes "validation_regex"
        ; yes "question_type"
        ; yes "max_file_size_mb"
        ; yes "mime_types"
        ; yes "possible_options"
        ; yes "allow_other"
        ; no "created"
        ; no "updated"
        ]
    ; table
        "ask_storage_ledger"
        [ no "id"; no "storage_id"; no "state"; no "created"; no "updated" ]
    ; table
        "ask_template_question_mappings"
        [ no "id"
        ; no "uuid"
        ; no "ask_template"
        ; no "ask_question"
        ; no "question_order"
        ; yes "required"
        ; no "created"
        ; no "updated"
        ]
    ; table
        "ask_templates"
        [ no "id"; no "uuid"; no "label"; yes "description"; no "created"; no "updated" ]
    ]
  |> List.stable_sort (fun (a, _, _) (b, _, _) -> String.compare a b)
;;

(* A host's call that ends in an error, to run on any context. *)
type failing_call =
  { name : string
  ; expected : Ask.Error.t
  ; call :
      'maybe_txn.
      ('maybe_txn, [ `Read | `Write ]) Veins.Ctx.t -> (unit, Ask.Error.t) result Lwt.t
  }

module Make (D : DIALECT) = struct
  module Db = D.Db

  module Storage =
    Pooled_storage.Make
      (Db)
      (struct
        let label = Setup.label
        let login = Setup.writer_login
      end)

  module Single_storage =
    Pooled_storage.Make
      (D.Db_single)
      (struct
        let label = Setup.single_label
        let login = Setup.writer_login
      end)

  module Wide_storage =
    Pooled_storage.Make
      (D.Db_wide)
      (struct
        let label = Setup.wide_label
        let login = Setup.writer_login
      end)

  module Counted = Counting.Make (Db)
  module Faulty_db = Faulty.Make (Db)
  module Service = Ask.Make (Db) (Storage)
  module Counted_service = Ask.Make (Counted) (Storage)
  module Faulty_service = Ask.Make (Faulty_db) (Storage)
  module Single_service = Ask.Make (D.Db_single) (Single_storage)
  module Wide_service = Ask.Make (D.Db_wide) (Wide_storage)
  module Setup_db = Setup.Make (Db)
  module Cleanup_db = Cleanup.Make (Db)
  module Migrations = Veins.Migration.App.Make (Db)
  module Integrator = Suite_integrator.Make (Db)

  let ctx () = Db.label_ctx ~role:Setup.writer Setup.label
  let owner_ctx () = Db.label_ctx ~role:Setup.owner Setup.label
  let single_ctx () = D.Db_single.label_ctx ~role:Setup.writer Setup.single_label
  let wide_ctx () = D.Db_wide.label_ctx ~role:Setup.writer Setup.wide_label

  (* {2 Helpers} *)

  let template ?(label = "Template") questions =
    let* created = Service.Templates.create (ctx ()) ~label () in
    let id = get "create the template" created in
    let+ () =
      Lwt_list.iteri_s
        (fun order question ->
           let+ added =
             Service.Templates.add_question (ctx ()) ~template:id ~order question
           in
           get "add a question" added)
        questions
    in
    id
  ;;

  let instantiate template =
    let+ created = Service.Questionnaires.instantiate (ctx ()) template in
    get "instantiate" created
  ;;

  (* A questionnaire of a new template of [questions]. *)
  let questionnaire ?label questions =
    let* template = template ?label questions in
    instantiate template
  ;;

  let find id =
    let+ found = Service.Questionnaires.find (ctx ()) id in
    match found with
    | Some questionnaire -> questionnaire
    | None -> Alcotest.fail "the questionnaire is missing"
  ;;

  let stored_answer id (question : Ask.Question.t) =
    let+ questionnaire = find id in
    match Ask.Questionnaire.find_item question.id questionnaire with
    | Some item -> item.answer
    | None -> Alcotest.fail "the question is missing"
  ;;

  let check_answer name id question expected =
    let+ stored = stored_answer id question in
    Alcotest.(check (option answer_value)) name expected stored
  ;;

  let answer ?(required = `Listed) id inputs =
    Service.Questionnaires.answer (ctx ()) ~required id inputs
  ;;

  let stored_file id question =
    let+ stored = stored_answer id question in
    match stored with
    | Some (File file) -> file
    | Some (Text _) | None -> Alcotest.fail "expected a file answer"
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

  let check_rows name table expected =
    let+ n = count_rows table in
    Alcotest.(check int) (Format.asprintf "%s: rows in %s" name table) expected n
  ;;

  let ledger () =
    let+ rows = Db.collect (owner_ctx ()) ledger_rows_request () in
    List.map (fun (id, state) -> Ask.Id.Storage.of_string_exn id, state) rows
  ;;

  let check_ledger name expected =
    let+ rows = ledger () in
    Alcotest.(check (list (pair storage_id string))) (name ^ ": ledger") expected rows
  ;;

  let check_objects name expected =
    Alcotest.(check (list storage_id))
      (name ^ ": stored files")
      (List.sort Ask.Id.Storage.compare expected)
      (Storage.objects ())
  ;;

  let updated id (question : Ask.Question.t) =
    Db.find
      (owner_ctx ())
      answer_updated_request
      (Ask.Id.Questionnaire.to_string id, Ask.Id.Question.to_string question.id)
  ;;

  let insert_answer ?text ?handle id (question : Ask.Question.t) =
    Db.exec
      (owner_ctx ())
      insert_answer_request
      ( Ask.Id.Storage.(to_string (create ()))
      , text
      , Option.map Ask.Id.Storage.to_string handle
      , Ask.Id.Questionnaire.to_string id
      , Ask.Id.Question.to_string question.id )
  ;;

  let with_timeout name f =
    Lwt.pick
      [ f ()
      ; (let* () = Lwt_unix.sleep 30. in
         Alcotest.failf "%s: no answer within 30 s (waiting for a connection?)" name)
      ]
  ;;

  (* {2 Schema} *)

  let test_migrate_twice_is_a_no_op () =
    let* before = row_counts () in
    let* migrated = Migrations.migrate ~role:Setup.migrator Setup.label in
    (match migrated with
     | Ok () -> ()
     | Error e -> Alcotest.failf "migrate: %a" Veins.Error.pp e);
    let* status = Migrations.ready ~role:Setup.migrator Setup.label in
    (match status with
     | Ok status ->
       Alcotest.(check bool) "ready" true (Veins.Migration.Status.is_ready status)
     | Error e -> Alcotest.failf "ready: %a" Veins.Error.pp e);
    let+ after = row_counts () in
    Alcotest.(check (list (pair string int))) "nothing changed" before after
  ;;

  let test_columns_shared_by_both_dialects () =
    let+ columns = Db.collect (owner_ctx ()) columns_request () in
    let columns =
      columns
      |> List.filter (fun (table, _, _, _) -> List.mem table Cleanup.tables)
      |> List.sort (fun (t1, p1, _, _) (t2, p2, _, _) ->
        match String.compare t1 t2 with
        | 0 -> Int.compare p1 p2
        | c -> c)
      |> List.map (fun (table, _, column, nullable) -> table, column, nullable)
    in
    Alcotest.(check (list (triple string string string)))
      "columns and nullability"
      expected_columns
      columns
  ;;

  (* A misspelt <ENV>_WRITER_URL would run every test as the owner and hide
     a missing grant. *)
  let test_roles_connect_as_their_users () =
    let user ctx = Db.find ctx current_user_request () in
    let* owner = user (owner_ctx ()) in
    let check_role name role_env ctx =
      match Env.role_url D.env role_env with
      | None -> Lwt.return_unit
      | Some (_ : string) ->
        let+ user = user ctx in
        Alcotest.(check bool) (name ^ " is not the owner") false (String.equal user owner)
    in
    let* () = check_role "writer" "WRITER" (ctx ()) in
    check_role "migrator" "MIGRATOR" (Db.label_ctx ~role:Setup.migrator Setup.label)
  ;;

  (* Labels compare exactly on both dialects (case, accents, trailing
     spaces), in the column as an import writes it and through the API,
     which trims. *)
  let test_label_uniqueness_parity () =
    let insert label =
      Db.exec
        (owner_ctx ())
        (raw
           T.(t2 string string -->. unit)
           (fun kind ->
              Format.asprintf
                "INSERT INTO ask_templates (uuid, label) VALUES (%s, ?)"
                (uuid_param kind)))
        (Ask.Id.Template.(to_string (create ())), label)
    in
    let* () = Lwt_list.iter_s insert [ "b"; "b "; "B"; "ü"; "u" ] in
    let* () = check_rows "column" "ask_templates" 5 in
    let create label = Service.Templates.create (ctx ()) ~label () in
    let* created = Lwt_list.map_s create [ "a"; "A"; "é"; "e" ] in
    List.iter
      (fun created -> ignore (get "distinct label" created : Ask.Id.Template.t))
      created;
    let* padded = create "a " in
    check_error
      "trimmed label"
      (Template_label_taken "a")
      (Result.map (fun (_ : Ask.Id.Template.t) -> ()) padded);
    let* found = Service.Templates.find_by_label (ctx ()) "é" in
    Alcotest.(check (option string))
      "found by its exact label"
      (Some "é")
      (Option.map (fun (t : Ask.Template.t) -> t.label) found);
    let+ found = Service.Templates.find_by_label (ctx ()) "E" in
    Alcotest.(check bool) "no other case" true (Option.is_none found)
  ;;

  (* The composite foreign keys keep an answer's question in its
     questionnaire's template. *)
  let test_cross_template_answer_refused () =
    let first = text_question () in
    let other = text_question () in
    let* id = questionnaire ~label:"First" [ first ] in
    let* (_ : Ask.Id.Template.t) = template ~label:"Other" [ other ] in
    let* () =
      expect_exn
        "cross-template answer"
        (fun () -> insert_answer ~text:"x" id other)
        (database_failure "cross-template answer")
    in
    check_rows "refused" "ask_answers" 0
  ;;

  let test_text_xor_file () =
    let q = text_question () in
    let* id = questionnaire [ q ] in
    let* () =
      expect_exn
        "text and file"
        (fun () -> insert_answer ~text:"x" ~handle:(Ask.Id.Storage.create ()) id q)
        (database_failure "text and file")
    in
    check_rows "refused" "ask_answers" 0
  ;;

  let test_type_check () =
    let q = text_question () in
    let* (_ : Ask.Id.Questionnaire.t) = questionnaire [ q ] in
    expect_exn
      "unknown type"
      (fun () ->
         Db.exec
           (owner_ctx ())
           (raw
              T.(string -->. unit)
              (fun kind ->
                 Format.asprintf
                   "UPDATE ask_questions SET question_type = 'bogus' WHERE uuid = %s"
                   (uuid_param kind)))
           (Ask.Id.Question.to_string q.id))
      (database_failure "unknown type")
  ;;

  (* Plain CREATE: an existing table fails the step instead of being
     skipped. *)
  let test_create_table_twice_fails () =
    match Ask.Migration.questionnaires.steps with
    | [] -> Alcotest.fail "no steps"
    | first :: _ ->
      (match Veins.Migration.Sql.for_kind first.up D.kind with
       | None -> Alcotest.fail "no SQL for this dialect"
       | Some sql ->
         expect_exn
           "create ask_templates again"
           (fun () -> Db.exec (owner_ctx ()) (exec_sql sql) ())
           (database_failure "create ask_templates again"))
  ;;

  (* {2 Service} *)

  let test_round_trip_every_kind () =
    let questions =
      [ Ask.Question.make
          ~label:"Grüezi"
          ~help_text:"Hilfe ✓"
          ~text:"Text 😀"
          (Ask.Question.Kind.create_text ~default:"Vorgabe" ())
      ; Ask.Question.make ~required:true ~text:"Country" (Country { allow_other = true })
      ; Ask.Question.make
          ~text:"Select"
          (Select { options = [ "Ja"; "Nein"; "Vielleicht 🤔" ] })
      ; Ask.Question.make ~text:"Yes or no" Yes_no
      ; Ask.Question.make ~text:"Date" Date
      ; Ask.Question.make ~text:"Year" Year
      ; Ask.Question.make ~required:true ~text:"File" file_kind
      ; Ask.Question.make ~text:"Anything" (Ask.Question.Kind.create_text ~regex:"" ())
      ]
    in
    let* template_id = template ~label:"Every kind" questions in
    let* found = Service.Templates.find (ctx ()) template_id in
    (match found with
     | None -> Alcotest.fail "the template is missing"
     | Some found ->
       Alcotest.(check string) "label" "Every kind" found.label;
       Alcotest.(check (list (pair int question)))
         "questions"
         (List.mapi (fun order q -> order, q) questions)
         found.questions);
    let* id = instantiate template_id in
    let texts = [ longest_text; "other"; "Vielleicht 🤔"; "Yes"; "2024-02-29"; "1999" ] in
    let text_inputs =
      List.map2
        (fun (q : Ask.Question.t) text -> q.id, Ask.Answer_input.Text text)
        (List.filteri (fun i _ -> i < 6) questions)
        texts
    in
    let file = List.nth questions 6 in
    let anything = List.nth questions 7 in
    let* answered =
      answer
        ~required:`All
        id
        (text_inputs
         @ [ file.id, pdf ~filename:"../Lebenslauf 2024.pdf" "Grüezi"
           ; anything.id, Text "Anything 👍"
           ])
    in
    check_ok "answer" answered;
    let* questionnaire = find id in
    Alcotest.(check bool) "complete" true (Ask.Questionnaire.is_complete questionnaire);
    List.iter2
      (fun (q : Ask.Question.t) text ->
         Alcotest.(check (option answer_value))
           (Ask.Question.Kind.type_name q.kind)
           (Some (Text text))
           (Option.bind (Ask.Questionnaire.find_item q.id questionnaire) (fun item ->
              item.answer)))
      (List.filteri (fun i _ -> i < 6) questions)
      texts;
    let* () = check_answer "free text" id anything (Some (Text "Anything 👍")) in
    let* stored = stored_file id file in
    let bytes = pdf_bytes "Grüezi" in
    Alcotest.(check string) "sanitised filename" "Lebenslauf 2024.pdf" stored.filename;
    Alcotest.(check (option int)) "measured size" (Some (String.length bytes)) stored.size;
    Alcotest.(check (option string)) "sniffed type" (Some "application/pdf") stored.mime;
    check_objects "file" [ stored.storage_id ];
    (match Storage.find stored.storage_id with
     | None -> Alcotest.fail "the file is not stored"
     | Some object_ ->
       Alcotest.(check string) "stored bytes" (Base64.encode_string bytes) object_.base64);
    let+ owner = Service.Questionnaires.find_file (ctx ()) stored.storage_id in
    match owner with
    | None -> Alcotest.fail "find_file: no owner"
    | Some owner ->
      Alcotest.check questionnaire_id "owner" id owner.questionnaire;
      Alcotest.(check bool) "question" true (Ask.Id.Question.equal file.id owner.question)
  ;;

  (* Columns the migration leaves nullable (as ask 0.2 did) read as their
     defaults. *)
  let test_nullable_question_columns () =
    let questions =
      [ Ask.Question.make
          ~required:true
          ~label:"Label"
          ~help_text:"Help"
          ~text:"First"
          (Ask.Question.Kind.create_text ~default:"Default" ~regex:"^x$" ())
      ; Ask.Question.make ~text:"Second" (Select { options = [ "a"; "b" ] })
      ; Ask.Question.make ~text:"Third" Year
      ]
    in
    let* id = questionnaire ~label:"Nulls" questions in
    let* () =
      Db.exec
        (owner_ctx ())
        (exec_sql "UPDATE ask_template_question_mappings SET required = NULL")
        ()
    in
    let* () =
      Db.exec
        (owner_ctx ())
        (exec_sql
           "UPDATE ask_questions SET validation_regex = NULL, question_type = NULL, \
            label = NULL, help_text = NULL, default_value = NULL, allow_other = NULL")
        ()
    in
    let* questionnaire = find id in
    List.iter2
      (fun (expected : Ask.Question.t) (item : Ask.Questionnaire.Item.t) ->
         Alcotest.check
           question
           expected.text
           (Ask.Question.make
              ~id:expected.id
              ~text:expected.text
              (Text { default = None; regex = ".+" }))
           item.question)
      questions
      questionnaire.items;
    let first = List.hd questions in
    let* answered =
      Service.Questionnaires.answer_texts
        (ctx ())
        ~required:`All
        id
        [ first.id, Some "y" ]
    in
    check_ok "answerable" answered;
    check_answer "answered" id first (Some (Text "y"))
  ;;

  let test_legacy_empty_option_ignored () =
    let q = Ask.Question.make ~text:"Pick" (Select { options = [ "a"; "b" ] }) in
    let* id = questionnaire [ q ] in
    let* () =
      Db.exec
        (owner_ctx ())
        (raw
           T.(string -->. unit)
           (fun kind ->
              Format.asprintf
                "UPDATE ask_questions SET possible_options = 'a,, b ,' WHERE uuid = %s"
                (uuid_param kind)))
        (Ask.Id.Question.to_string q.id)
    in
    let* questionnaire = find id in
    Alcotest.(check (list question))
      "options"
      [ { q with kind = Select { options = [ "a"; "b" ] } } ]
      (List.map
         (fun (item : Ask.Questionnaire.Item.t) -> item.question)
         questionnaire.items);
    let* answered = answer id [ q.id, Text "b" ] in
    check_ok "an option" answered;
    let* answered = answer id [ q.id, Text "" ] in
    check_ok "blank" answered;
    check_answer "kept" id q (Some (Text "b"))
  ;;

  let test_text_answer_null_is_unanswered () =
    let q = text_question ~required:true () in
    let* id = questionnaire [ q ] in
    let* () = insert_answer id q in
    let* () = check_answer "no answer" id q None in
    let+ answered = answer ~required:`All id [] in
    check_error "still required" (invalid_answers [ q.id, Required ]) answered
  ;;

  let test_find_many () =
    let* template = template [ text_question () ] in
    let* ids =
      Lwt_list.map_s (fun () -> instantiate template) (List.init 65 (fun _ -> ()))
    in
    let ids = List.rev ids in
    let found_ids questionnaires =
      List.map (fun (q : Ask.Questionnaire.t) -> q.id) questionnaires
    in
    let* () =
      Lwt_list.iter_s
        (fun n ->
           let wanted = List.filteri (fun i _ -> i < n) ids in
           let+ found = Service.Questionnaires.find_many (ctx ()) wanted in
           Alcotest.(check (list questionnaire_id))
             (Format.asprintf "%d ids, in order" n)
             wanted
             (found_ids found))
        [ 1; 4; 5; 16; 17; 64; 65 ]
    in
    let a = List.nth ids 0 in
    let b = List.nth ids 1 in
    let unknown = Ask.Id.Questionnaire.create () in
    let* found = Service.Questionnaires.find_many (ctx ()) [ b; unknown; a; b ] in
    Alcotest.(check (list questionnaire_id))
      "unknown left out, each once"
      [ b; a ]
      (found_ids found);
    let+ found = Service.Questionnaires.find_many (ctx ()) [] in
    Alcotest.(check (list questionnaire_id)) "none" [] (found_ids found)
  ;;

  let test_statement_counts () =
    let q1 = text_question () in
    let q2 = text_question () in
    let* template = template [ q1; q2 ] in
    let* ids =
      Lwt_list.map_s (fun () -> instantiate template) (List.init 65 (fun _ -> ()))
    in
    let id = List.hd ids in
    let* (_ : Ask.Questionnaire.t option), n =
      Counted.count (fun () -> Counted_service.Questionnaires.find (ctx ()) id)
    in
    Alcotest.(check int) "find" 1 n;
    let* (_ : Ask.Questionnaire.t list), n =
      Counted.count (fun () ->
        Counted_service.Questionnaires.find_many
          (ctx ())
          (List.filteri (fun i _ -> i < 50) ids))
    in
    Alcotest.(check int) "find_many of 50" 1 n;
    let* (_ : Ask.Questionnaire.t list), n =
      Counted.count (fun () -> Counted_service.Questionnaires.find_many (ctx ()) ids)
    in
    Alcotest.(check int) "find_many of 65" 2 n;
    let text_answer inputs =
      Counted.count (fun () ->
        Counted_service.Questionnaires.answer (ctx ()) ~required:`Listed id inputs)
    in
    let* answered, n = text_answer [ q1.id, Text "a"; q2.id, Text "b" ] in
    check_ok "two writes" answered;
    Alcotest.(check int) "lock, reload, two writes and the version" 5 n;
    let+ answered, n = text_answer [ q1.id, Text "a"; q2.id, Text "b" ] in
    check_ok "no write" answered;
    Alcotest.(check int) "unchanged: lock and reload only" 2 n
  ;;

  let test_answer_twice_one_row () =
    let q = text_question () in
    let* id = questionnaire [ q ] in
    let* first = answer id [ q.id, Text "first" ] in
    check_ok "first" first;
    let* second = answer id [ q.id, Text "second" ] in
    check_ok "second" second;
    let* () = check_rows "replaced" "ask_answers" 1 in
    check_answer "the latest" id q (Some (Text "second"))
  ;;

  let test_answer_concurrent_one_row () =
    let q = text_question () in
    let* id = questionnaire [ q ] in
    let* first, second =
      Lwt.both (answer id [ q.id, Text "first" ]) (answer id [ q.id, Text "second" ])
    in
    check_ok "first" first;
    check_ok "second" second;
    let* () = check_rows "one row" "ask_answers" 1 in
    let+ stored = stored_answer id q in
    match stored with
    | Some (Text ("first" | "second")) -> ()
    | _ -> Alcotest.fail "one of the two answers"
  ;;

  (* ask never calls the storage while it holds a connection: with a pool of
     one, which the storage shares, it would wait for itself. *)
  let test_answer_pool_size_1 () =
    let q = file_question () in
    let* id = questionnaire [ q ] in
    with_timeout "pool of one" (fun () ->
      let answer input =
        Single_service.Questionnaires.answer
          (single_ctx ())
          ~required:`Listed
          id
          [ q.id, input ]
      in
      let* first = answer (pdf "first") in
      check_ok "new file" first;
      let* replaced = answer (pdf "second") in
      check_ok "replaced file, released after the commit" replaced;
      Alcotest.(check int) "one file" 1 (List.length (Single_storage.objects ()));
      let* () = Single_service.Questionnaires.delete (single_ctx ()) [ id ] in
      Alcotest.(check int)
        "deleted with the questionnaire"
        0
        (List.length (Single_storage.objects ()));
      let+ report = Single_service.Maintenance.sweep (single_ctx ()) () in
      Alcotest.(check int) "nothing to sweep" 0 report.deleted)
  ;;

  let test_answer_by_id () =
    let first = text_question ~text:"Same" () in
    let second = text_question ~text:"Same" () in
    let* id = questionnaire [ first; second ] in
    let* answered = answer id [ second.id, Text "second" ] in
    check_ok "answer" answered;
    let* () = check_answer "first" id first None in
    check_answer "second" id second (Some (Text "second"))
  ;;

  let test_mixed_text_and_file () =
    let text = text_question () in
    let file = file_question () in
    let* id = questionnaire [ text; file ] in
    let* answered = answer id [ text.id, Text "Ada"; file.id, pdf "cv" ] in
    check_ok "answer" answered;
    let* () = check_answer "text" id text (Some (Text "Ada")) in
    let+ stored = stored_file id file in
    check_objects "file" [ stored.storage_id ]
  ;;

  let test_required_all_reports_files () =
    let text = text_question ~required:true () in
    let file = file_question ~required:true () in
    let* id = questionnaire [ text; file ] in
    let* answered = answer ~required:`All id [ text.id, Text "Ada" ] in
    check_error "the file is missing" (invalid_answers [ file.id, Required ]) answered;
    let* () = check_rows "nothing written" "ask_answers" 0 in
    let+ answered = answer ~required:`Except_files id [ text.id, Text "Ada" ] in
    check_ok "files exempt" answered
  ;;

  let test_add_same_question_twice () =
    let q = text_question () in
    let* template_id = template [ q ] in
    let* other = template ~label:"Other" [] in
    let* added =
      Service.Templates.add_question (ctx ()) ~template:template_id ~order:1 q
    in
    check_error "same template" (Question_exists q.id) added;
    let* added = Service.Templates.add_question (ctx ()) ~template:other ~order:0 q in
    check_error "other template" (Question_exists q.id) added;
    let* added =
      Service.Templates.add_question
        (ctx ())
        ~template:template_id
        ~order:0
        (text_question ())
    in
    check_error
      "order taken"
      (Question_order_taken { template = template_id; order = 0 })
      added;
    check_rows "one mapping" "ask_template_question_mappings" 1
  ;;

  let test_set_required () =
    let q = text_question () in
    let* template_id = template [ q ] in
    let* set = Service.Templates.set_required (ctx ()) ~template:template_id q.id true in
    check_ok "set" set;
    let+ found = Service.Templates.find (ctx ()) template_id in
    match found with
    | Some { questions = [ (0, found) ]; _ } ->
      Alcotest.(check bool) "required" true found.required
    | _ -> Alcotest.fail "one question"
  ;;

  (* A blank text neither clears an answer nor counts as one (the user's
     decision). *)
  let test_blank_keeps_the_stored_answer () =
    let optional = text_question () in
    let required = text_question ~required:true () in
    let* id = questionnaire [ optional; required ] in
    let* answered = answer id [ required.id, Text "  " ] in
    check_error "blank is no answer" (invalid_answers [ required.id, Required ]) answered;
    let* answered =
      answer id [ optional.id, Text "kept"; required.id, Text "kept too" ]
    in
    check_ok "answer" answered;
    let* answered =
      answer ~required:`All id [ optional.id, Text ""; required.id, Text " " ]
    in
    check_ok "blanks" answered;
    let* () = check_answer "optional kept" id optional (Some (Text "kept")) in
    check_answer "required kept" id required (Some (Text "kept too"))
  ;;

  let test_clear () =
    let optional = text_question () in
    let required = text_question ~required:true () in
    let file = file_question () in
    let* id = questionnaire [ optional; required; file ] in
    let* answered =
      answer id [ optional.id, Text "a"; required.id, Text "b"; file.id, pdf "cv" ]
    in
    check_ok "answer" answered;
    let* answered = answer id [ required.id, Clear ] in
    check_error "required" (invalid_answers [ required.id, Required ]) answered;
    let* answered = answer id [ optional.id, Clear; file.id, Clear ] in
    check_ok "clear" answered;
    let* () = check_answer "optional cleared" id optional None in
    let* () = check_answer "file cleared" id file None in
    let* () = check_answer "required kept" id required (Some (Text "b")) in
    check_objects "the file is deleted" [];
    let* () = check_ledger "released and deleted" [] in
    let+ answered = answer id [ optional.id, Clear ] in
    check_ok "nothing to clear" answered
  ;;

  let test_unchanged_keeps_updated () =
    let q = text_question () in
    let* id = questionnaire [ q ] in
    let* answered = answer id [ q.id, Text "same" ] in
    check_ok "first" answered;
    let* first = updated id q in
    let* () = Lwt_unix.sleep 0.05 in
    let* answered = answer id [ q.id, Text "same" ] in
    check_ok "unchanged" answered;
    let* unchanged = updated id q in
    Alcotest.check ptime "unchanged" first unchanged;
    let* () = Lwt_unix.sleep 0.05 in
    let* answered = answer id [ q.id, Text "other" ] in
    check_ok "changed" answered;
    let* changed = updated id q in
    Alcotest.(check bool) "changed" true (Ptime.is_later changed ~than:first);
    (* MariaDB's collation finds these equal. *)
    let* () = Lwt_unix.sleep 0.05 in
    let* answered = answer id [ q.id, Text "Öther" ] in
    check_ok "case and accent" answered;
    let+ recased = updated id q in
    Alcotest.(check bool) "case and accent" true (Ptime.is_later recased ~than:changed)
  ;;

  let test_text_for_file_wrong_kind () =
    let text = text_question () in
    let file = file_question () in
    let* id = questionnaire [ text; file ] in
    let* answered = answer id [ text.id, pdf "cv"; file.id, Text "cv.pdf" ] in
    check_error
      "both"
      (invalid_answers [ text.id, Wrong_kind; file.id, Wrong_kind ])
      answered;
    check_objects "nothing stored" [];
    check_rows "nothing written" "ask_answers" 0
  ;;

  (* [answer] reloads by id: a caller's [with_submitted] overlay doesn't
     count. *)
  let test_forged_overlay_ignored () =
    let q = text_question ~required:true () in
    let* id = questionnaire [ q ] in
    let* questionnaire = find id in
    let overlay =
      Ask.Questionnaire.with_submitted [ q.id, Text "forged" ] questionnaire
    in
    Alcotest.(check bool)
      "the overlay looks complete"
      true
      (Ask.Questionnaire.is_complete overlay);
    let* answered = answer ~required:`All overlay.id [] in
    check_error "still required" (invalid_answers [ q.id, Required ]) answered;
    check_answer "nothing stored" id q None
  ;;

  let test_clear_foreign_question_unknown () =
    let own = text_question () in
    let foreign = text_question () in
    let* id = questionnaire [ own ] in
    let* other = questionnaire ~label:"Other" [ foreign ] in
    let* answered = answer other [ foreign.id, Text "theirs" ] in
    check_ok "theirs" answered;
    let* answered = answer id [ foreign.id, Clear ] in
    check_error "unknown" (invalid_answers [ foreign.id, Unknown_question ]) answered;
    let missing = Ask.Id.Questionnaire.create () in
    let* answered = answer missing [ own.id, Text "x" ] in
    check_error "unknown questionnaire" (Questionnaire_not_found missing) answered;
    check_answer "theirs kept" other foreign (Some (Text "theirs"))
  ;;

  (* Every [Error] comes before the first write: no table changes, on a
     label context or in a host's transaction that commits. *)
  let test_error_paths_leave_no_rows () =
    let q = text_question ~required:true () in
    let optional = text_question () in
    let* template_id = template ~label:"Errors" [ q; optional ] in
    let* id = instantiate template_id in
    let missing_template = Ask.Id.Template.create () in
    let missing_question = Ask.Id.Question.create () in
    let missing_questionnaire = Ask.Id.Questionnaire.create () in
    let invalid = Ask.Question.make ~text:" " (Select { options = [] }) in
    let invalid_errors =
      match Ask.Question.check invalid with
      | Ok () -> Alcotest.fail "the invalid question passes its check"
      | Error errors -> errors
    in
    let fresh = text_question () in
    let unit result = Result.map (fun (_ : _) -> ()) result in
    let calls =
      [ { name = "create: invalid"
        ; expected = Invalid_template [ Empty "label" ]
        ; call =
            (fun ctx ->
              let+ r = Service.Templates.create ctx ~label:"  " () in
              unit r)
        }
      ; { name = "create: id"
        ; expected = Template_exists template_id
        ; call =
            (fun ctx ->
              let+ r = Service.Templates.create ctx ~id:template_id ~label:"New" () in
              unit r)
        }
      ; { name = "create: label"
        ; expected = Template_label_taken "Errors"
        ; call =
            (fun ctx ->
              let+ r = Service.Templates.create ctx ~label:" Errors" () in
              unit r)
        }
      ; { name = "add_question: invalid"
        ; expected = Invalid_question { question = invalid.id; errors = invalid_errors }
        ; call =
            (fun ctx ->
              Service.Templates.add_question ctx ~template:template_id ~order:5 invalid)
        }
      ; { name = "add_question: template"
        ; expected = Template_not_found missing_template
        ; call =
            (fun ctx ->
              Service.Templates.add_question ctx ~template:missing_template ~order:0 fresh)
        }
      ; { name = "add_question: question"
        ; expected = Question_exists q.id
        ; call =
            (fun ctx ->
              Service.Templates.add_question ctx ~template:template_id ~order:5 q)
        }
      ; { name = "add_question: order"
        ; expected = Question_order_taken { template = template_id; order = 1 }
        ; call =
            (fun ctx ->
              Service.Templates.add_question ctx ~template:template_id ~order:1 fresh)
        }
      ; { name = "set_required"
        ; expected =
            Question_not_in_template
              { template = template_id; question = missing_question }
        ; call =
            (fun ctx ->
              Service.Templates.set_required
                ctx
                ~template:template_id
                missing_question
                true)
        }
      ; { name = "instantiate: template"
        ; expected = Template_not_found missing_template
        ; call =
            (fun ctx ->
              let+ r = Service.Questionnaires.instantiate ctx missing_template in
              unit r)
        }
      ; { name = "instantiate: id"
        ; expected = Questionnaire_exists id
        ; call =
            (fun ctx ->
              let+ r = Service.Questionnaires.instantiate ctx ~id template_id in
              unit r)
        }
      ; { name = "answer_texts: questionnaire"
        ; expected = Questionnaire_not_found missing_questionnaire
        ; call =
            (fun ctx ->
              Service.Questionnaires.answer_texts
                ctx
                ~required:`Listed
                missing_questionnaire
                [ q.id, Some "x" ])
        }
      ; { name = "answer_texts: answers"
        ; expected =
            invalid_answers [ q.id, Required; missing_question, Unknown_question ]
        ; call =
            (fun ctx ->
              Service.Questionnaires.answer_texts
                ctx
                ~required:`All
                id
                [ optional.id, Some "valid"; missing_question, Some "x" ])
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
    let* answered = answer id [ optional.id, pdf "cv"; missing_question, pdf "cv" ] in
    check_error
      "answer"
      (invalid_answers [ optional.id, Wrong_kind; missing_question, Unknown_question ])
      answered;
    check_objects "answer: nothing stored" [];
    let+ after = row_counts () in
    Alcotest.(check (list (pair string int))) "answer: rows" before after
  ;;

  (* {2 Atomicity} *)

  let three_files () =
    let files = [ file_question (); file_question (); file_question () ] in
    let+ id = questionnaire files in
    id, files
  ;;

  let test_upload_fails_db_untouched () =
    let* id, files = three_files () in
    Storage.fail_next_upload ~after:1 ();
    let* () =
      expect_exn
        "second upload"
        (fun () ->
           answer
             id
             (List.mapi (fun i (q : Ask.Question.t) -> q.id, pdf (string_of_int i)) files))
        (function
          | Pooled_storage.Injected _ -> ()
          | exn ->
            Alcotest.failf
              "expected the storage's exception, got %s"
              (Printexc.to_string exn))
    in
    Alcotest.(check int)
      "two uploads tried"
      2
      (List.length (Storage.uploads_attempted ()));
    check_objects "the first file is deleted again" [];
    let* () = check_rows "no answers" "ask_answers" 0 in
    check_ledger "no pending rows" []
  ;;

  let test_db_fails_new_file_deleted () =
    let q = file_question () in
    let* id = questionnaire [ q ] in
    let* answered = answer id [ q.id, pdf "old" ] in
    check_ok "old" answered;
    let* old = stored_file id q in
    (* After the upload: lock, reload, activation, then the upsert fails. *)
    Storage.on_upload (fun (_ : Ask.Id.Storage.t) ->
      Faulty_db.fail_at 4;
      Lwt.return_unit);
    let* () =
      expect_exn
        "upsert"
        (fun () ->
           Faulty_service.Questionnaires.answer
             (ctx ())
             ~required:`Listed
             id
             [ q.id, pdf "new" ])
        (function
          | Faulty.Injected -> ()
          | exn ->
            Alcotest.failf
              "expected the injected failure, got %s"
              (Printexc.to_string exn))
    in
    let* () = check_answer "old answer" id q (Some (File old)) in
    check_objects "the new file is deleted, the old one kept" [ old.storage_id ];
    check_ledger "no pending rows" []
  ;;

  (* The answers commit, but the call raises as if COMMIT's reply was lost:
     the compensation must keep the committed answer's file. *)
  let test_lost_commit_reply_keeps_files () =
    let q = file_question () in
    let* id = questionnaire [ q ] in
    Faulty_db.lose_commit_reply ();
    let* () =
      expect_exn
        "commit reply"
        (fun () ->
           Faulty_service.Questionnaires.answer
             (ctx ())
             ~required:`Listed
             id
             [ q.id, pdf "committed" ])
        (function
          | Faulty.Injected -> ()
          | exn ->
            Alcotest.failf
              "expected the injected failure, got %s"
              (Printexc.to_string exn))
    in
    let* stored = stored_file id q in
    check_objects "the committed answer's file is kept" [ stored.storage_id ];
    check_ledger "no rows" []
  ;;

  let test_answer_failure_midway_rolls_back () =
    let first = text_question () in
    let second = text_question () in
    let* id = questionnaire [ first; second ] in
    (* Lock, reload, the first upsert, then the second one fails. *)
    Faulty_db.fail_at 4;
    let* () =
      expect_exn
        "second write"
        (fun () ->
           Faulty_service.Questionnaires.answer
             (ctx ())
             ~required:`Listed
             id
             [ first.id, Text "a"; second.id, Text "b" ])
        (function
          | Faulty.Injected -> ()
          | exn ->
            Alcotest.failf
              "expected the injected failure, got %s"
              (Printexc.to_string exn))
    in
    let* () = check_answer "first rolled back" id first None in
    check_answer "second" id second None
  ;;

  let test_replace_keeps_old_until_commit () =
    let q = file_question () in
    let* id = questionnaire [ q ] in
    let* answered = answer id [ q.id, pdf "old" ] in
    check_ok "old" answered;
    let* old = stored_file id q in
    let* answered = answer id [ q.id, pdf "new" ] in
    check_ok "new" answered;
    let* replacement = stored_file id q in
    Alcotest.(check bool)
      "a new storage id"
      false
      (Ask.Id.Storage.equal old.storage_id replacement.storage_id);
    check_objects "the old file is deleted" [ replacement.storage_id ];
    let* () = check_ledger "empty" [] in
    let* owner = Service.Questionnaires.find_file (ctx ()) old.storage_id in
    Alcotest.(check bool) "the old file has no owner" true (Option.is_none owner);
    let+ owner = Service.Questionnaires.find_file (ctx ()) replacement.storage_id in
    Alcotest.(check bool) "the new one has" true (Option.is_some owner)
  ;;

  let test_release_failure_swept () =
    let q = file_question () in
    let* id = questionnaire [ q ] in
    let* answered = answer id [ q.id, pdf "old" ] in
    check_ok "old" answered;
    let* old = stored_file id q in
    Storage.fail_next_delete ();
    let* answered = answer id [ q.id, pdf "new" ] in
    check_ok "the answer commits all the same" answered;
    let* replacement = stored_file id q in
    let* () = check_ledger "the old file stays listed" [ old.storage_id, "released" ] in
    check_objects "both files" [ old.storage_id; replacement.storage_id ];
    let* report = Service.Maintenance.sweep (ctx ()) () in
    Alcotest.(check string)
      "report"
      (Service.Maintenance.Report.show { claimed = 0; deleted = 1; failed = 0 })
      (Service.Maintenance.Report.show report);
    check_objects "swept" [ replacement.storage_id ];
    check_ledger "empty" []
  ;;

  (* An upload whose answer never committed, as a crash leaves it. *)
  let pending_upload () =
    let id = Ask.Id.Storage.create () in
    let* () =
      Db.exec (owner_ctx ()) insert_pending_request (Ask.Id.Storage.to_string id)
    in
    let+ () =
      Storage.upload
        ~id
        ~filename:"crash.pdf"
        ~size:3
        ~mime:"application/pdf"
        ~base64:"AAAA"
    in
    id
  ;;

  let test_crash_before_commit_swept () =
    let* stale = pending_upload () in
    let* () = Db.exec (owner_ctx ()) back_date_request (Ask.Id.Storage.to_string stale) in
    let* fresh = pending_upload () in
    let* report = Service.Maintenance.sweep (ctx ()) () in
    Alcotest.(check string)
      "report"
      (Service.Maintenance.Report.show { claimed = 1; deleted = 1; failed = 0 })
      (Service.Maintenance.Report.show report);
    check_objects "the stale file is deleted, the fresh one kept" [ fresh ];
    check_ledger "the fresh one stays pending" [ fresh, "pending" ]
  ;;

  (* A sweeper claiming an in-flight upload wins: [answer] reports
     [Conflict] and keeps the stored answer. *)
  let test_sweeper_wins_conflict () =
    let q = file_question () in
    let* id = questionnaire [ q ] in
    let* answered = answer id [ q.id, pdf "old" ] in
    check_ok "old" answered;
    let* old = stored_file id q in
    Storage.on_upload (fun (_ : Ask.Id.Storage.t) ->
      let+ report = Service.Maintenance.sweep (ctx ()) ~grace:Ptime.Span.zero () in
      Alcotest.(check int) "claimed" 1 report.claimed);
    let* answered = answer id [ q.id, pdf "new" ] in
    check_error "conflict" Conflict answered;
    let* () = check_answer "unchanged" id q (Some (File old)) in
    check_objects "the claimed file is deleted" [ old.storage_id ];
    check_ledger "empty" []
  ;;

  (* Uploading again after the sweep stands for an upload slower than it. *)
  let sweep_before_stored id =
    let* report = Service.Maintenance.sweep (ctx ()) ~grace:Ptime.Span.zero () in
    Alcotest.(check bool) "claimed" true (report.claimed > 0);
    Storage.upload ~id ~filename:"late.pdf" ~size:3 ~mime:"application/pdf" ~base64:"AAAA"
  ;;

  let test_swept_before_stored () =
    let q = file_question () in
    let* id = questionnaire ~label:"Late" [ q ] in
    Storage.on_upload sweep_before_stored;
    let* answered = answer id [ q.id, pdf "late" ] in
    check_error "conflict" Conflict answered;
    check_objects "the late file is deleted" [];
    let* () = check_ledger "conflict" [] in
    let* id, files = three_files () in
    Storage.on_upload (fun file ->
      let+ () = sweep_before_stored file in
      Storage.fail_next_upload ());
    let* () =
      expect_exn
        "second upload"
        (fun () ->
           answer id (List.map (fun (q : Ask.Question.t) -> q.id, pdf "late") files))
        (function
          | Pooled_storage.Injected _ -> ()
          | exn -> Alcotest.failf "unexpected %s" (Printexc.to_string exn))
    in
    check_objects "the first, late file is deleted" [];
    check_ledger "failed upload" []
  ;;

  let test_failed_discard_keeps_the_error () =
    let q = file_question () in
    let* id = questionnaire [ q ] in
    Storage.fail_next_upload ();
    (* Load, pending row, then the discard's first statement fails. *)
    Faulty_db.fail_at 3;
    let* () =
      expect_exn
        "upload"
        (fun () ->
           Faulty_service.Questionnaires.answer
             (ctx ())
             ~required:`Listed
             id
             [ q.id, pdf "cv" ])
        (function
          | Pooled_storage.Injected _ -> ()
          | exn ->
            Alcotest.failf
              "expected the storage's exception, got %s"
              (Printexc.to_string exn))
    in
    check_ledger
      "left for the sweeper"
      (List.map (fun id -> id, "pending") (Storage.uploads_attempted ()))
  ;;

  let test_sweep_passes_undeletable_files () =
    let upload (_ : int) =
      let* id = pending_upload () in
      let+ () = Db.exec (owner_ctx ()) back_date_request (Ask.Id.Storage.to_string id) in
      id
    in
    let* stuck = Lwt_list.map_s upload [ 1; 2 ] in
    let* fine = Lwt_list.map_s upload [ 3; 4 ] in
    Storage.fail_deletes_of stuck;
    let sweep name expected =
      let+ report = Service.Maintenance.sweep (ctx ()) ~limit:2 () in
      Alcotest.(check string)
        name
        (Service.Maintenance.Report.show expected)
        (Service.Maintenance.Report.show report)
    in
    let* () = sweep "stuck files first" { claimed = 4; deleted = 0; failed = 2 } in
    check_objects "nothing deleted" (stuck @ fine);
    let* () = sweep "then the others" { claimed = 0; deleted = 2; failed = 0 } in
    check_objects "only the stuck ones left" stuck;
    check_ledger "still listed" (List.map (fun id -> id, "released") stuck)
  ;;

  let answered_file () =
    let q = file_question () in
    let* id = questionnaire [ q ] in
    let* answered = answer id [ q.id, pdf "cv" ] in
    check_ok "file" answered;
    let+ file = stored_file id q in
    id, file
  ;;

  let test_delete_in_rolled_back_transaction () =
    let* id, file = answered_file () in
    let* () =
      Lwt.catch
        (fun () ->
           Db.transaction_ctx ~role:Setup.writer Setup.label (fun tx ->
             let* () = Service.Questionnaires.delete tx [ id ] in
             Lwt.fail Exit))
        (function
          | Exit -> Lwt.return_unit
          | exn -> Lwt.reraise exn)
    in
    let* () = Service.Maintenance.flush () in
    check_objects "kept" [ file.storage_id ];
    let* () = check_ledger "no rows" [] in
    let+ found = Service.Questionnaires.find (ctx ()) id in
    Alcotest.(check bool) "the questionnaire is kept" true (Option.is_some found)
  ;;

  let test_delete_in_committed_transaction () =
    let* id, (_ : Ask.Answer.File.t) = answered_file () in
    let* () =
      Db.transaction_ctx ~role:Setup.writer Setup.label (fun tx ->
        Service.Questionnaires.delete tx [ id ])
    in
    let* () = Service.Maintenance.flush () in
    check_objects "deleted after the commit" [];
    let* () = check_ledger "no rows" [] in
    let* () = check_rows "no answers" "ask_answers" 0 in
    let+ found = Service.Questionnaires.find (ctx ()) id in
    Alcotest.(check bool) "the questionnaire is deleted" true (Option.is_none found)
  ;;

  (* In a host's transaction, a file [answer_texts] clears is deleted after
     the commit and kept on rollback. *)
  let test_answer_texts_clears_after_commit () =
    let q = file_question () in
    let* id = questionnaire [ q ] in
    let* answered = answer id [ q.id, pdf "cv" ] in
    check_ok "file" answered;
    let* file = stored_file id q in
    let clear tx =
      Service.Questionnaires.answer_texts tx ~required:`Listed id [ q.id, None ]
    in
    let* () =
      Lwt.catch
        (fun () ->
           Db.transaction_ctx ~role:Setup.writer Setup.label (fun tx ->
             let* cleared = clear tx in
             check_ok "cleared, then rolled back" cleared;
             Lwt.fail Exit))
        (function
          | Exit -> Lwt.return_unit
          | exn -> Lwt.reraise exn)
    in
    let* () = Service.Maintenance.flush () in
    check_objects "kept after the rollback" [ file.storage_id ];
    let* () = check_answer "still answered" id q (Some (File file)) in
    let* cleared = Db.transaction_ctx ~role:Setup.writer Setup.label clear in
    check_ok "cleared" cleared;
    let* () = Service.Maintenance.flush () in
    check_objects "deleted after the commit" [];
    let* () = check_ledger "no rows" [] in
    check_answer "no answer" id q None
  ;;

  (* {2 Concurrency}

     ask writes answers under the questionnaire's row lock and reads them
     with a plain read. On MariaDB, a locking read of the answers took shared
     gap locks on their unique index, and writers of different questionnaires
     deadlocked on each other's inserts. These tests run enough writers at
     once, each on its own connection, to show that. *)

  let writers = 40

  let version id =
    Db.find (owner_ctx ()) version_request (Ask.Id.Questionnaire.to_string id)
  ;;

  let check_version name id expected =
    let+ actual = version id in
    Alcotest.(check int) (name ^ ": version") expected actual
  ;;

  let describe_exn = function
    | Veins.Error.Failed failure -> Format.asprintf "%a" Caqti.Error.pp failure.error
    | exn -> Printexc.to_string exn
  ;;

  (* Runs every call at once; fails if any raised or returned an error. A
     deadlock raises veins' database failure (MariaDB errno 1213, PostgreSQL
     SQLSTATE 40P01). *)
  let all_at_once name calls =
    let+ outcomes =
      Lwt_list.map_p
        (fun call ->
           Lwt.catch
             (fun () ->
                let+ result = call () in
                Result.map_error (Format.asprintf "%a" Ask.Error.pp) result)
             (fun exn -> Lwt.return_error (describe_exn exn)))
        calls
    in
    let failures =
      List.filter_map
        (function
          | Ok () -> None
          | Error message -> Some message)
        outcomes
    in
    match failures with
    | [] -> ()
    | first :: _ ->
      let deadlocks =
        List.length
          (List.filter (fun message -> contains ~sub:"eadlock" message) failures)
      in
      Alcotest.failf
        "%s: %d of %d calls failed, %d of them deadlocked. The first: %s"
        name
        (List.length failures)
        (List.length calls)
        deadlocks
        first
  ;;

  let fresh_questionnaires template =
    Lwt_list.map_s (fun (_ : int) -> instantiate template) (List.init writers Fun.id)
  ;;

  let test_concurrent_texts_on_distinct_questionnaires () =
    let first = text_question () in
    let second = text_question () in
    let* template = template [ first; second ] in
    let* ids = fresh_questionnaires template in
    let round name inputs =
      all_at_once
        name
        (List.mapi
           (fun i id () ->
              Wide_service.Questionnaires.answer_texts
                (wide_ctx ())
                ~required:`Listed
                id
                (inputs i))
           ids)
    in
    let* () =
      round "first answers" (fun i ->
        [ first.id, Some (Printf.sprintf "first %d" i); second.id, Some "second" ])
    in
    let* () =
      round "replace one, clear the other" (fun i ->
        [ first.id, Some (Printf.sprintf "replaced %d" i); second.id, None ])
    in
    let* () = round "answer again" (fun (_ : int) -> [ second.id, Some "again" ]) in
    (* A host's transaction that reads first, as a form handler does, still
       plans on its plain read: nobody else wrote these questionnaires. *)
    let* () =
      all_at_once
        "in host transactions after a read"
        (List.mapi
           (fun i id () ->
              D.Db_wide.transaction_ctx ~role:Setup.writer Setup.wide_label (fun tx ->
                let* (_ : Ask.Questionnaire.t option) =
                  Wide_service.Questionnaires.find tx id
                in
                Wide_service.Questionnaires.answer_texts
                  tx
                  ~required:`Listed
                  id
                  [ first.id, Some (Printf.sprintf "host %d" i) ]))
           ids)
    in
    let* () = check_rows "two answers each" "ask_answers" (2 * writers) in
    Lwt_list.iteri_s
      (fun i id ->
         let* () =
           check_answer "first" id first (Some (Text (Printf.sprintf "host %d" i)))
         in
         let* () = check_answer "second" id second (Some (Text "again")) in
         check_version "four changes" id 4)
      ids
  ;;

  let test_concurrent_files_on_distinct_questionnaires () =
    let text = text_question () in
    let file = file_question () in
    let* template = template [ text; file ] in
    let* ids = fresh_questionnaires template in
    let round name =
      all_at_once
        name
        (List.mapi
           (fun i id () ->
              let value = Printf.sprintf "%s %d" name i in
              Wide_service.Questionnaires.answer
                (wide_ctx ())
                ~required:`Listed
                id
                [ text.id, Text value; file.id, pdf value ])
           ids)
    in
    let* () = round "first files" in
    let* () = round "replaced files" in
    let* () = Wide_service.Maintenance.flush () in
    let* () = check_rows "two answers each" "ask_answers" (2 * writers) in
    let* () = check_ledger "every file committed or deleted" [] in
    Alcotest.(check int) "one file each" writers (List.length (Wide_storage.objects ()));
    Lwt_list.iter_s (fun id -> check_version "two changes" id 2) ids
  ;;

  (* The second create probes before the first commits, so the label is only
     taken by the time it inserts. MariaDB raises a duplicate-key error there,
     PostgreSQL skips the row; both must report the label as taken. *)
  let test_concurrent_template_label () =
    let inserted, signal_inserted = Lwt.wait () in
    let commit, release = Lwt.wait () in
    let first =
      D.Db_wide.transaction_ctx ~role:Setup.writer Setup.wide_label (fun tx ->
        let* created = Wide_service.Templates.create tx ~label:"Race" () in
        let (_ : Ask.Id.Template.t) = get "first" created in
        Lwt.wakeup_later signal_inserted ();
        commit)
    in
    let* () = inserted in
    let second = Wide_service.Templates.create (wide_ctx ()) ~label:"Race" () in
    (* Long enough for the second insert to wait for the first one's lock. *)
    let* () = Lwt_unix.sleep 0.2 in
    Lwt.wakeup_later release ();
    let* () = first in
    let* second = second in
    check_error
      "label taken"
      (Template_label_taken "Race")
      (Result.map (fun (_ : Ask.Id.Template.t) -> ()) second);
    check_rows "one template" "ask_templates" 1
  ;;

  (* Writers of one questionnaire take its lock in turn, each planning on
     what the previous one committed, so the last one's two answers are
     stored together. Any writer may be the last: the calls needn't return in
     commit order, since MariaDB can release the locks before it reports the
     commit. *)
  let test_concurrent_writers_of_one_questionnaire () =
    let first = text_question () in
    let second = text_question () in
    let* id = questionnaire [ first; second ] in
    let value i = Printf.sprintf "writer %d" i in
    let even i = i mod 2 = 0 in
    let* () =
      all_at_once
        "one questionnaire"
        (List.init writers (fun i () ->
           Wide_service.Questionnaires.answer_texts
             (wide_ctx ())
             ~required:`Listed
             id
             [ first.id, Some (value i)
             ; (second.id, if even i then Some (value i) else None)
             ]))
    in
    let* found = Service.Questionnaires.find (ctx ()) id in
    let stored = Option.bind found (Ask.Questionnaire.text first.id) in
    let last =
      match
        List.find_opt
          (fun i -> Option.equal String.equal stored (Some (value i)))
          (List.init writers Fun.id)
      with
      | Some last -> last
      | None ->
        Alcotest.failf
          "first: no writer's answer: %s"
          (Option.value stored ~default:"none")
    in
    let* () =
      check_answer
        "second: the same writer's"
        id
        second
        (if even last then Some (Text (value last)) else None)
    in
    let* () = check_rows "no duplicates" "ask_answers" (if even last then 2 else 1) in
    check_version "every call changed the first answer" id writers
  ;;

  (* {2 Stale reads}

     On MariaDB, a host's transaction that read before calling
     [answer_texts] has a read view from before ask's lock; ask must still
     plan against the committed answers. Under PostgreSQL's READ COMMITTED,
     each statement gets a fresh view, so nothing is stale. *)

  let in_host_transaction f = Db.transaction_ctx ~role:Setup.writer Setup.label f

  let test_answer_texts_after_a_stale_read () =
    let q = text_question () in
    let* id = questionnaire [ q ] in
    let* answered = answer id [ q.id, Text "old" ] in
    check_ok "old" answered;
    let* () =
      in_host_transaction (fun tx ->
        let* (_ : Ask.Questionnaire.t option) = Service.Questionnaires.find tx id in
        let* changed = answer id [ q.id, Text "new" ] in
        check_ok "new, on another connection" changed;
        let* seen = Service.Questionnaires.find tx id in
        let seen = Option.bind seen (fun seen -> Ask.Questionnaire.text q.id seen) in
        Alcotest.(check (option string))
          "what the host's transaction reads"
          (match D.kind with
           | Mariadb -> Some "old"
           | Postgresql -> Some "new")
          seen;
        let+ written =
          Service.Questionnaires.answer_texts tx ~required:`Listed id [ q.id, Some "old" ]
        in
        check_ok "old again" written)
    in
    let* () =
      check_answer "written, though the stale view held it" id q (Some (Text "old"))
    in
    check_version "three changes" id 3
  ;;

  let test_required_after_a_stale_read () =
    let q = text_question ~required:true () in
    let other = text_question () in
    let* id = questionnaire [ q; other ] in
    let* () =
      in_host_transaction (fun tx ->
        let* (_ : Ask.Questionnaire.t option) = Service.Questionnaires.find tx id in
        let* answered = answer id [ q.id, Text "answered meanwhile" ] in
        check_ok "the required question, on another connection" answered;
        let+ written =
          Service.Questionnaires.answer_texts
            tx
            ~required:`All
            id
            [ other.id, Some "other" ]
        in
        check_ok "the required question counts as answered" written)
    in
    check_answer "other" id other (Some (Text "other"))
  ;;

  let test_new_questionnaire_after_a_stale_read () =
    let q = text_question () in
    let* template = template [ q ] in
    let* earlier = instantiate template in
    let* id =
      in_host_transaction (fun tx ->
        let* (_ : Ask.Questionnaire.t option) = Service.Questionnaires.find tx earlier in
        let* id = instantiate template in
        let+ written =
          Service.Questionnaires.answer_texts tx ~required:`Listed id [ q.id, Some "x" ]
        in
        check_ok "found under the lock" written;
        id)
    in
    check_answer "written" id q (Some (Text "x"))
  ;;

  (* {2 Security} *)

  (* Answer texts and filenames may be personal data: when a write fails, a
     host's error reporter sees them redacted. A CHECK the owner adds makes
     the upsert fail. *)
  let test_redacted_text_in_failure () =
    let text = text_question () in
    let file = file_question () in
    let* id = questionnaire [ text; file ] in
    (* Checked by "Secret": digits could also occur in the random uuids among the
       parameters. *)
    let secret = "Secret answer 4711" in
    let secret_file = "Secret file 4711.pdf" in
    let add =
      Format.asprintf
        "ALTER TABLE ask_answers ADD CONSTRAINT ask_test_reject CHECK (COALESCE(text, \
         '') <> '%s' AND COALESCE(asset_filename, '') <> '%s')"
        secret
        secret_file
    in
    let* () = Db.exec (owner_ctx ()) (exec_sql add) () in
    Lwt.finalize
      (fun () ->
         let refused name input =
           Setup.clear_failures ();
           let* () =
             expect_exn name (fun () -> answer id [ input ]) (database_failure name)
           in
           match Setup.failures () with
           | [ failure ] ->
             let params = Option.value failure.params ~default:"" in
             Alcotest.(check bool)
               (name ^ ": redacted")
               true
               (contains ~sub:"#redacted#" params);
             Alcotest.(check bool)
               (name ^ ": no answer text")
               false
               (contains ~sub:"Secret" params);
             Alcotest.(check bool)
               (name ^ ": no answer text in the request")
               false
               (contains ~sub:"Secret" (Option.value failure.request ~default:""));
             Lwt.return_unit
           | failures ->
             Alcotest.failf "%s: %d failures reported" name (List.length failures)
         in
         let* () = refused "text" (text.id, Text secret) in
         let* () = refused "file" (file.id, pdf ~filename:secret_file "cv") in
         check_objects "the refused file is deleted again" [];
         check_rows "nothing written" "ask_answers" 0)
      (fun () ->
         Db.exec
           (owner_ctx ())
           (exec_sql "ALTER TABLE ask_answers DROP CONSTRAINT ask_test_reject")
           ())
  ;;

  (* {2 Running} *)

  let reset () =
    Storage.reset ();
    Single_storage.reset ();
    Wide_storage.reset ();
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
    [ ( "schema"
      , [ case "migrate twice is a no-op" test_migrate_twice_is_a_no_op
        ; case "columns shared by both dialects" test_columns_shared_by_both_dialects
        ; case "roles connect as their users" test_roles_connect_as_their_users
        ; case "label uniqueness parity" test_label_uniqueness_parity
        ; case "cross-template answer refused" test_cross_template_answer_refused
        ; case "text xor file" test_text_xor_file
        ; case "question type check" test_type_check
        ; case "create table twice fails" test_create_table_twice_fails
        ] )
    ; ( "service"
      , [ case "round trip of every kind" test_round_trip_every_kind
        ; case "nullable question columns" test_nullable_question_columns
        ; case "legacy empty option ignored" test_legacy_empty_option_ignored
        ; case "text answer NULL is unanswered" test_text_answer_null_is_unanswered
        ; case "find_many" test_find_many
        ; case "statement counts" test_statement_counts
        ; case "answer twice, one row" test_answer_twice_one_row
        ; case "concurrent answers, one row" test_answer_concurrent_one_row
        ; case "answer on a pool of one" test_answer_pool_size_1
        ; case "answer by id" test_answer_by_id
        ; case "mixed text and file" test_mixed_text_and_file
        ; case "required `All reports files" test_required_all_reports_files
        ; case "add the same question twice" test_add_same_question_twice
        ; case "set required" test_set_required
        ; case "blank keeps the stored answer" test_blank_keeps_the_stored_answer
        ; case "clear" test_clear
        ; case "unchanged keeps updated" test_unchanged_keeps_updated
        ; case "text for a file: wrong kind" test_text_for_file_wrong_kind
        ; case "forged overlay ignored" test_forged_overlay_ignored
        ; case "clear a foreign question: unknown" test_clear_foreign_question_unknown
        ; case "error paths leave no rows" test_error_paths_leave_no_rows
        ] )
    ; ( "atomicity"
      , [ case "upload fails: database untouched" test_upload_fails_db_untouched
        ; case "database fails: new file deleted" test_db_fails_new_file_deleted
        ; case "lost commit reply keeps the files" test_lost_commit_reply_keeps_files
        ; case "failure midway rolls back" test_answer_failure_midway_rolls_back
        ; case
            "replace keeps the old file until the commit"
            test_replace_keeps_old_until_commit
        ; case "release failure swept" test_release_failure_swept
        ; case "crash before the commit swept" test_crash_before_commit_swept
        ; case "sweeper wins: conflict" test_sweeper_wins_conflict
        ; case "swept before stored" test_swept_before_stored
        ; case "failed discard keeps the error" test_failed_discard_keeps_the_error
        ; case "sweep passes undeletable files" test_sweep_passes_undeletable_files
        ; case
            "delete in a rolled back transaction"
            test_delete_in_rolled_back_transaction
        ; case "delete in a committed transaction" test_delete_in_committed_transaction
        ; case
            "answer_texts clears a file after the commit"
            test_answer_texts_clears_after_commit
        ] )
    ; ( "concurrency"
      , [ case
            "texts on distinct questionnaires"
            test_concurrent_texts_on_distinct_questionnaires
        ; case
            "files on distinct questionnaires"
            test_concurrent_files_on_distinct_questionnaires
        ; case "template label" test_concurrent_template_label
        ; case "writers of one questionnaire" test_concurrent_writers_of_one_questionnaire
        ; case "answer_texts after a stale read" test_answer_texts_after_a_stale_read
        ; case "required after a stale read" test_required_after_a_stale_read
        ; case
            "new questionnaire after a stale read"
            test_new_questionnaire_after_a_stale_read
        ] )
    ; "security", [ case "redacted text in a failure" test_redacted_text_in_failure ]
    ]
    (* In the same run: one process at a time uses the test database. *)
    @ Integrator.tests
  ;;

  let run name =
    Env.setup_logs ();
    Lwt_main.run
      (D.Db.Pool.initialize ();
       D.Db_single.Pool.initialize ();
       D.Db_wide.Pool.initialize ();
       let* kind = Setup_db.kind () in
       let* () =
         match kind, D.kind with
         | Mariadb, Mariadb | Postgresql, Postgresql -> Setup_db.run ()
         | Mariadb, Postgresql | Postgresql, Mariadb ->
           Alcotest.failf "%s_URL points at a database of another dialect" D.env
       in
       Alcotest_lwt.run name tests)
  ;;
end
