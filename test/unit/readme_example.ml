(* The code of README.md. Every block between a "README begin" and a "README end"
   comment is a code block of the README, in the same order and verbatim, so
   the README can't call a function that doesn't exist. The tests at the end
   run the parts that need no database; the rest is checked by compiling it. *)

(* README begin *)
open Lwt.Syntax

(* The host's pools. A real host uses Veins_mariadb.Pools.Make or
   Veins_postgresql.Pools.Make, whose drivers also detect lost connections. *)
module Db = Veins.Pools.Make (struct
    let database () =
      Veins.Database.create
        (Veins.Label.create "main")
        (Veins.Url.create (Sys.getenv "DATABASE_URL"))
    ;;

    let database_pool_size = 10
    let expected_databases = 1

    module Driver = Veins.Driver.Generic
  end)

let main = Veins.Label.create "main"

(* Once at startup, before [migrate] or any operation. *)
let start () = Db.Pool.initialize ()

(* ask's statements need [`Read] and [`Write] (Ask.Needs). *)
let app : [ `Read | `Write ] Veins.Role.t = Veins.Role.v "app"

(* An in-memory file store; a real one writes to disk or an object store. *)
module Files : sig
  include Ask.Storage.S

  (** The content of a stored file, in base64. *)
  val find : Ask.Id.Storage.t -> string option
end = struct
  let files : (string, string) Hashtbl.t = Hashtbl.create 16

  let upload ~id ~filename:_ ~size:_ ~mime:_ ~base64 =
    Hashtbl.replace files (Ask.Id.Storage.to_string id) base64;
    Lwt.return_unit
  ;;

  (* ask may delete a missing file: don't fail. *)
  let delete id =
    Hashtbl.remove files (Ask.Id.Storage.to_string id);
    Lwt.return_unit
  ;;

  let find id = Hashtbl.find_opt files (Ask.Id.Storage.to_string id)
end

module Ask_service = Ask.Make (Db) (Files)
module Handlers = Ask_integrator.Make (Ask_service)
(* README end *)

(* README begin *)
(* Fixed ids, so the host's code can refer to them. *)
let personal_details =
  Ask.Id.Template.of_string_exn "e7f20021-9bdb-4759-b165-715a39f04954"
;;

let firstname = Ask.Id.Question.of_string_exn "8480cf52-042e-4258-8c70-f2baa11a086a"
let lastname = Ask.Id.Question.of_string_exn "3d7f12e9-8f69-45b6-b2eb-fe6f9651dd01"
let country = Ask.Id.Question.of_string_exn "9e275012-8a73-4998-8e07-e328168e71bb"
let cv = Ask.Id.Question.of_string_exn "c5514e5c-22b7-4b54-8260-88f94a36f712"

let questions =
  Ask.Question.
    [ 0, make ~id:firstname ~required:true ~text:"First name" (Kind.create_text ())
    ; 1, make ~id:lastname ~required:true ~text:"Last name" (Kind.create_text ())
    ; ( 2
      , make
          ~id:country
          ~text:"Country of residence"
          (Kind.create_country ~allow_other:true ()) )
    ; ( 3
      , make
          ~id:cv
          ~text:"Your CV"
          (Kind.create_file ~mime_types:[ "application/pdf" ] ~max_file_size_mb:5) )
    ]
;;

(* veins commits when the function returns, even with an [Error]; this rolls
   back on [Error] instead. *)
let in_transaction (type error) f : (_, error) result Lwt.t =
  let module Abort = struct
    exception Abort of error
  end
  in
  Lwt.catch
    (fun () ->
       Db.transaction_ctx ~role:app main (fun ctx ->
         let* result = f ctx in
         match result with
         | Ok value -> Lwt.return_ok value
         | Error error -> Lwt.fail (Abort.Abort error)))
    (function
      | Abort.Abort error -> Lwt.return_error error
      | exn -> Lwt.reraise exn)
;;

(* The template and its questions, all or nothing. *)
let create_personal_details () =
  in_transaction (fun ctx ->
    let open Lwt_result.Syntax in
    let* template =
      Ask_service.Templates.create ctx ~id:personal_details ~label:"Personal details" ()
    in
    Lwt_list.fold_left_s
      (fun result (order, question) ->
         match result with
         | Error _ -> Lwt.return result
         | Ok () -> Ask_service.Templates.add_question ctx ~template ~order question)
      (Ok ())
      questions)
;;

(* README end *)

(* README begin *)
(* The integrator's tables refer to ask's, so ask's come first. *)
let () =
  List.iter Veins.Migration.register (Ask.Migration.all @ Ask_integrator.Migration.all)
;;

module Migrations = Veins.Migration.App.Make (Db)

let migrate () = Migrations.migrate main

(* For a host that refuses migrations older than its newest: both packages'
   migrations, moved after it. Register these instead. *)
let migrations_after_mine () =
  Ask_integrator.Migration.shift_written_at
    (Veins.Migration.ptime_of_string "2027-01-01T00:00:00Z")
;;

(* README end *)

(* README begin *)
let member_label = "user"

(* The user's questionnaire, created on the first call (once, also under
   concurrent calls). *)
let personal_details_of ctx user =
  let open Lwt_result.Syntax in
  let* handler =
    Handlers.find_or_create
      ctx
      ~member:user
      ~member_label
      ~templates:[ "personal_details", personal_details ]
  in
  match Ask_integrator.Handler.questionnaire "personal_details" handler with
  | Some questionnaire -> Lwt.return_ok questionnaire
  | None -> Lwt.return_error (Ask_integrator.Error.Label_not_found "personal_details")
;;

(* A form POST. [`Except_files] reports required non-file questions that are
   still unanswered. *)
let save_form user inputs =
  let open Lwt_result.Syntax in
  (* A label context: [answer] calls the file store. *)
  let ctx = Db.label_ctx ~role:app main in
  let* questionnaire = personal_details_of ctx user in
  Ask_service.Questionnaires.answer ctx ~required:`Except_files questionnaire inputs
  |> Lwt_result.map_error (fun error -> Ask_integrator.Error.Ask error)
;;

(* Text answers can join the host's transaction. *)
let create_user user ~first ~last =
  in_transaction (fun ctx ->
    let open Lwt_result.Syntax in
    (* The integrator before the host's first read. *)
    let* questionnaire = personal_details_of ctx user in
    (* The host's INSERT INTO users runs on [ctx] here. *)
    Ask_service.Questionnaires.answer_texts
      ctx
      ~required:`Listed
      questionnaire
      [ firstname, Some first; lastname, Some last ]
    |> Lwt_result.map_error (fun error -> Ask_integrator.Error.Ask error))
;;

(* README end *)

(* README begin *)
(* The host's own model. *)
module User = struct
  type t =
    { id : Ask_integrator.Id.Member.t
    ; name : string
    }
end

(* The user with their handler, if they have one. *)
let with_handler ctx (user : User.t) =
  let+ handler = Handlers.find_by_member ctx user.id ~member_label in
  Option.map (fun handler -> user, handler) handler
;;

(* README end *)

(* README begin *)
(* Hourly, on a label context. *)
let sweep () = Ask_service.Maintenance.sweep (Db.label_ctx ~role:app main) ()

(* At shutdown: waits for the file deletes running in the background. *)
let shutdown () = Ask_service.Maintenance.flush ()
(* README end *)

(* README begin *)
(* RFC 5987: a sanitised filename may hold any character but quotes and
   control characters. *)
let percent_encode s =
  let buffer = Buffer.create (String.length s) in
  String.iter
    (function
      | ('A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '.' | '_' | '~') as c ->
        Buffer.add_char buffer c
      | c -> Buffer.add_string buffer (Printf.sprintf "%%%02X" (Char.code c)))
    s;
  Buffer.contents buffer
;;

let headers (file : Ask.Answer.File.t) =
  [ "Content-Type", Option.value file.mime ~default:"application/octet-stream"
  ; "Content-Disposition", "attachment; filename*=UTF-8''" ^ percent_encode file.filename
  ; "X-Content-Type-Options", "nosniff"
  ]
;;

(* A download route. Ids from clients are not capabilities: check the owner. *)
let download user storage_id =
  let ctx = Db.label_ctx ~role:app main in
  let* owner = Ask_service.Questionnaires.find_file ctx storage_id in
  match owner with
  | None -> Lwt.return_none
  | Some { questionnaire; file; question = _ } ->
    let* handler = Handlers.find_by_questionnaire ctx questionnaire in
    (match handler with
     | Some handler when Ask_integrator.Id.Member.equal handler.member user ->
       Lwt.return
         (Option.map (fun base64 -> headers file, base64) (Files.find file.storage_id))
     | Some _ | None -> Lwt.return_none)
;;

(* README end *)

(* README begin *)
(* What a form handler does with the outcome of [save_form]. *)
let respond = function
  | Ok () -> `Saved
  | Error (Ask_integrator.Error.Ask (Ask.Error.Invalid_answers errors)) -> `Invalid errors
  | Error (Ask_integrator.Error.Ask Ask.Error.Conflict) -> `Retry
  (* [show] names ids: log it, don't show it to the user. *)
  | Error error -> `Failed (Ask_integrator.Error.show error)
;;

(* The message next to a question of a rejected form. *)
let message errors question =
  List.find_map
    (fun (id, error) ->
       if Ask.Id.Question.equal id question
       then Some (Ask.Error.Answer.message error)
       else None)
    errors
;;

(* README end *)

(* The operations that need a database are compiled, not run. *)
let compiled () =
  let (_ : unit -> unit) = start in
  let (_ : unit -> _) = create_personal_details in
  let (_ : unit -> _) = migrate in
  let (_ : _ -> _ -> _) = save_form in
  let (_ : _ -> first:_ -> last:_ -> _) = create_user in
  let (_ : _ -> User.t -> _) = with_handler in
  let (_ : User.t -> string) = fun user -> user.name in
  let (_ : unit -> _) = sweep in
  let (_ : unit -> _) = shutdown in
  let (_ : _ -> _ -> _) = download in
  ()
;;

let questions_are_valid () =
  List.iter
    (fun (_, question) ->
       Alcotest.(check bool)
         (Ask.Question.display_label question)
         true
         (Result.is_ok (Ask.Question.check question)))
    questions
;;

let namespaces migrations =
  List.map
    (fun (migration : Veins.Migration.t) ->
       Veins.Migration.Namespace.value migration.namespace)
    (Veins.Migration.order migrations)
;;

let migrations_in_order () =
  let expected = [ Ask.Migration.namespace; Ask_integrator.Migration.namespace ] in
  Alcotest.(check (list string))
    "registered"
    expected
    (namespaces (Ask.Migration.all @ Ask_integrator.Migration.all));
  Alcotest.(check (list string)) "moved" expected (namespaces (migrations_after_mine ()))
;;

(* The questionnaire as [Questionnaires.find] would return it before any
   answer, so the form rules run without a database. *)
let empty_questionnaire () =
  Ask.Questionnaire.create
    ~id:(Ask.Id.Questionnaire.create ())
    (Ask.Template.create ~id:personal_details ~label:"Personal details" questions)
    []
;;

let blank_form_rejected () =
  let inputs = [ firstname, Ask.Answer_input.Text "  "; country, Text "Atlantis" ] in
  let outcome =
    Ask.Questionnaire.validate ~required:`Except_files (empty_questionnaire ()) inputs
    |> Result.map_error (fun error -> Ask_integrator.Error.Ask error)
  in
  match respond outcome with
  | `Invalid errors ->
    Alcotest.(check (option string))
      "first name"
      (Some "Required")
      (message errors firstname);
    Alcotest.(check (option string))
      "last name"
      (Some "Required")
      (message errors lastname);
    Alcotest.(check (option string))
      "country"
      (Some "Invalid value provided")
      (message errors country);
    Alcotest.(check (option string)) "cv" None (message errors cv)
  | `Saved | `Retry | `Failed _ -> Alcotest.fail "expected Invalid"
;;

let other_country_accepted () =
  let inputs =
    [ firstname, Ask.Answer_input.Text "Ada"
    ; lastname, Text "Lovelace"
    ; country, Text Ask.Country.other
    ]
  in
  Alcotest.(check bool)
    "valid"
    true
    (Result.is_ok
       (Ask.Questionnaire.validate
          ~required:`Except_files
          (empty_questionnaire ())
          inputs))
;;

let download_headers () =
  let file : Ask.Answer.File.t =
    { storage_id = Ask.Id.Storage.create ()
    ; filename = "Lebenslauf Zürich.pdf"
    ; size = Some 1234
    ; mime = Some "application/pdf"
    }
  in
  Alcotest.(check (list (pair string string)))
    "headers"
    [ "Content-Type", "application/pdf"
    ; "Content-Disposition", "attachment; filename*=UTF-8''Lebenslauf%20Z%C3%BCrich.pdf"
    ; "X-Content-Type-Options", "nosniff"
    ]
    (headers file)
;;

let files_delete_twice () =
  let id = Ask.Id.Storage.create () in
  let resolved promise = Lwt.state promise = Lwt.Return () in
  Alcotest.(check bool)
    "upload"
    true
    (resolved
       (Files.upload ~id ~filename:"a.pdf" ~size:1 ~mime:"application/pdf" ~base64:"YQ=="));
  Alcotest.(check (option string)) "stored" (Some "YQ==") (Files.find id);
  Alcotest.(check bool) "delete" true (resolved (Files.delete id));
  Alcotest.(check bool) "delete again" true (resolved (Files.delete id));
  Alcotest.(check (option string)) "gone" None (Files.find id)
;;

let () =
  Alcotest.run
    "readme_example"
    [ ( "readme"
      , [ Alcotest.test_case "compiles" `Quick compiled
        ; Alcotest.test_case "questions_are_valid" `Quick questions_are_valid
        ; Alcotest.test_case "migrations_in_order" `Quick migrations_in_order
        ; Alcotest.test_case "blank_form_rejected" `Quick blank_form_rejected
        ; Alcotest.test_case "other_country_accepted" `Quick other_country_accepted
        ; Alcotest.test_case "download_headers" `Quick download_headers
        ; Alcotest.test_case "files_delete_twice" `Quick files_delete_twice
        ] )
    ]
;;
