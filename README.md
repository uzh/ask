# ask

Questionnaires for OCaml applications: templates of typed questions, the answers to them and uploaded files, stored in MariaDB or PostgreSQL through [veins](https://github.com/uzh/veins).

## Overview

- **ask** stores templates, their questions, questionnaires (one person's answers to a template) and uploaded files, and validates every answer against its question.
- **ask-integrator** links labelled questionnaires to a *member*, such as a user's uuid, through a *handler*: one per member and member label. A questionnaire belongs to at most one handler.

The host owns the infrastructure: its veins pools run every statement as the role of the context it passes in (ask needs row grants only), it registers and runs ask's migrations, and it passes a file store (`Ask.Storage.S`). Questions are text (with an optional regex), country, select, yes/no, date, year or file. Operations return `result` values with typed errors (`Ask.Error.t`, `Ask_integrator.Error.t`) and raise no exception of their own. The `.mli` files are the API reference (`make doc`).

Ids are typed but not capabilities (they come from a non-cryptographic generator): check that a client may act on an id it sent, see [Serving files](#serving-files).

ask is tested on MariaDB 10.6 and PostgreSQL 18 and 19. On PostgreSQL it assumes the default isolation level, `READ COMMITTED`.

## Installation

veins is not on opam-repository yet. ask's opam file pins it (`pin-depends`), so pinning ask pins veins too:

```sh
opam pin add ask git+https://github.com/uzh/ask.git#0.3.0
opam pin add ask-integrator git+https://github.com/uzh/ask.git#0.3.0
```

Add the veins driver of your database, `veins.mariadb` or `veins.postgresql` (installed with `caqti-driver-mariadb` or `caqti-driver-postgresql`):

```dune
(executable
 (name app)
 (libraries ask ask-integrator veins veins.mariadb lwt))
```

## Wiring

The OCaml code in this README is compiled by `dune test`, see [Keeping this README in sync](#keeping-this-readme-in-sync). Apply `Ask.Make` to the host's pools and file store, then `Ask_integrator.Make` to the result, so both run on the same pools. Call `start ()` before anything else: until then every statement fails with `Database not registered`.

```ocaml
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
```

The file store's contract:

- `upload ~id ~filename ~size ~mime ~base64` stores a file ask validated. `id` is new; `size`, `mime` and `filename` are ask's (decoded size, sniffed type, sanitised name). If it raises, ask deletes what it stored in that call, writes nothing and re-raises.
- `delete id` must succeed for a missing file: ask may delete an id more than once (compensation, after a commit, the sweeper).
- ask calls neither while it holds a connection, so a store on the same pools can't make it wait for itself.

With sihl-storage, `upload` calls `upload_base64` with `id = Ask.Id.Storage.to_string id`, and `delete` catches `Sihl_storage.Exception`, which sihl raises for a missing file.

Define templates once, at startup or in a seed. `Templates.add_question` checks the definition (`Ask.Question.check`) and refuses a question id that is already stored. Each operation is atomic; to make several all or nothing, run them in one transaction that rolls back on `Error`:

```ocaml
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
```

## Migrations

Neither library registers its migrations: the host registers `Ask.Migration.all`, then `Ask_integrator.Migration.all`, and runs them with its own after `start ()`:

```ocaml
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
```

- **Order.** The integrator's tables refer to ask's, so ask's run first; their `written_at` (2026-12-11T12:00:00Z, the integrator's a minute later) keeps that order. `Ask_integrator.Migration.shift_written_at` moves both together.
- **Out of order.** veins' default set refuses a migration older than one it applied. A host with newer migrations registers `migrations_after_mine ()` instead, or allows the two namespaces once with `~allow_out_of_order`.
- **Stable ids.** The namespaces are `ask_202612111200` and `ask_integrator_202612111201`, and the step ids derive from them. Released steps never change; later schema changes are appended.
- **Tables** start with `ask_` and are created without `IF NOT EXISTS`, so an existing table fails the step. `Ask.Migration.tables` and `Ask_integrator.Migration.tables` list them children first, for test cleaners that `DELETE` their rows (`TRUNCATE` needs more than row grants); clean the integrator's first.
- **Rights.** The migrations need DDL rights; the application needs only `SELECT`, `INSERT`, `UPDATE` and `DELETE`.

## Contexts and transactions

Every operation takes a veins context whose role grants `` `Read `` (and `` `Write `` to write): a label context (`Db.label_ctx`, a connection per statement), a connection context, or a transaction context, which joins the host's transaction.

- **Pass a label context to `Questionnaires.answer` and `Maintenance.sweep`.** They call the file store and commit on their own. Their type refuses a transaction, and a connection held around them could make a store on a pool of one wait forever.
- **`answer_texts` and `Questionnaires.delete`** delete the files they remove right away, or, in a transaction, once it has committed (and not at all if it rolls back).
- **Call the integrator before the host's first read in a transaction.** Its writes lock before they probe. After an earlier read, on MariaDB (`REPEATABLE READ`) or on PostgreSQL above `READ COMMITTED`, the probes see a stale snapshot, and a conflict raises veins' unique-violation error instead of a typed error ([ask-integrator/service.mli](ask-integrator/service.mli) lists the cases). `answer_texts` may follow host reads: the questionnaire's `version` shows a stale snapshot, and it reads again.

```ocaml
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
```

How `answer` treats its inputs:

- `Ask.Answer_input.Text s` answers with `s`. A blank `s` (white space only, U+00A0 and U+3000 included) changes nothing: a required question without an answer reports `Required`, any other keeps its answer. `Clear` removes an answer and deletes its file.
- Text must be valid UTF-8 without U+0000, which PostgreSQL can't store; otherwise it is `Invalid_encoding`.
- A text question's regex matches the whole answer, per character: `.{1,3}` accepts `äöü`. Class ranges need ASCII endpoints (`[a-z]`, not `[à-ÿ]`), a regex names at most 61 distinct non-ASCII characters, and `\w` and `[[:alpha:]]` count every non-ASCII character as a letter. `Ask.Question.check` reports other regexes as `Invalid_regex`.
- `File { filename; base64 }` uploads a file; ask decodes it and measures its size and type itself.
- `~required` says which questions the call doesn't list must be answered afterwards: none (`` `Listed ``), the required ones except files (`` `Except_files ``) or every required one (`` `All ``).
- Every problem is reported at once, and nothing is written when there is one. Every `Error` is decided before the first write, so it leaves nothing behind, also in the host's transaction; to undo earlier operations of that transaction, use `in_transaction` above.

A handler holds its member's id, not the host's model: members live in the host's tables, which the integrator doesn't read. Where the host needs both, it pairs them:

```ocaml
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
```

For a list of users, `Handlers.find_by_members` finds the handlers in one statement per 64 members; match them to the users by `handler.member`.

## The sweeper

ask stores a file before the transaction that saves its answer, and deletes a replaced or removed file after the commit. Both are recorded in `ask_storage_ledger`, so until a file is deleted, an answer refers to it or the ledger lists it. `Maintenance.sweep` deletes the files of uploads that never committed (older than `grace`, 1 hour by default, on the database clock) and of deletes that failed, at most `limit` (1000 by default) per call:

```ocaml
(* Hourly, on a label context. *)
let sweep () = Ask_service.Maintenance.sweep (Db.label_ctx ~role:app main) ()

(* At shutdown: waits for the file deletes running in the background. *)
let shutdown () = Ask_service.Maintenance.flush ()
```

Run it hourly. It is idempotent, safe on several instances at once, and not needed for correctness: without it, such files stay listed in the ledger. `grace` must exceed the longest upload; otherwise `answer` returns `Conflict` and the client retries. `Maintenance.flush` waits for the background deletes: call it at shutdown and in tests.

## Serving files

ask doesn't read files back: the host serves them from its store by `file.storage_id`. Before that, `Questionnaires.find_file` tells which questionnaire and question a file belongs to, and `Handlers.find_by_questionnaire` (or `Ask_integrator.Handler.has_questionnaire`) who owns that questionnaire.

```ocaml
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
```

Send `Content-Disposition: attachment` and `X-Content-Type-Options: nosniff`; the stored `mime` was sniffed from the content, and the filename is sanitised (`Ask.Sanitize.filename`: no path, controls or quotes, an extension matching the type, at most 255 code points). Files arrive as base64 in memory: cap the request body size above the largest `max_file_size_mb`.

## Error handling

- **Domain errors** are `Error` values naming the ids involved. The integrator wraps ask's as `Ask_integrator.Error.Ask`.
- **`Invalid_answers`** lists every problem as `(question id, Ask.Error.Answer.t)`. `Ask.Error.Answer.message` gives an English text without ids or answer data. `Ask.Questionnaire.with_submitted` shows a rejected form again as filled in; `Ask.Questionnaire.validate` checks inputs without writing.
- **`Conflict`**: the sweeper claimed an upload that was still running. Retry.
- **Database failures** pass through as `Veins.Error.Failed` and `Veins.Error.Exn`; `Db.is_connection_error` tells an outage from a failed statement. Conflicts are found by probes before any write, so they don't abort the host's transaction. Races on keys the caller chose can still raise a unique violation; [ask/service.mli](ask/service.mli) and [ask-integrator/service.mli](ask-integrator/service.mli) list them.
- **File store failures** pass through after ask has deleted the files it stored in that call.

```ocaml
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
```

## Development

### Devcontainer

`.devcontainer/` runs, with Docker or rootless Podman, the development container (Debian 13, OCaml 5.5.2, opam 2.6, hadolint, the GitButler CLI `but`), MariaDB 10.6 and PostgreSQL 18.

1. Copy `.devcontainer/.env.example` to `.devcontainer/.env` and fill it in: git identity, a fine-grained GitHub token for this repository, and `DEV_USERNS` for rootless Podman. Never commit `.env`.
2. Open the folder in the devcontainer. `postCreate.sh` installs the dependencies and dev tools, and aliases `make` to `.devcontainer/Makefile`, which sets the database URLs.

The init scripts `.devcontainer/init-*/01.sql` create the test database `ask_test` and the users `ask_reader` (`SELECT`), `ask_writer` (row grants) and `ask_migrator` (all rights). They run once per database volume: remove the volume after changing them.

### Building and testing

`make help` lists the targets: `build`, `test`, `test-unit` (no database), `test-mariadb`, `test-postgres`, `format`, `doc`, `deps` and more. The `.opam` files are generated from `dune-project`. Outside the devcontainer, set the database URLs yourself:

| Variable | Meaning |
| --- | --- |
| `MARIADB_URL`, `POSTGRES_URL` | The owner's URL of the test database. A suite skips when its URL is unset. |
| `MARIADB_WRITER_URL`, `POSTGRES_WRITER_URL` | The user every test runs as; unset, the owner. |
| `MARIADB_MIGRATOR_URL`, `POSTGRES_MIGRATOR_URL` | The user that runs the migrations; unset, the owner. |
| `MARIADB_READER_URL`, `POSTGRES_READER_URL` | A read-only user (devcontainer and CI); the suites don't use it yet. |
| `ASK_REQUIRE_DATABASES` | `1` (as in CI): a missing URL, writer URL or migrator URL fails the suite instead of skipping it. |

**The test setup drops every table of the database the URLs name.** Point them at a database used only for tests, such as `ask_test`.

### Keeping this README in sync

Every `ocaml` block of this README is a region of [`test/unit/readme_example.ml`](test/unit/readme_example.ml) between `(* README begin *)` and `(* README end *)`, in order. `make test-unit` fails when they differ: change the example, run `make format test-unit`, then `dune promote`.

## License

MIT, see [LICENSE](LICENSE).
