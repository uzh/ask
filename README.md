# ask

Questionnaires for OCaml applications: templates of typed questions, answers
to them and uploaded files, stored in MariaDB or PostgreSQL through
[veins](https://github.com/uzh/veins).

## Overview

The repository holds two opam packages:

- **ask** (library `ask`) stores templates, their questions, questionnaires
  (one person's answers to a template) and the files uploaded as answers. It
  validates every answer against the question's definition.
- **ask-integrator** (library `ask-integrator`) links labelled questionnaires
  to a *member*, such as a user's uuid, through a *handler*. A member has one
  handler per member label, and a questionnaire belongs to at most one handler.

The host owns the infrastructure, and ask only uses it:

- **Pools and roles.** The host's veins pools run every statement, as the role
  of the context the host passes in. ask needs row grants only (`SELECT`,
  `INSERT`, `UPDATE`, `DELETE`).
- **Migrations.** ask's schema comes as `Veins.Migration.t` values. The host
  registers them next to its own and runs them.
- **File storage.** ask stores no file itself. The host passes a module of
  type `Ask.Storage.S`, and ask calls it to store and delete files.

Questions are text (with an optional regex), country, select, yes/no, date,
year or file questions. Domain outcomes are `result` values with typed errors
(`Ask.Error.t`, `Ask_integrator.Error.t`), and neither library raises an
exception of its own.

Ids are typed (`Ask.Id.Template.t`, `Ask.Id.Questionnaire.t`, …) but they are
not capabilities: they come from a non-cryptographic generator. Check that a
client may act on a questionnaire or a file before using an id it sent (see
[Serving files](#serving-files)).

ask is tested on MariaDB 10.6 and PostgreSQL 18 and 19. On PostgreSQL it
assumes the default isolation level, `READ COMMITTED`.

## Installation

veins is not on opam-repository yet. ask's opam file pins it (`pin-depends`), so
pinning ask pins veins too:

```sh
opam pin add ask git+https://github.com/uzh/ask.git#0.3.0
opam pin add ask-integrator git+https://github.com/uzh/ask.git#0.3.0
```

Then name the libraries in dune, with the veins driver library of your
database (`veins.mariadb` or `veins.postgresql`, which veins installs when
`caqti-driver-mariadb` or `caqti-driver-postgresql` is installed):

```dune
(executable
 (name app)
 (libraries ask ask-integrator veins veins.mariadb lwt))
```

## Wiring

The code in this README is copied from
[`test/unit/readme_example.ml`](test/unit/readme_example.ml), which is
compiled and partly run by `dune test`.

Apply `Ask.Make` to the host's pools and file store, then
`Ask_integrator.Make` to the result, so that the integrator always runs on the
same pools as ask. The host calls `start ()` (`Db.Pool.initialize`) once at
startup, before `migrate` or any operation: until the database is registered,
every statement fails with `Database not registered`.

```ocaml
open Lwt.Syntax

(* The host's pools. The generic driver keeps this example free of a database
   driver. A host takes Veins_mariadb.Pools.Make or Veins_postgresql.Pools.Make
   instead, whose driver also recognises lost connections. *)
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

(* Registers the database with the pools. The host calls it once at startup,
   before [migrate] or any operation: until then, every statement fails with
   "Database not registered". *)
let start () = Db.Pool.initialize ()

(* ask's statements need [`Read] and [`Write] (Ask.Needs), so a role of this
   type may run every operation. *)
let app : [ `Read | `Write ] Veins.Role.t = Veins.Role.v "app"

(* The host's file store. This one keeps the files in memory; a real one writes
   them to disk or to an object store. *)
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

  (* ask may delete a file twice, or one that was never stored, so this must
     not fail when the file is missing. *)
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

- `upload ~id ~filename ~size ~mime ~base64` stores a file that ask validated.
  ask created `id` and never reuses it. `size` is the decoded size, `mime` the
  type ask sniffed from the content and `filename` the sanitised name. If it
  raises, ask deletes the files it stored so far, writes nothing and re-raises.
- `delete id` must succeed when the file doesn't exist, because ask may call
  it more than once for the same id: to compensate, after a commit, and from
  the sweeper.
- ask calls neither while it holds a database connection, so a store that
  uses the same pools can't make ask wait for itself.

For sihl-storage, `upload` calls `upload_base64` with a `Sihl_storage.file`
whose `id` is `Ask.Id.Storage.to_string id`. `delete` must catch
`Sihl_storage.Exception`, which sihl raises for a missing file.

A host defines its templates once, for example at startup or in a seed. A
template's questions are added one by one: `Templates.add_question` checks the
definition (`Ask.Question.check`) and refuses a question id that is already
stored. Every operation is atomic on its own. To keep several of them all or
nothing, run them in one transaction and raise to roll it back:

```ocaml
(* Fixed ids, so that the host's code can name the template and its
   questions. *)
let personal_details =
  Ask.Id.Template.of_string_exn "e7f20021-9bdb-4759-b165-715a39f04954"
;;

let firstname = Ask.Id.Question.of_string_exn "8480cf52-042e-4258-8c70-f2baa11a086a"
let lastname = Ask.Id.Question.of_string_exn "3d7f12e9-8f69-45b6-b2eb-fe6f9651dd01"
let country = Ask.Id.Question.of_string_exn "9e275012-8a73-4998-8e07-e328168e71bb"
let cv = Ask.Id.Question.of_string_exn "c5514e5c-22b7-4b54-8260-88f94a36f712"

let questions =
  Ask.Question.
    [ 0, make ~id:firstname ~required:true ~text:"First name" (text_kind ())
    ; 1, make ~id:lastname ~required:true ~text:"Last name" (text_kind ())
    ; 2, make ~id:country ~text:"Country of residence" (Country { allow_other = true })
    ; ( 3
      , make
          ~id:cv
          ~text:"Your CV"
          (File { mime_types = [ "application/pdf" ]; max_file_size_mb = 5 }) )
    ]
;;

(* veins commits a transaction whose function returns, also with an [Error],
   and rolls it back when the function raises. [in_transaction] turns an
   [Error] into an exception inside the transaction and back into an [Error]
   outside, so the transaction keeps all of its writes or none. *)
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

ask's schema is `Ask.Migration.all`, and the integrator's is
`Ask_integrator.Migration.all`. Neither library registers them: the host
registers both, and runs them with its other migrations, after `start ()`:

```ocaml
(* ask never registers its migrations: the host registers them next to its
   own. The integrator's tables refer to ask's, so ask's come first. *)
let () =
  List.iter Veins.Migration.register (Ask.Migration.all @ Ask_integrator.Migration.all)
;;

module Migrations = Veins.Migration.App.Make (Db)

let migrate () = Migrations.migrate main

(* For a host whose migration set refuses migrations written before those it
   applied: both packages' migrations, moved after the host's newest one and
   still in their order. Register these instead of the ones above. *)
let migrations_after_mine () =
  Ask_integrator.Migration.shift_written_at
    (Veins.Migration.ptime_of_string "2027-01-01T00:00:00Z")
;;
```

- **Order.** The integrator's tables refer to ask's, so ask's migrations must
  run first. Their `written_at` values (2026-12-11T12:00:00Z for ask, a minute
  later for the integrator) keep that order. A host may move `written_at`, but
  must keep ask's at or before the integrator's:
  `Ask_integrator.Migration.shift_written_at` moves both together.
- **Out of order.** veins' default set refuses a migration written before one
  it has applied already. A host whose newest applied migration is younger than
  ask's either registers `migrations_after_mine ()` instead, or allows the two
  namespaces once with `~allow_out_of_order`.
- **Namespaces.** The namespaces are `ask_202612111200` and
  `ask_integrator_202612111201`. The step ids derive from them, so they never
  change. A schema change in a later release is a new migration appended to
  `all`; released migrations never change.
- **Tables.** Every table name starts with `ask_`, which is reserved for ask.
  The steps use plain `CREATE TABLE`, so a database that already has one of the
  tables fails the step instead of continuing with a different schema.
  `Ask.Migration.tables` and `Ask_integrator.Migration.tables` list the tables,
  children first, for a test cleaner that deletes their rows (with `DELETE`,
  because `TRUNCATE` needs more than row grants). Clean the integrator's tables
  before ask's.
- **Rights.** The migrations need DDL rights. The application's database user
  needs only `SELECT`, `INSERT`, `UPDATE` and `DELETE` on ask's tables.

## Contexts and transactions

Every operation takes a veins context, whose role must grant `` `Read `` (and
`` `Write `` to write). A label context (`Db.label_ctx`) takes a connection per
statement, a connection context (`Db.connection_ctx`) holds one, and a
transaction context joins the host's transaction.

**Pass a label context to `Questionnaires.answer` and `Maintenance.sweep`.**
Both call the file store, and both must commit on their own:

- They are typed `(Veins.Ctx.no_transaction, _) Veins.Ctx.t`, so the compiler
  refuses a transaction context.
- ask holds no connection while it calls the file store. A connection context
  the caller holds around them would make a store that shares the pools check
  out a second connection, and wait forever on a pool of one.
- `answer_texts` and `Questionnaires.delete` delete the files they remove right
  away when the context is not a transaction, so the same holds for them. In a
  transaction, they delete the files in the background once it has committed,
  and keep them when it rolls back.

```ocaml
let member_label = "user"

(* The user's personal details questionnaire. The first call creates the
   user's handler and the questionnaire; concurrent first calls create one of
   each. *)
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

(* A form POST, with every field of the form as text or file. A blank text
   keeps the stored answer. [`Except_files] reports the required questions,
   except file questions, that are still unanswered after this call. *)
let save_form user inputs =
  let open Lwt_result.Syntax in
  (* A label context: [answer] calls the file store, which must never wait for
     a connection this request holds. *)
  let ctx = Db.label_ctx ~role:app main in
  let* questionnaire = personal_details_of ctx user in
  Ask_service.Questionnaires.answer ctx ~required:`Except_files questionnaire inputs
  |> Lwt_result.map_error (fun error -> Ask_integrator.Error.Ask error)
;;

(* Text answers also run in the host's own transaction, e.g. when an admin
   creates a user with a name. *)
let create_user user ~first ~last =
  in_transaction (fun ctx ->
    let open Lwt_result.Syntax in
    (* The integrator comes before the host's first read in this transaction,
       so that its probes see what concurrent requests committed. *)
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

**Call the integrator before the host's first read in a transaction.** The
integrator's writing operations take their row locks before they read, so that
their probes see what concurrent writers committed. After an earlier read in
the same transaction, on MariaDB (`REPEATABLE READ` keeps the snapshot of the
transaction's first read) or on PostgreSQL above `READ COMMITTED`, the probes
read that older snapshot. A conflicting write then raises veins'
unique-violation error instead of returning the typed error, `find_or_create`
can return `Handler_not_found` for a handler created concurrently, and
`Handlers.delete` keeps a questionnaire linked since. The integrator's own
transactions, and a host transaction whose first read is the integrator's, as
in `create_user` above, are not affected.

`answer_texts` may follow the host's reads. It locks the questionnaire, and
every write of its answers bumps the questionnaire's `version` under that
lock, so a version that differs from the host's snapshot shows that the
snapshot is stale; then it reads the committed answers again.

How `answer` treats its inputs:

- `Ask.Answer_input.Text s` answers with `s`. A blank `s` (empty, or only
  white space, U+00A0 and U+3000 included) changes nothing: a required
  question without an answer reports `Required`, and any other keeps its stored
  answer. `Clear` removes an answer and deletes its file.
- Text that is not valid UTF-8 or contains U+0000 is rejected as
  `Invalid_encoding`: PostgreSQL can't store U+0000, so it is refused on both
  dialects.
- A text question's regex matches the whole answer, per character rather
  than per byte: `.{1,3}` accepts `äöü`, and `[A-Za-zäöü]+` accepts `Müller`.
  A class range needs ASCII endpoints (`[a-z]`, not `[à-ÿ]`), a regex names at
  most 61 distinct non-ASCII characters, and `\w` and `[[:alpha:]]` count
  every non-ASCII character as a letter. `Ask.Question.check` reports a regex
  outside these limits as `Invalid_regex`.
- `File { filename; base64 }` uploads a file. ask decodes it, measures its size
  and sniffs its type from the content: a client declares neither.
- `~required` says which questions the call doesn't list must be answered
  afterwards: none (`` `Listed ``), the required questions except files
  (`` `Except_files ``, for a form whose file fields upload separately), or
  every required question (`` `All ``).
- Text and file answers may be mixed in one call. Every problem is reported at
  once, and nothing is written when there is one.

Every `Error` an operation returns is decided before its first write, so it
leaves nothing behind, also inside the host's transaction. A host that runs
several operations in one transaction still needs `in_transaction` above to
undo the earlier ones, because veins commits a transaction whose function
returns.

## The sweeper

ask stores a file before the transaction that saves its answer, and deletes a
replaced or removed file after the transaction commits. It records both in the
table `ask_storage_ledger`, so a crash or a failing delete can't lose track of
a file: until a file is deleted, either an answer refers to it or the ledger
lists it.

`Maintenance.sweep` deletes the files of uploads that never committed (pending
for longer than `grace`, 1 hour by default, on the database's clock) and the
files whose delete after a commit failed, at most `limit` (1000 by default)
per call:

```ocaml
(* Run by the host's scheduler every hour, on a label context. *)
let sweep () = Ask_service.Maintenance.sweep (Db.label_ctx ~role:app main) ()

(* At shutdown, once the server takes no more requests: waits for the file
   deletes that still run in the background. *)
let shutdown () = Ask_service.Maintenance.flush ()
```

- Run it hourly. It is not needed for correctness: without it, such files stay
  listed in the ledger.
- `grace` must exceed the longest upload. If the sweeper claims an upload that
  is still running, `answer` returns `Conflict` and the client retries.
- It is idempotent and safe to run on several instances at once.
- `Maintenance.flush` waits for the file deletes that run in the background
  after a host's transaction committed: call it at shutdown, and in tests.

## Serving files

ask doesn't read files back: the host serves them from its store, by
`file.storage_id`. Before it does, it checks who may see the file:
`Questionnaires.find_file` tells which questionnaire and question a stored file
belongs to, and `Handlers.find_by_questionnaire` (or
`Ask_integrator.Handler.has_questionnaire`) who owns that questionnaire.

```ocaml
(* RFC 5987 encoding, since a sanitised filename may hold any character
   except quotes and control characters. *)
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

let headers (file : Ask.Answer.file) =
  [ "Content-Type", Option.value file.mime ~default:"application/octet-stream"
  ; "Content-Disposition", "attachment; filename*=UTF-8''" ^ percent_encode file.filename
  ; "X-Content-Type-Options", "nosniff"
  ]
;;

(* A download route: the file's headers and content, if [user] may see it.
   The id comes from the client, and ids are not capabilities. *)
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

- **Headers.** Send `Content-Disposition: attachment`, so that the browser
  downloads the file instead of showing it, and `X-Content-Type-Options:
  nosniff`, so that it doesn't guess another type. The stored `mime` was
  sniffed from the content when the file was uploaded.
- **Filenames.** ask stores the filename sanitised (`Ask.Sanitize.filename`):
  no path, no control characters or quotes, an extension that matches the
  type, at most 255 code points.
- **Request size.** A file arrives as base64 in memory, and ask decodes it once
  to validate it. Cap the request body size in the host, above the largest
  `max_file_size_mb` of its questions.

## Error handling

- **Domain errors** are `Error` values. `Ask.Error.t` names what went wrong,
  with the ids involved. The integrator wraps the errors of the ask operations
  it runs as `Ask_integrator.Error.Ask`.
- **Invalid answers.** `Invalid_answers` lists every problem as
  `(question id, Ask.Error.answer)`. `Ask.Error.message` gives an English text
  for each, without ids or answer data, to show next to the question.
  `Ask.Questionnaire.with_submitted` shows the rejected inputs in the
  questionnaire, so the form can be rendered again as the user filled it in.
  `Ask.Questionnaire.validate` checks inputs without writing anything.
- **Conflict.** `Conflict` means that the sweeper claimed an upload that was
  still running. Retry the call.
- **Database failures** pass through as veins' exceptions, `Veins.Error.Failed`
  and `Veins.Error.Exn`. `Db.is_connection_error` tells an outage from a failed
  statement. The libraries find conflicts by probes under a lock before they
  write, so a conflict doesn't abort the host's transaction. The one database
  error they catch is MariaDB's duplicate key in `Templates.create`, which
  undoes only that statement: a create that loses a race on the id or the
  label returns `Template_exists` or `Template_label_taken`, as on
  PostgreSQL. Races on keys the caller chose can still raise a unique
  violation: the `?id` of `Questionnaires.instantiate` and
  `Handlers.create`, two `Handlers.create` calls for the same member and member
  label, or two `add_question` calls with the same new question. So can the
  integrator's probes in a host transaction that read before them (see
  [Contexts and transactions](#contexts-and-transactions)).
- **File store failures** pass through as the store raised them, after ask has
  deleted the files it stored in that call.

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
       if Ask.Id.Question.equal id question then Some (Ask.Error.message error) else None)
    errors
;;
```

## Development

### Devcontainer

The project is set up for [Dev Containers](https://containers.dev/) (VS Code,
or any tool that reads `.devcontainer/devcontainer.json`) with Docker or
rootless Podman. It starts three services: the OCaml development container,
MariaDB 10.6 and PostgreSQL 18. The development image
(`.devcontainer/Dockerfile`) builds on the official `ocaml/opam` Debian 13
image with OCaml 5.5.2 and opam 2.6, and includes hadolint and the GitButler
CLI (`but`).

1. Copy `.devcontainer/.env.example` to `.devcontainer/.env` and fill it in:
   the git identity, a fine-grained GitHub token for this repository, and with
   rootless Podman `DEV_USERNS`. Never commit `.env`.
2. Open the folder in the devcontainer. `postCreate.sh` installs the
   dependencies (veins through ask's `pin-depends`) and the dev tools
   (ocamlformat 0.30.0, ocaml-lsp-server), and makes `make` use
   `.devcontainer/Makefile`, which sets the database URLs below.

The databases' init scripts (`.devcontainer/init-mariadb/01.sql`,
`.devcontainer/init-postgres/01.sql`) create the test database `ask_test` and
one database user per role: `ask_reader` (`SELECT`), `ask_writer` (row grants
only) and `ask_migrator` (all rights). They run once, when the database volume
is created: remove the volume after changing them.

### Make targets

| Target | What it does |
|---|---|
| `make build` | Builds the libraries and tests; warnings are errors |
| `make test` | Runs every test (`dune test`) |
| `make test-unit` | Runs the tests that need no database: unit tests and compile-fail typing cases |
| `make test-mariadb` | Runs ask's and the integrator's suites on MariaDB |
| `make test-postgres` | Runs both suites on PostgreSQL |
| `make format` | Formats every source file in place |
| `make format-check` | Checks the formatting, as CI does |
| `make doc` | Builds the odoc documentation |
| `make lint-opam` | Lints the `.opam` files, as CI does |
| `make deps` | Installs the dependencies (veins through `pin-depends`), with test and doc dependencies |
| `make clean` | Removes the build artefacts |
| `make help` | Lists the targets |

The `.opam` files are generated from `dune-project`: change dependencies
there. Outside the devcontainer, `make` uses the root `Makefile`, so set the
database URLs yourself.

### Environment variables

| Variable | Used by | Meaning |
|---|---|---|
| `MARIADB_URL` | MariaDB suite | The owner's URL of the test database. The suite skips when it is unset. |
| `POSTGRES_URL` | PostgreSQL suite | The same, for PostgreSQL. |
| `MARIADB_WRITER_URL`, `POSTGRES_WRITER_URL` | both suites | The user every test runs as. Unset, the tests run as the owner, unless `ASK_REQUIRE_DATABASES` is set. |
| `MARIADB_MIGRATOR_URL`, `POSTGRES_MIGRATOR_URL` | both suites | The user that runs the migrations. Unset, the owner runs them. |
| `MARIADB_READER_URL`, `POSTGRES_READER_URL` | `.devcontainer/Makefile`, CI | A read-only user. The suites don't use it yet. |
| `ASK_REQUIRE_DATABASES` | both suites | Set to `1` (CI does), a suite fails instead of skipping when its URL, or its writer's or migrator's URL, is unset. |

**The test setup drops every table of the database the URLs name**, then
migrates it anew. Point them at a database used only for the tests, such as
`ask_test`.

### Keeping this README in sync

Every `ocaml` code block of this README is a region of
`test/unit/readme_example.ml` between `(* README begin *)` and
`(* README end *)`, in the same order. `make test-unit` (and `dune test`)
fails when the two differ. Change the example, run `make format` and
`make test-unit`, then `dune promote` to copy the regions here.

## License

MIT, see [LICENSE](LICENSE).
