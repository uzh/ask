# Changelog

## 0.3.0 (unreleased)

ask and ask-integrator are rewritten on [veins](https://github.com/uzh/veins)
instead of Sihl. The README describes the new wiring.

### Breaking changes

- **Sihl is gone.** The packages no longer depend on `sihl`, `sihl-storage`,
  `conformist`, `yojson`, `containers` or `str`. The host passes its veins
  pools and its file store: `Ask.Make (Db) (Storage)`, then
  `Ask_integrator.Make (Ask_service)`, which runs on the same pools as ask.
  There are no lifecycles and no service registration.
- **New API.**
  - Ids are typed (`Ask.Id.Template.t`, `Ask.Id.Questionnaire.t`, …,
    `Ask_integrator.Id.Member.t`) instead of strings. A member id is parsed
    with `of_string` where it enters the program.
  - Questions are records with a `kind`, not positional tuples.
  - Operations return `result` values with typed errors (`Ask.Error.t`,
    `Ask_integrator.Error.t`) and raise no exception of their own. Database
    failures pass through as veins' exceptions.
  - Operations are grouped as `Templates`, `Questionnaires` and `Maintenance`,
    and take a veins context whose role must grant what they need.
  - `Answer_input` is what a caller submits (`Text`, `File { filename;
    base64 }`, `Clear`), `Answer` what is stored. A caller no longer declares
    a file's size or type.
  - `Questionnaires.answer` takes a questionnaire id and reloads the
    definitions itself, and a mandatory `~required` (`` `Listed ``,
    `` `Except_files `` or `` `All ``).
  - The integrator's bulk `update` is replaced by `link`, `relabel` and
    `unlink`. `find_or_create` replaces the host's own find-then-create.
  - There are no public test helpers and no public `clean`. Test cleaners
    delete the rows of `Ask.Migration.tables` and
    `Ask_integrator.Migration.tables`.
- **Migrations are values.** ask no longer registers its migrations: the host
  registers `Ask.Migration.all` and `Ask_integrator.Migration.all`, in that
  order. The namespaces are now `ask_202612111200` and
  `ask_integrator_202612111201` (they were `attributes` and `ask-integrator`;
  `attributes` collided with QLU's own migration).
- **New schema.** The tables keep their names, but the columns, keys and
  types changed: `DATETIME(6)` timestamps, a unique answer per question, unique
  member keys, foreign keys with explicit actions, a `version` column in
  `ask_questionnaires` that every write of its answers increments (so that a
  writer can plan on a plain read, without the gap locks of a locking read),
  and the new table `ask_storage_ledger`. The steps use plain `CREATE TABLE`,
  without `IF NOT EXISTS`.
- **No upgrade from 0.2.** There is no migration from ask 0.2, because no 0.2
  deployment is known. 0.3.0's steps fail on a database that still has 0.2's
  `ask_*` tables. A 0.2 deployment needs a migration of its own that moves its
  tables aside and copies the data into the new ones.

### Behaviour changes

- **Regexes match the whole answer.** A text question's regex is anchored at
  both ends, and `.` matches newlines too. `""` and `".+"` still accept any
  answer that isn't blank.
- **Dates must exist.** A date answer is `YYYY-MM-DD` with a year in
  1000..2999, as before, and must now be a real calendar date: `2021-02-31` is
  rejected.
- **A blank text answer changes nothing**, as before: a required question
  without an answer reports `Required`, and any other keeps its stored answer.
  `Answer_input.Clear` removes an answer explicitly.
- **Files are checked by their content.** ask decodes the whole file, measures
  its size and sniffs its type from the bytes, so a PNG named `cv.pdf` is not
  a PDF. A file question accepts only types ask can recognise
  (`Ask.Mime.supported`). The size bound is inclusive and in decimal MB. The
  filename is sanitised before it is stored.
- **A replaced file gets a new storage id.** The old file stays until the
  replacement has committed, and is then deleted.
- **Template labels are unique exactly**, compared as bytes after trimming, on
  both databases. On MariaDB they used to be unique case- and
  accent-insensitively.
- **Deleting a template that still has questionnaires is refused**
  (`ON DELETE RESTRICT`). It used to delete the questionnaires and their
  answers.
- **Country questions may accept "other".** `Country { allow_other = true }`
  accepts `Ask.Country.other` besides the country names.
- **Every problem is reported at once.** `Invalid_answers` lists every invalid
  answer, and `Ask.Error.message` gives the text to show for each.
- **Lengths are counted in code points**, matching the `VARCHAR` columns, and
  text that is not valid UTF-8 is rejected.
- **Adding a question needs a new question id.** `Templates.add_question`
  refuses a question that is already stored.

### Added

- PostgreSQL support, with the same schema and behaviour as on MariaDB.
- `Questionnaires.answer` saves text and file answers in one call and one
  transaction. `answer_texts` saves text answers inside the host's own
  transaction.
- A storage ledger and `Maintenance.sweep`, which delete the files of uploads
  that never committed and of deletes that failed. `Maintenance.flush` waits
  for the deletes that run in the background.
- Authorisation lookups: `Questionnaires.find_file`,
  `find_by_questionnaire` and `Handler.has_questionnaire` in the integrator.
- Batch reads: `Questionnaires.find_many` and the integrator's `text_answers`,
  one statement per 64 ids, and `find_questionnaires`, two statements per 64
  members.
- `Questionnaire.validate`, `changes` and `with_submitted`, to check inputs
  without writing and to show a rejected form again.
- `Ask_integrator.Migration.shift_written_at`, to move both packages'
  migrations after a host's newer ones.

### Fixed

- Concurrent answers to the same question no longer create duplicate rows,
  and an answer and its files are saved atomically.
- Integrator mappings are updated and deleted by the right column, and a
  handler without questionnaires is found.
- Answers are matched by question id, not by structural equality of the
  question.
- File answers no longer get the extension `.pdf` whatever their type.
- The API documentation builds without odoc warnings: cross-references to
  ask's own modules resolve, and references to veins are plain code.

### Packaging

- `ask.opam` pins veins 0.3.1 through `pin-depends` (from `ask.opam.template`),
  so pinning ask pins veins too. `make deps` no longer pins veins itself.
- Test dependencies that the tests use directly are declared: `re` and
  `base64` for ask-integrator, `ocamlfind` for ask's compile-fail typing cases.
- Tested on MariaDB 10.6 and PostgreSQL 18 and 19. The README no longer claims
  PostgreSQL 15, which nothing tests.

### Development

- The devcontainer image builds on `ocaml/opam:debian-13-ocaml-5.5` (Debian 13,
  OCaml 5.5.2, opam 2.6). The opam volume is renamed to
  `opam-debian13-5.5.2-2.6`, so the first start builds a fresh opam root.
- The devcontainer installs the Claude Code extension, and the
  `common-utils` feature is locked (`devcontainer-lock.json`).
- CI runs the tests against PostgreSQL 18 and 19 (a matrix; the job names
  carry the version) and uses Semgrep 1.189.0. The dependency cache key hashes
  the opam files, which now carry the veins pin.
- All opam dependencies are at their newest releases (OCaml 5.5.2, dune 3.25,
  caqti 3.1, lwt 6.1, odoc 3.2); their lower bounds are unchanged.

## 0.2.0

Sihl-based release, MariaDB only.
