# Changelog

The format is based on [Keep a Changelog](http://keepachangelog.com/) and this project adheres to [Semantic Versioning](http://semver.org/).

## [unreleased]

### Changed

- ask and ask-integrator need veins 0.4.0 (0.3.1 before); a host with a veins driver module of its own must add `lost_connection`, see the [veins changelog](https://github.com/uzh/veins/blob/0.4.0/CHANGELOG.md).
- CI also builds and tests each package on its own, as opam does.
- CI uses Semgrep 1.190.0, and the devcontainer image hadolint 2.19.0.
- `Maintenance.sweep` moves a file whose delete fails to the back of its queue.

### Fixed

- `opam install --with-test ask-integrator` failed: its typing tests needed ask in the same workspace.
- **An answer could overwrite another questionnaire's answer** on MariaDB, when a host forked after ask had added a question or saved an answer: the children drew the same row ids. On PostgreSQL such an answer failed with a unique violation. Row ids are now seeded freshly, like all other ids.
- On MariaDB, an answer's `updated` now also changes when only the case or accents of its text change.
- Files that can't be deleted no longer keep `Maintenance.sweep` from reaching the files behind them.
- A file stored only after the sweeper had claimed its upload is now deleted when `Questionnaires.answer` fails, instead of staying in the store unlisted.
- If undoing a failed upload fails too, `Questionnaires.answer` still reports the original error, and logs the other one.

## [0.3.0] - 2026-12-14

ask and ask-integrator are rewritten on [veins](https://github.com/uzh/veins) instead of Sihl. The README describes the new wiring. The entries under Changed and Removed break compatibility with 0.2.

### Added

- PostgreSQL support, with the same schema and behaviour as on MariaDB.
- `Questionnaires.answer` saves text and file answers in one call and one transaction. `answer_texts` saves text answers inside the host's own transaction.
- A storage ledger and `Maintenance.sweep`, which delete the files of uploads that never committed and of deletes that failed. `Maintenance.flush` waits for the deletes that run in the background.
- Authorisation lookups: `Questionnaires.find_file`, `find_by_questionnaire` and `Handler.has_questionnaire` in the integrator.
- Batch reads: `Questionnaires.find_many` and the integrator's `text_answers`, one statement per 64 ids, and `find_questionnaires`, two statements per 64 members.
- `Questionnaire.validate`, `changes` and `with_submitted`, to check inputs without writing and to show a rejected form again.
- `Ask_integrator.Migration.shift_written_at`, to move both packages' migrations after a host's newer ones.
- **Country questions may accept "other".** `Country { allow_other = true }` accepts `Ask.Country.other` besides the country names.
- `Ask.Country.name` gives the name of a code, to display a country answer. `Ask.Country.of_name` gives the code of a name, including a name from before a rename ("Turkey"), to convert answers copied from 0.2.
- `ask.opam` pins veins 0.3.1 through `pin-depends` (from `ask.opam.template`), so pinning ask pins veins too. `make deps` no longer pins veins itself.
- The test suites check that the writer and migrator really connect as their own database users, and with `ASK_REQUIRE_DATABASES` they fail when a role URL is unset. Further tests cover the statement counts of `link` and of `find_or_create` in a transaction, the integrator's migration steps and tables, and typing cases for the integrator's ids and roles.

### Changed

- **New API.**
  - The host passes its veins pools and its file store: `Ask.Make (Db) (Storage)`, then `Ask_integrator.Make (Ask_service)`, which runs on the same pools as ask.
  - Ids are typed (`Ask.Id.Template.t`, `Ask.Id.Questionnaire.t`, …, `Ask_integrator.Id.Member.t`) instead of strings. A member id is parsed with `of_string` where it enters the program.
  - Questions are records with a `kind`, not positional tuples. A kind is a `Question.Kind.t`, made with its constructors or with `Kind.create_text`, `create_country`, `create_select` and `create_file`.
  - Each named type is a module's `t`: `Error.Definition.t`, `Error.Answer.t` (with `Error.Answer.message`), `Answer.File.t`, `Questionnaire.Item.t`, `Questionnaire.Required.t`, `Service.File_owner.t`, `Service.Report.t` and the integrator's `Handler.Link.t`.
  - Operations return `result` values with typed errors (`Ask.Error.t`, `Ask_integrator.Error.t`) and raise no exception of their own. Database failures pass through as veins' exceptions.
  - Operations are grouped as `Templates`, `Questionnaires` and `Maintenance`, and take a veins context whose role must grant what they need.
  - `Answer_input` is what a caller submits (`Text`, `File { filename; base64 }`, `Clear`), `Answer` what is stored. A caller no longer declares a file's size or type.
  - `Questionnaires.answer` takes a questionnaire id and reloads the definitions itself, and a mandatory `~required` (`` `Listed ``, `` `Except_files `` or `` `All ``).
  - The integrator's bulk `update` is replaced by `link`, `relabel` and `unlink`. `find_or_create` replaces the host's own find-then-create.
- **Migrations are values.** ask no longer registers its migrations: the host registers `Ask.Migration.all` and `Ask_integrator.Migration.all`, in that order. The namespaces are now `ask_202612111200` and `ask_integrator_202612111201` (they were `attributes` and `ask-integrator`; `attributes` could collide with a host's own migration).
- **New schema.** The tables keep their names, but the columns, keys and types changed: `DATETIME(6)` timestamps, a unique answer per question, unique member keys, foreign keys with explicit actions, a `version` column in `ask_questionnaires` that every write of its answers increments (so that a writer can plan on a plain read, without the gap locks of a locking read), and the new table `ask_storage_ledger`. The steps use plain `CREATE TABLE`, without `IF NOT EXISTS`.
- **No upgrade from 0.2.** There is no migration from ask 0.2, because no 0.2 deployment is known. 0.3.0's steps fail on a database that still has 0.2's `ask_*` tables. A 0.2 deployment needs a migration of its own that moves its tables aside and copies the data into the new ones.
- **Regexes match the whole answer.** A text question's regex is anchored at both ends, and `.` matches newlines too. `""` and `".+"` still accept any answer that isn't blank.
- **Regexes match per character**, not per byte: `.{1,3}` accepts `äöü`, and `[äöü]` accepts `ä`. A class range needs ASCII endpoints (`[à-ÿ]` is refused as `Invalid_regex`), a regex names at most 61 distinct non-ASCII characters, and `\w` and `[[:alpha:]]` count every non-ASCII character as a letter.
- **Dates must exist.** A date answer is `YYYY-MM-DD` with a year in 1000..2999, as before, and must now be a real calendar date: `2021-02-31` is rejected.
- **A blank text answer changes nothing**, as before: a required question without an answer reports `Required`, and any other keeps its stored answer. `Answer_input.Clear` removes an answer explicitly. Blank now means Unicode white space, so an answer of only U+00A0 or U+3000 is blank too.
- **Files are checked by their content.** ask decodes the whole file, measures its size and sniffs its type from the bytes, so a PNG named `cv.pdf` is not a PDF. A file question accepts only types ask can recognise (`Ask.Mime.supported`). The size bound is inclusive and in decimal MB. The filename is sanitised before it is stored.
- **A replaced file gets a new storage id.** The old file stays until the replacement has committed, and is then deleted.
- **Template labels are unique exactly**, compared as bytes after trimming, on both databases. On MariaDB they used to be unique case- and accent-insensitively.
- **Deleting a template that still has questionnaires is refused** (`ON DELETE RESTRICT`). It used to delete the questionnaires and their answers.
- **Every problem is reported at once.** `Invalid_answers` lists every invalid answer, and `Ask.Error.Answer.message` gives the text to show for each.
- **Lengths are counted in code points**, matching the `VARCHAR` columns, and text that is not valid UTF-8 is rejected.
- **U+0000 is rejected** in every text (answers, labels, question texts, options, the integrator's labels) as an invalid encoding. PostgreSQL can't store it, and its driver would have cut the text there.
- **Adding a question needs a new question id.** `Templates.add_question` refuses a question that is already stored.
- **Select options can't start or end with white space** (`Error.Option_not_trimmed`). Stored options are read back trimmed, so such an option would never match the value a form submits.
- **Country answers store the code** (`"CH"`), not the name (`"Switzerland"`). A country question rejects names, so a form submits the codes of `Ask.Country.all`. A copy of 0.2 data converts its country answers with `Ask.Country.of_name`.
- **Two countries are renamed** to their CLDR 49 English names: TR "Turkey" is now "Türkiye", and TF "French Southern Territories" is now "French Southern and Antarctic Lands".
- Tested on MariaDB 10.6 and PostgreSQL 18 and 19. The README no longer claims PostgreSQL 15, which nothing tests.
- Test dependencies that the tests use directly are declared: `re` and `base64` for ask-integrator, and `ocamlfind` for both packages' compile-fail typing cases.
- The devcontainer image builds on `ocaml/opam:debian-13-ocaml-5.5` (Debian 13, OCaml 5.5.2, opam 2.6). The opam volume is renamed to `opam-debian13-5.5.2-2.6`, so the first start builds a fresh opam root.
- The devcontainer installs the Claude Code extension, and the `common-utils` feature is locked (`devcontainer-lock.json`).
- CI runs the tests against PostgreSQL 18 and 19 (a matrix; the job names carry the version) and uses Semgrep 1.189.0. The dependency cache key hashes the opam files, which now carry the veins pin.
- All opam dependencies are at their newest releases (OCaml 5.5.2, dune 3.25, caqti 3.1, lwt 6.1, odoc 3.2); their lower bounds are unchanged.

### Removed

- **Sihl.** The packages no longer depend on `sihl`, `sihl-storage`, `conformist`, `yojson` or `str`. There are no lifecycles and no service registration.
- **Public test helpers and `clean`.** Test cleaners delete the rows of `Ask.Migration.tables` and `Ask_integrator.Migration.tables`.
- The opam lock files `ask.opam.locked` and `ask-integrator.opam.locked`. The bounds in `dune-project` and the veins pin in `ask.opam.template` replace them.
- The GitLab CI configuration (`.gitlab-ci.yml`). CI runs on GitHub Actions (`.github/workflows/ci.yml`).

### Fixed

- Concurrent answers to the same question no longer create duplicate rows, and an answer and its files are saved atomically.
- Integrator mappings are updated and deleted by the right column, and a handler without questionnaires is found.
- Answers are matched by question id, not by structural equality of the question.
- File answers no longer get the extension `.pdf` whatever their type.
- The API documentation builds without odoc warnings: cross-references to ask's own modules resolve, and references to veins are plain code.
- On MariaDB, `Templates.create` no longer raises when a concurrent call takes the label or the id after its probe: it returns `Template_label_taken` or `Template_exists`, as on PostgreSQL.
- A write whose COMMIT succeeded but whose reply was lost no longer deletes the files its committed answers reference. The clean-up now claims the uploads' pending ledger rows first, waiting for the commit, and deletes only the files it claimed.
- Ids no longer repeat across processes that a pre-forking host forks after drawing ids: every id draws a fresh seed.
- The sweeper no longer locks every pending upload on MariaDB: a new migration step, `storage_ledger_created`, indexes the ledger by `(state, created)`, the columns the sweeper claims by. Existing steps are unchanged.

## [0.2.0] - 2021-03-29

Sihl-based release, MariaDB only.

[unreleased]: https://github.com/uzh/ask.git
[0.3.0]: https://github.com/uzh/ask/releases/tag/0.3.0
[0.2.0]: https://github.com/uzh/ask/releases/tag/0.2.0
