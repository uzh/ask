(lang dune 3.18)

(implicit_transitive_deps false)

(name ask)

(version 0.3.0)

(generate_opam_files true)

(authors "Marc Biedermann")

(maintainers "marc.biedermann@econ.uzh.ch")

(source
 (github uzh/ask))

(license MIT)

(homepage "https://github.com/uzh/ask")

(bug_reports "https://github.com/uzh/ask/issues")

(documentation "https://github.com/uzh/ask")

(package
 (name ask)
 (synopsis
  "Questionnaires (templates, typed questions, answers, uploaded files) on veins")
 (description
  "Sihl-free questionnaire library for MariaDB and PostgreSQL. The host owns pools, roles, migrations and file storage.")
 (depends
  (ocaml
   (>= 5.2.0))
  (veins
   (and
    (>= 0.3.1)
    (< 0.4.0)))
  (caqti
   (>= 3.1.0))
  ; The sweeper counts the rows it claims on the raw connection.
  (caqti-lwt
   (>= 3.1.0))
  (lwt
   (>= 5.7.0))
  (uuidm
   (>= 0.9.9))
  (ptime
   (>= 1.1.0))
  (re
   (>= 1.11.0))
  (base64
   (>= 3.5.0))
  (logs
   (>= 0.7.0))
  (ppx_deriving
   (>= 6.0))
  (alcotest
   (and
    :with-test
    (>= 1.7.0)))
  (alcotest-lwt
   (and
    :with-test
    (>= 1.7.0)))
  ; test/typing/check.sh compiles its cases with ocamlfind.
  (ocamlfind :with-test)
  (caqti-driver-mariadb
   (and
    :with-test
    (>= 3.1.0)))
  (caqti-driver-postgresql
   (and
    :with-test
    (>= 3.1.0)))
  (ocamlformat
   (and
    :with-dev-setup
    (= 0.30.0)))
  (ocaml-lsp-server :with-dev-setup)))

(package
 (name ask-integrator)
 (synopsis "Link labelled ask questionnaires to a member (e.g. a user uuid)")
 (depends
  (ocaml
   (>= 5.2.0))
  ; The integrator's SQL joins ask's tables, so both packages move in
  ; lockstep.
  (ask
   (= :version))
  (veins
   (and
    (>= 0.3.1)
    (< 0.4.0)))
  (caqti
   (>= 3.1.0))
  (lwt
   (>= 5.7.0))
  (uuidm
   (>= 0.9.9))
  (ptime
   (>= 1.1.0))
  (logs
   (>= 0.7.0))
  (ppx_deriving
   (>= 6.0))
  (alcotest
   (and
    :with-test
    (>= 1.7.0)))
  (alcotest-lwt
   (and
    :with-test
    (>= 1.7.0)))
  (caqti-lwt
   (and
    :with-test
    (>= 3.1.0)))
  ; test/typing/check.sh compiles its cases with ocamlfind.
  (ocamlfind :with-test)
  ; The tests use re and base64 directly (unit tests, test/common).
  (re
   (and
    :with-test
    (>= 1.11.0)))
  (base64
   (and
    :with-test
    (>= 3.5.0)))
  (caqti-driver-mariadb
   (and
    :with-test
    (>= 3.1.0)))
  (caqti-driver-postgresql
   (and
    :with-test
    (>= 3.1.0)))
  (ocamlformat
   (and
    :with-dev-setup
    (= 0.30.0)))
  (ocaml-lsp-server :with-dev-setup)))
