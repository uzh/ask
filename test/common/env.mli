(** The environment the integration suites read.

    [<ENV>_URL] (e.g. [MARIADB_URL]) is the owner's connection: the setup
    drops and re-creates ask's schema with it, so it must point at a database
    dedicated to the tests. [<ENV>_WRITER_URL] and [<ENV>_MIGRATOR_URL] give
    the roles their own database users; unset, a role connects as the owner. *)

(** [url env] is the value of [<env>_URL]. When it is unset or empty, the
    process exits: with 0, so that opam's sandbox can build and test the
    package without a database, or with 1 when [ASK_REQUIRE_DATABASES] is
    set (CI), so a missing database can't pass for a green run. *)
val url : string -> string

(** [role_url env role] is the value of [<env>_<role>_URL], e.g.
    [role_url "MARIADB" "WRITER"], if it is set and not empty. When it is not
    and [ASK_REQUIRE_DATABASES] is set, the process exits with 1: in CI a
    misspelt variable would otherwise run every test as the owner. *)
val role_url : string -> string -> string option

(** Sends warnings and errors of every log source to stderr, so the
    warnings ask logs when it leaves a file for the sweeper show next to the
    failing test. *)
val setup_logs : unit -> unit
