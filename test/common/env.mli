(** The environment the integration suites read.

    [<ENV>_URL] (e.g. [MARIADB_URL]) is the owner's connection. The setup
    drops and re-creates ask's schema with it, so use a test-only database.
    [<ENV>_WRITER_URL] and [<ENV>_MIGRATOR_URL] give the roles their own
    users; unset, a role connects as the owner. *)

(** [url env] is [<env>_URL]. If unset or empty, the process exits: with 0,
    so opam's sandbox can test the package without a database, or with 1
    when [ASK_REQUIRE_DATABASES] is set (CI), so a missing database can't
    pass for a green run. *)
val url : string -> string

(** [role_url env role] is [<env>_<role>_URL] (e.g.
    [role_url "MARIADB" "WRITER"]) if set and not empty. Otherwise, with
    [ASK_REQUIRE_DATABASES] set, the process exits with 1: in CI a misspelt
    variable would silently run every test as the owner. *)
val role_url : string -> string -> string option

(** Sends warnings and errors of every log source to stderr, so ask's
    warnings (e.g. a file left for the sweeper) show next to the failing
    test. *)
val setup_logs : unit -> unit
