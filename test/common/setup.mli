(** The databases, roles and schema of the integration suites.

    Every test runs as {!writer}, whose database user (when
    [<ENV>_WRITER_URL] is set) has row grants only, like QLU's production
    user: a statement QLU couldn't run in production fails here too.
    {!owner} runs what a test does behind ask's back (back-dating rows,
    legacy NULLs, DDL), {!migrator} the migrations. *)

(** The label of the suites' database, pool size 5. *)
val label : Veins.Label.t

(** The label of the same database for the pools of size 1. *)
val single_label : Veins.Label.t

(** The label of the same database for the wide pools, of {!wide_pool_size}
    connections. *)
val wide_label : Veins.Label.t

(** Enough connections for every writer of the concurrency tests to hold one
    at once, so that their transactions really overlap. *)
val wide_pool_size : int

(** What the raw statements of the tests need: only {!owner} grants it. *)
val admin : [> `Admin ] Veins.Need.t

val writer_login : Veins.Login.t
val writer : [ `Read | `Write ] Veins.Role.t
val migrator : [ `Read | `Write ] Veins.Role.t
val owner : [ `Read | `Write | `Admin ] Veins.Role.t

(** [database ~env label] is the test database ([Env.url env]) under
    [label], with the writer's and the migrator's URLs when they are set. *)
val database : env:string -> Veins.Label.t -> Veins.Database.t

(** Pool options that record every statement failure veins reports, so that
    a test can check what reaches a host's error reporter. *)
val options : Veins.Pool_options.t

(** The failures recorded since {!clear_failures}, oldest first. *)
val failures : unit -> Veins.Pool_options.failure list

val clear_failures : unit -> unit

module Make (_ : Veins.Pools_sig.Sig) : sig
  (** The dialect of the database {!label} points at. *)
  val kind : unit -> Veins.Dialect.kind Lwt.t

  (** Prepares the database once per process. It checks that a PostgreSQL
      database is UTF8, since ask's length limits count code points. Then, as
      the owner, on one held
      connection, drops every table it has (with the foreign key checks off
      on MariaDB), then registers [Ask.Migration.all] and
      [Ask_integrator.Migration.all], migrates as the
      migrator and fails unless the state is [Ready]. The test database is
      dedicated, so dropping every table is safe, and a schema left behind
      by an earlier run or an older version can't hide a broken
      migration. *)
  val run : unit -> unit Lwt.t
end
