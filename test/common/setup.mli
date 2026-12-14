(** The databases, roles and schema of the integration suites.

    Every test runs as {!writer}, whose user (when [<ENV>_WRITER_URL] is
    set) has row grants only, like QLU's production user: a statement QLU
    couldn't run in production fails here too. {!owner} does what a test
    does behind ask's back (back-dating rows, legacy NULLs, DDL),
    {!migrator} the migrations. *)

(** The suites' database, pool size 5. *)
val label : Veins.Label.t

(** The same database, pool size 1. *)
val single_label : Veins.Label.t

(** The same database, pool size {!wide_pool_size}. *)
val wide_label : Veins.Label.t

(** Enough connections for every writer of the concurrency tests to hold one
    at once, so their transactions really overlap. *)
val wide_pool_size : int

(** What the tests' raw statements need: only {!owner} grants it. *)
val admin : [> `Admin ] Veins.Need.t

val writer_login : Veins.Login.t
val writer : [ `Read | `Write ] Veins.Role.t
val migrator : [ `Read | `Write ] Veins.Role.t
val owner : [ `Read | `Write | `Admin ] Veins.Role.t

(** [database ~env label] is the test database ([Env.url env]) under
    [label], with the writer's and migrator's URLs when set. *)
val database : env:string -> Veins.Label.t -> Veins.Database.t

(** Pool options that record every statement failure veins reports, so a
    test can check what reaches a host's error reporter. *)
val options : Veins.Pool_options.t

(** The failures recorded since {!clear_failures}, oldest first. *)
val failures : unit -> Veins.Pool_options.failure list

val clear_failures : unit -> unit

module Make (_ : Veins.Pools_sig.Sig) : sig
  (** The dialect of the database {!label} points at. *)
  val kind : unit -> Veins.Dialect.kind Lwt.t

  (** Prepares the database once per process: checks that PostgreSQL is
      UTF8 (ask's length limits count code points); as the owner, on one held
      connection, drops every table (foreign key checks off on MariaDB);
      registers ask's and the integrator's migrations, migrates as the
      migrator and fails unless [Ready]. Dropping every table is safe on the
      dedicated database and keeps a schema left by an earlier run or older
      version from hiding a broken migration. *)
  val run : unit -> unit Lwt.t
end
