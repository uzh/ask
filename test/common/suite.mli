(** ask's and the integrator's integration tests, shared by both dialects.

    Each test starts from empty tables and an empty fake storage, and runs as
    the writer role. They cover the schema, the service, the atomicity of the
    database and the storage, and what reaches a host's error reporter; then
    the integrator's tests ({!Suite_integrator}) run, in the same process. *)

(** What a dialect's test executable passes in. *)
module type DIALECT = sig
  (** Pools on {!Setup.label}, made with {!Setup.options}. *)
  module Db : Veins.Pools_sig.Sig

  (** Pools of one connection on {!Setup.single_label}, the same database:
      the tests that check ask never calls the storage while it holds a
      connection. *)
  module Db_single : Veins.Pools_sig.Sig

  (** Pools of {!Setup.wide_pool_size} connections on {!Setup.wide_label},
      the same database: the concurrency tests. *)
  module Db_wide : Veins.Pools_sig.Sig

  (** Prefix of the environment variables, e.g. ["MARIADB"]. *)
  val env : string

  (** The dialect the database must have. *)
  val kind : Veins.Dialect.kind
end

module Make (_ : DIALECT) : sig
  (** The test groups, in the order they run: ask's, then the
      integrator's. *)
  val tests : unit Alcotest_lwt.test list

  (** [run name] prepares the database ({!Setup.Make.run}) and runs
      {!tests} under [name], then exits. *)
  val run : string -> unit
end
