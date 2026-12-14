(** Integration tests of ask, then of the integrator ({!Suite_integrator}),
    for both dialects, in one process. Each test runs as the writer role on
    empty tables and an empty fake storage. *)

(** What a dialect's test executable passes in. *)
module type DIALECT = sig
  (** Pools on {!Setup.label}, made with {!Setup.options}. *)
  module Db : Veins.Pools_sig.Sig

  (** One-connection pools on {!Setup.single_label}, same database: checks
      that ask never calls the storage while holding a connection. *)
  module Db_single : Veins.Pools_sig.Sig

  (** Pools of {!Setup.wide_pool_size} connections on {!Setup.wide_label},
      same database, for the concurrency tests. *)
  module Db_wide : Veins.Pools_sig.Sig

  (** Prefix of the environment variables, e.g. ["MARIADB"]. *)
  val env : string

  (** The dialect the database must have. *)
  val kind : Veins.Dialect.kind
end

module Make (_ : DIALECT) : sig
  (** The test groups: ask's, then the integrator's. *)
  val tests : unit Alcotest_lwt.test list

  (** [run name] prepares the database ({!Setup.Make.run}), runs {!tests}
      under [name] and exits. *)
  val run : string -> unit
end
