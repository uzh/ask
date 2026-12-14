(** ask-integrator's integration tests, shared by both dialects.

    They run after ask's ({!Suite.Make}), in the same process, so the two
    never race on the test database. Each test starts from empty tables and
    an empty fake storage, runs as the writer role, and first makes two
    handlers of other members: the tested handlers' internal ids then differ
    from those of their links, so an operation that keys a link on the
    wrong column touches the wrong row and fails the test. *)

module Make (_ : Veins.Pools_sig.Sig) : sig
  (** The test groups, in the order they run, on pools made on
      {!Setup.label} with {!Setup.options}, of a database {!Setup.Make.run}
      prepared. *)
  val tests : unit Alcotest_lwt.test list
end
