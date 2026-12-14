(** ask-integrator's integration tests, for both dialects.

    They run after ask's ({!Suite.Make}) in the same process, so the two
    never race on the test database. Each test runs as the writer role on
    empty tables and an empty fake storage, and first makes two handlers of
    other members: the tested handlers' internal ids then differ from their
    links', so keying a link on the wrong column hits the wrong row and fails
    the test. *)

module Make (_ : Veins.Pools_sig.Sig) : sig
  (** The test groups, on pools on {!Setup.label} made with
      {!Setup.options}, of a database {!Setup.Make.run} prepared. *)
  val tests : unit Alcotest_lwt.test list
end
