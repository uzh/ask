(** Empties ask's and the integrator's tables between tests. *)

(** The integrator's tables, then ask's, each children before parents. *)
val tables : string list

module Make (_ : Veins.Pools_sig.Sig) : sig
  (** Deletes every row of {!tables}, in order, as the writer. [DELETE]
      (row grants allow it), not [TRUNCATE]: ids keep growing across tests,
      so no test passes because two tables number their rows alike. *)
  val run : unit -> unit Lwt.t
end
