(** Empties ask's and the integrator's tables between tests. *)

(** The integrator's tables, then ask's, each children before parents. *)
val tables : string list

module Make (_ : Veins.Pools_sig.Sig) : sig
  (** Deletes every row of {!tables}, in that order, as the writer: with
      [DELETE], which row grants allow, never [TRUNCATE]. The ids keep
      growing across tests, so a test can't pass because two tables happen
      to number their rows alike. *)
  val run : unit -> unit Lwt.t
end
