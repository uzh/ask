(** Pools that count their statements, to pin how many ask's operations
    send. *)

module Make (_ : Veins.Pools_sig.Sig) : sig
  (** The given pools, counting [exec], [collect], [find], [find_opt],
      [populate] and [query]. Contexts are the parameter's. *)
  include Veins.Pools_sig.Sig

  (** [count f] is [f]'s value and the number of statements it ran. Run
      nothing else on these pools meanwhile. *)
  val count : (unit -> 'a Lwt.t) -> ('a * int) Lwt.t
end
