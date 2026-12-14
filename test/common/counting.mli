(** Pools that count the statements run through them, to pin how many
    statements ask's operations send. *)

module Make (_ : Veins.Pools_sig.Sig) : sig
  (** The pools given, with every statement counted: [exec], [collect], [find],
      [find_opt], [populate] and [query]. Contexts are the parameter's. *)
  include Veins.Pools_sig.Sig

  (** [count f] runs [f] and returns its value with the number of
      statements it ran. Don't run anything else on these pools meanwhile. *)
  val count : (unit -> 'a Lwt.t) -> ('a * int) Lwt.t
end
