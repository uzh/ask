(** Pools that fail a chosen statement, to test what ask leaves behind when
    the database fails in the middle of an operation. *)

(** What the chosen statement raises instead of running. *)
exception Injected

module Make (_ : Veins.Pools_sig.Sig) : sig
  (** The pools given, with [exec], [collect], [find], [find_opt], [populate] and
      [query] counted for {!fail_at}. Contexts are the parameter's. *)
  include Veins.Pools_sig.Sig

  (** [fail_at n]: the [n]-th statement from now (1 is the next one) raises
      {!Injected} without reaching the database, and the ones after it run
      again. *)
  val fail_at : int -> unit

  (** Cancels a pending {!fail_at}. *)
  val disarm : unit -> unit
end
