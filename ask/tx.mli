(** Transactions that roll back on a domain error.

    veins' [with_transaction] commits whenever its function returns, even with
    an [Error], and rolls back only when it raises. {!Make.run} raises {!Abort}
    for an [Error] inside the transaction and returns the [Error] outside.

    In a host's transaction that ask joins, raising only unwinds ask's part;
    the host's earlier statements stay. So every operation decides its errors
    before its first write. The one exception, {!Error.Conflict} after uploads
    are activated, comes only from an operation that never runs in a
    transaction context. *)

(** Rolls a transaction back with a domain error. Only {!Make.run} raises
    it, and it always catches it. *)
exception Abort of Error.t

module Make (_ : Veins.Pools_sig.Sig) : sig
  (** [run ctx f] runs [f] in a transaction on [ctx], joining [ctx] if it is
      one. It commits on [Ok]; it rolls back on [Error], which it returns, and
      on an exception, which it re-raises. *)
  val run
    :  ('maybe_txn, 'g) Veins.Ctx.t
    -> ((Veins.Ctx.transaction, 'g) Veins.Ctx.t -> ('a, Error.t) result Lwt.t)
    -> ('a, Error.t) result Lwt.t
end
