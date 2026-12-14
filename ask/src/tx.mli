(** Transactions that roll back on a domain error.

    veins' [with_transaction] commits when its function returns, also when it
    returns an [Error], and rolls back only when it raises. {!Make.run} turns
    an [Error] into {!Abort} inside the transaction and back into the
    [Error] outside it, so every transaction ask starts rolls back on a
    domain error.

    In a transaction that ask joins (the host's), raising only unwinds ask's
    part: the host's transaction goes on, and its statements so far stay.
    Every operation therefore decides each of its errors before its first
    write, so an [Error] leaves nothing behind in a host's transaction
    either. The one exception is {!Error.Conflict} after the activation of
    uploads, and the operation that can return it only runs on a context
    that is not a transaction. *)

(** Raised inside a transaction to roll it back with a domain error. Only
    {!Make.run} raises it, and it always catches it. *)
exception Abort of Error.t

module Make (_ : Veins.Pools_sig.Sig) : sig
  (** [run ctx f] runs [f] in a transaction on [ctx] ([Db.with_transaction]:
      it joins [ctx] if that is a transaction). It commits when [f] returns
      [Ok] and rolls back when [f] returns [Error] or raises; [Error] is
      returned, an exception re-raised. *)
  val run
    :  ('maybe_txn, 'g) Veins.Ctx.t
    -> ((Veins.Ctx.transaction, 'g) Veins.Ctx.t -> ('a, Error.t) result Lwt.t)
    -> ('a, Error.t) result Lwt.t
end
