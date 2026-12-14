(** The storage ledger: no file ask stored is ever lost from sight.

    Every file ask stores is either referenced by exactly one answer or has
    a row in [ask_storage_ledger], until it is deleted:

    - [pending]: inserted and committed before the upload, removed by the
      transaction that inserts the answer referencing the file;
    - [released]: inserted by the transaction that removes the last
      reference, removed only after the host's storage deleted the file.

    A crash at any point so leaves a row that {!Make.sweep} finds. ask never
    calls the storage while it holds a connection: uploads happen before the
    transaction, releases after it. *)

(** What one {!Make.sweep} did. *)
type report =
  { claimed : int (** Pending uploads older than the grace period, now released. *)
  ; deleted : int (** Released files deleted, and their rows removed. *)
  ; failed : int (** Released files whose delete raised; their rows stay. *)
  }

module Make (_ : Veins.Pools_sig.Sig) (_ : Storage.S) : sig
  (** Records files about to be uploaded. Each row commits on its own, before
      the upload, so a crash during the upload leaves a row: the context is
      not a transaction. *)
  val add_pending
    :  (Veins.Ctx.no_transaction, [> `Read | `Write ]) Veins.Ctx.t
    -> Id.Storage.t list
    -> unit Lwt.t

  (** Removes the pending rows of uploaded files, in the transaction that
      writes the answers referencing them. [Error Conflict] when the sweeper
      claimed one of them meanwhile (an upload that took longer than the
      grace period): the caller aborts its transaction, so the rows it did
      remove come back, and then calls {!discard}. *)
  val activate
    :  (Veins.Ctx.transaction, [> `Read | `Write ]) Veins.Ctx.t
    -> Id.Storage.t list
    -> (unit, Error.t) result Lwt.t

  (** Undoes uploads whose answers were not written. In one transaction it
      removes the pending rows still there and records those files as
      released, then deletes them as {!release_now} does. A file whose row is
      gone is left alone: the write committed after all (a lost COMMIT reply)
      and an answer references it, or the sweeper claimed it. Removing a row
      waits for a transaction that still holds it. A file whose delete raises
      keeps its row for the sweeper (logged as a warning); the others are
      still undone. Never raises for a failed delete. *)
  val discard
    :  (Veins.Ctx.no_transaction, [> `Read | `Write ]) Veins.Ctx.t
    -> Id.Storage.t list
    -> unit Lwt.t

  (** Records files whose last answer the transaction removes (replaced,
      cleared or deleted), in that transaction. Release them with {!release}
      once it committed. *)
  val add_released
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> Id.Storage.t list
    -> unit Lwt.t

  (** Deletes released files now, one after the other, each followed by the
      removal of its row. For the caller that owns the transaction, after it
      committed. A delete that raises is logged as a warning with the storage
      id, and its row stays for the sweeper; never raises for it. *)
  val release_now
    :  (Veins.Ctx.no_transaction, [> `Read | `Write ]) Veins.Ctx.t
    -> Id.Storage.t list
    -> unit Lwt.t

  (** {!release_now} in the background once the context's transaction
      committed ({!Veins.Ctx.after_commit}; dropped on rollback), right away
      for a context that is not a transaction. It runs on a fresh label
      context of the same label, role and tags: veins runs after-commit hooks
      while the transaction's connection is still held, so the release only
      waits for a free connection and never for itself. {!flush} waits for
      it. *)
  val release_after_commit
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> Id.Storage.t list
    -> unit

  (** {!release_now} on a context that is not a transaction, so the caller
      waits for the deletes; {!release_after_commit} in a transaction, which
      may be the host's. *)
  val release : (_, [> `Read | `Write ]) Veins.Ctx.t -> Id.Storage.t list -> unit Lwt.t

  (** Releases pending rows created more than [grace] (default 1 hour) ago,
      on the database clock, then deletes up to [limit] (default 1000)
      released files, oldest first, as {!release_now} does. Idempotent, and
      safe on several instances at once: deleting a file twice is allowed,
      and so is removing a row that is gone. *)
  val sweep
    :  (Veins.Ctx.no_transaction, [> `Read | `Write ]) Veins.Ctx.t
    -> ?grace:Ptime.Span.t
    -> ?limit:int
    -> unit
    -> report Lwt.t

  (** Waits until the background releases of this instance, also those
      started while it waits, have finished. *)
  val flush : unit -> unit Lwt.t
end
