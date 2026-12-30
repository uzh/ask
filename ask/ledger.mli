(** The storage ledger. Until it is deleted, every file ask stores is
    referenced by exactly one answer or has a row in [ask_storage_ledger]:

    - [pending]: committed before the upload, removed by the transaction
      that inserts the answer referencing the file;
    - [released]: inserted by the transaction that removes the last
      reference, removed only after the storage deleted the file.

    So a crash at any point leaves a row for {!Make.sweep}. ask never calls
    the storage while holding a connection: uploads happen before the
    transaction, releases after it. *)

(** What one {!Make.sweep} did. *)
type report =
  { claimed : int (** Pending uploads older than the grace period, now released. *)
  ; deleted : int (** Released files deleted, and their rows removed. *)
  ; failed : int (** Released files whose delete raised; their rows stay. *)
  }

module Make (_ : Veins.Pools_sig.Sig) (_ : Storage.S) : sig
  (** Records files about to be uploaded. Outside a transaction, so each row
      commits before the upload and a crash during it leaves the row. *)
  val add_pending
    :  (Veins.Ctx.no_transaction, [> `Read | `Write ]) Veins.Ctx.t
    -> Id.Storage.t list
    -> unit Lwt.t

  (** Removes the pending rows of uploaded files, in the transaction that
      writes their answers. [Error Conflict] if the sweeper claimed one (an
      upload outlasted the grace period): the caller then rolls back, which
      restores the removed rows, and calls {!discard}. *)
  val activate
    :  (Veins.Ctx.transaction, [> `Read | `Write ]) Veins.Ctx.t
    -> Id.Storage.t list
    -> (unit, Error.t) result Lwt.t

  (** Undoes uploads whose answers were not written: in one transaction,
      turns the pending rows still there into released ones, then deletes
      those files as {!release_now} does. Removing a row waits for a
      transaction still holding it.

      [rolled_back] says that no answer can refer to the files. Then a file
      without a pending row is deleted too: the sweeper claimed it, perhaps
      before it was stored. Otherwise such a file is left alone, as the write
      may have committed after all (a lost COMMIT reply).

      Never raises, so the caller can report why it discards: a failure is
      logged as a warning. *)
  val discard
    :  (Veins.Ctx.no_transaction, [> `Read | `Write ]) Veins.Ctx.t
    -> rolled_back:bool
    -> Id.Storage.t list
    -> unit Lwt.t

  (** Records, in the transaction, files whose last answer it removes.
      Release them with {!release} after the commit. *)
  val add_released
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> Id.Storage.t list
    -> unit Lwt.t

  (** Deletes released files one by one, each followed by removing its row;
      for the transaction's owner, after the commit. A delete that raises is
      logged as a warning and keeps its row for the sweeper; never raises
      for it. *)
  val release_now
    :  (Veins.Ctx.no_transaction, [> `Read | `Write ]) Veins.Ctx.t
    -> Id.Storage.t list
    -> unit Lwt.t

  (** {!release_now} in the background after the context's transaction
      commits ({!Veins.Ctx.after_commit}; dropped on rollback), or right away
      outside a transaction. Runs on a fresh label context with the same
      label, role and tags: veins runs after-commit hooks while still holding
      the transaction's connection, so the release must not wait for that
      one. {!flush} waits for it. *)
  val release_after_commit
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> Id.Storage.t list
    -> unit

  (** {!release_now} outside a transaction, so the caller waits for the
      deletes; {!release_after_commit} in one, which may be the host's. *)
  val release : (_, [> `Read | `Write ]) Veins.Ctx.t -> Id.Storage.t list -> unit Lwt.t

  (** Releases pending rows created more than [grace] (default 1 hour) ago,
      on the database clock, then deletes up to [limit] (default 1000)
      released files, oldest first, as {!release_now} does. A file whose
      delete fails goes to the back of that order. Idempotent and safe on
      several instances at once: deleting a file twice, or a row that is gone,
      is allowed. *)
  val sweep
    :  (Veins.Ctx.no_transaction, [> `Read | `Write ]) Veins.Ctx.t
    -> ?grace:Ptime.Span.t
    -> ?limit:int
    -> unit
    -> report Lwt.t

  (** Waits for this instance's background releases, including those
      started meanwhile. *)
  val flush : unit -> unit Lwt.t
end
