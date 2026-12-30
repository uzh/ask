(** A fake of the host's file store, for [Ask.Make].

    Files live in memory. [upload] and [delete] hold a connection of the
    host's pool while they work, as a database-backed store does: with a
    one-connection pool, ask deadlocks if it calls the storage while holding
    a connection itself. *)

(** What the fake raises when a test told it to fail. *)
exception Injected of string

(** A stored file, as [upload] got it. *)
type stored =
  { filename : string
  ; size : int
  ; mime : string
  ; base64 : string
  }

(** Where the fake borrows connections: the pool of [login] under [label].
    Use the tests' role's login, so it shares their pool. *)
module type POOL = sig
  val label : Veins.Label.t
  val login : Veins.Login.t
end

module Make (_ : Veins.Pools_sig.Sig) (_ : POOL) : sig
  include Ask.Storage.S

  (** Forgets every file, armed failure and hook. *)
  val reset : unit -> unit

  (** The stored files' ids, sorted. *)
  val objects : unit -> Ask.Id.Storage.t list

  val find : Ask.Id.Storage.t -> stored option

  (** Every id [upload] got since {!reset}, in call order, failed ones
      included. *)
  val uploads_attempted : unit -> Ask.Id.Storage.t list

  (** The upload after the next [after] (default 0) successful ones raises
      {!Injected} and stores nothing. *)
  val fail_next_upload : ?after:int -> unit -> unit

  (** The next [delete] raises {!Injected} and deletes nothing. *)
  val fail_next_delete : unit -> unit

  (** Every [delete] of these files raises {!Injected}, until {!reset}. *)
  val fail_deletes_of : Ask.Id.Storage.t list -> unit

  (** [on_upload f] runs [f id] after the next successful upload has
      released its connection: between the upload and ask's transaction. *)
  val on_upload : (Ask.Id.Storage.t -> unit Lwt.t) -> unit
end
