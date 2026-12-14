(** A fake of the host's file store, for [Ask.Make].

    Files live in a table in memory. Every [upload] and [delete] holds a
    connection of the host's pool while it works, as sihl-storage does on
    QLU's pool: with a pool of one connection, ask deadlocks if it ever calls
    the storage while it holds a connection itself. *)

(** What the fake raises when a test told it to fail. *)
exception Injected of string

(** A stored file, as [upload] got it. *)
type stored =
  { filename : string
  ; size : int
  ; mime : string
  ; base64 : string
  }

(** Where the fake borrows its connections: the pool of [login] under
    [label]. Give it the login of the role the tests run as, so that it
    shares the pool their contexts use. *)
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

  (** Every id [upload] was called with since {!reset}, in call order, the
      ones that failed included. *)
  val uploads_attempted : unit -> Ask.Id.Storage.t list

  (** The upload after the next [after] (default 0) successful ones raises
      {!Injected}, without storing anything. *)
  val fail_next_upload : ?after:int -> unit -> unit

  (** The next [delete] raises {!Injected}, without deleting anything. *)
  val fail_next_delete : unit -> unit

  (** [on_upload f] runs [f id] after the next successful upload, once it
      released its connection: between the upload and ask's transaction. *)
  val on_upload : (Ask.Id.Storage.t -> unit Lwt.t) -> unit
end
