(** The host's file store.

    The host passes a module of this signature to [Ask.Make]. ask calls it
    only while it holds no database connection, so a store that shares the
    host's pool can't deadlock with ask. *)

module type S = sig
  (** [upload ~id ~filename ~size ~mime ~base64] stores a validated file under
      [id], a fresh id ask uses once. [size] is the decoded size in bytes,
      [mime] the sniffed type, [filename] sanitised. If it raises, ask calls
      [delete id] and re-raises. *)
  val upload
    :  id:Id.Storage.t
    -> filename:string
    -> size:int
    -> mime:string
    -> base64:string
    -> unit Lwt.t

  (** [delete id] removes the file [id]. It must succeed when the file doesn't
      exist: ask may call it more than once per id (to compensate, after
      commits, from the sweeper). *)
  val delete : Id.Storage.t -> unit Lwt.t
end
