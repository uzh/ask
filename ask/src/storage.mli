(** The host's file store.

    ask stores no file itself: the host passes a module of this signature to
    [Ask.Make]. ask calls it only while it holds no database connection, so a
    store that shares the host's pool can't make ask wait for itself. *)

module type S = sig
  (** [upload ~id ~filename ~size ~mime ~base64] stores a validated file under
      [id]. ask created [id] and uses it once. [size] is the decoded size in
      bytes, [mime] the sniffed type and [filename] the sanitised name. It may
      raise: ask then calls [delete id] and re-raises. *)
  val upload
    :  id:Id.Storage.t
    -> filename:string
    -> size:int
    -> mime:string
    -> base64:string
    -> unit Lwt.t

  (** [delete id] removes the file [id]. It must succeed when the file doesn't
      exist: ask calls it to compensate, after commits and from the sweeper,
      possibly more than once for the same id. *)
  val delete : Id.Storage.t -> unit Lwt.t
end
