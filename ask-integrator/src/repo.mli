(** The integrator's statements on ask's pools.

    Every function runs its statements on the context it is given, one after
    the other, and decides nothing: probes return what they found, and the
    service turns that into domain errors. Database failures raise veins'
    errors. Functions that take a lock require a transaction context, since
    a lock outside a transaction ends with its statement. Lookups by many ids
    send one statement per [Bucket.chunks] chunk. *)

module Make (_ : Veins.Pools_sig.Sig) : sig
  (** {1 Handler reads} *)

  val find : (_, [> `Read ]) Veins.Ctx.t -> Id.Handler.t -> Handler.t option Lwt.t

  (** By internal id, for a transaction that holds the handler's lock. It
      sees the latest committed rows when the transaction took its locks
      before its first plain read (see [Sql]). *)
  val find_internal : (_, [> `Read ]) Veins.Ctx.t -> int -> Handler.t option Lwt.t

  val find_by_member
    :  (_, [> `Read ]) Veins.Ctx.t
    -> Id.Member.t
    -> member_label:string
    -> Handler.t option Lwt.t

  (** The handlers found, in the order of [members], each once. *)
  val find_by_members
    :  (_, [> `Read ]) Veins.Ctx.t
    -> Id.Member.t list
    -> member_label:string
    -> Handler.t list Lwt.t

  val find_by_questionnaire
    :  (_, [> `Read ]) Veins.Ctx.t
    -> Ask.Id.Questionnaire.t
    -> Handler.t option Lwt.t

  (** {1 Handler writes} *)

  (** Locks the handler row ([FOR UPDATE]), which serialises the writers of
      its links, and returns its internal id. *)
  val lock
    :  (Veins.Ctx.transaction, [> `Read | `Write ]) Veins.Ctx.t
    -> Id.Handler.t
    -> int option Lwt.t

  (** {!lock} by member key, returning the internal id and the id. The row
      must exist: {!ensure} in the same transaction leaves it locked, so it
      does. *)
  val lock_by_member
    :  (Veins.Ctx.transaction, [> `Read | `Write ]) Veins.Ctx.t
    -> Id.Member.t
    -> member_label:string
    -> (int * Id.Handler.t) Lwt.t

  (** Inserts the handler [id] unless the member has one under
      [member_label]; never raises for that. Either way the member's handler
      is locked until the transaction ends. *)
  val ensure
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> Id.Handler.t
    -> member:Id.Member.t
    -> member_label:string
    -> unit Lwt.t

  (** The handlers that use [id], or [member] under [member_label], as
      [(id, member, member label)]. *)
  val probe
    :  (_, [> `Read ]) Veins.Ctx.t
    -> Id.Handler.t
    -> member:Id.Member.t
    -> member_label:string
    -> (Id.Handler.t * Id.Member.t * string) list Lwt.t

  (** Inserts a handler and returns its internal id. [None] on PostgreSQL
      when the id or member key was taken meanwhile (nothing written, the
      transaction still usable): probe again to tell which. On MariaDB that
      race raises. *)
  val insert
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> Id.Handler.t
    -> member:Id.Member.t
    -> member_label:string
    -> int option Lwt.t

  (** Sets the handler's [updated] to now (internal id). *)
  val touch : (_, [> `Read | `Write ]) Veins.Ctx.t -> int -> unit Lwt.t

  (** Deletes the handler (internal id) and, by cascade, its links. *)
  val delete : (_, [> `Read | `Write ]) Veins.Ctx.t -> int -> unit Lwt.t

  (** {1 Templates and questionnaires} *)

  (** Share-locks the templates and returns those that exist. *)
  val lock_templates
    :  (Veins.Ctx.transaction, [> `Read | `Write ]) Veins.Ctx.t
    -> Ask.Id.Template.t list
    -> Ask.Id.Template.t list Lwt.t

  (** Locks the questionnaires ([FOR UPDATE]) and returns those that exist,
      with their internal ids. *)
  val lock_questionnaires
    :  (Veins.Ctx.transaction, [> `Read | `Write ]) Veins.Ctx.t
    -> Ask.Id.Questionnaire.t list
    -> (int * Ask.Id.Questionnaire.t) list Lwt.t

  (** Those of the questionnaires that a handler links. It sees the latest
      links when it runs after {!lock_questionnaires} in a transaction that
      took its locks before its first plain read (see [Sql]). *)
  val linked
    :  (_, [> `Read ]) Veins.Ctx.t
    -> Ask.Id.Questionnaire.t list
    -> Ask.Id.Questionnaire.t list Lwt.t

  (** {1 Links} *)

  val insert_link : (_, [> `Read | `Write ]) Veins.Ctx.t -> Rows.link -> unit Lwt.t

  (** All of [links] in one bulk insert ([Db.populate]); nothing for none. *)
  val insert_links : (_, [> `Read | `Write ]) Veins.Ctx.t -> Rows.link list -> unit Lwt.t

  (** Renames the handler's (internal id) link [from] to [to_]. *)
  val relabel
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> handler:int
    -> from:string
    -> to_:string
    -> unit Lwt.t

  (** Deletes the handler's (internal id) link [label]. *)
  val delete_link
    :  (_, [> `Read | `Write ]) Veins.Ctx.t
    -> handler:int
    -> label:string
    -> unit Lwt.t

  (** {1 Reads across members} *)

  (** The questionnaire each of [members] links under [questionnaire_label],
      for the handlers under [member_label]. Unordered. *)
  val member_questionnaires
    :  (_, [> `Read ]) Veins.Ctx.t
    -> Id.Member.t list
    -> member_label:string
    -> questionnaire_label:string
    -> (Id.Member.t * Ask.Id.Questionnaire.t) list Lwt.t

  (** The text answers of those questionnaires, of every question.
      Unordered. *)
  val text_answers
    :  (_, [> `Read ]) Veins.Ctx.t
    -> Id.Member.t list
    -> member_label:string
    -> questionnaire_label:string
    -> (Id.Member.t * Ask.Id.Question.t * string) list Lwt.t
end
