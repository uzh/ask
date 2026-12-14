(** Links labelled ask questionnaires to a member (such as a user uuid)
    through a handler.

    A member has one handler per member label, which links each of its
    questionnaires under a label; a questionnaire belongs to at most one
    handler. The integrator's tables refer to ask's, and it runs on the
    host's ask instance. *)

(** Aliases, not [module type of] copies, so the types are the library's
    own. *)

module Id = Id
module Error = Error
module Handler = Handler
module Migration = Migration
module Service = Service

(** The integrator's operations for one ask instance, see {!Service.S}. *)
module type S = Service.S

(** [Make (Ask_service)] runs on [Ask_service]'s pools: pass it contexts of
    [Ask_service.Db] only. *)
module Make (Ask_service : Ask.S) : S with module Ask_service = Ask_service
