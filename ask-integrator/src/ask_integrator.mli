(** Links labelled ask questionnaires to a member, such as a user uuid,
    through a handler.

    A member has one handler per member label; the handler links each of its
    questionnaires under a label, and a questionnaire belongs to at most one
    handler. The integrator's tables refer to ask's, and its operations run
    on the host's ask instance. *)

(** The modules are aliases, not [module type of] copies, so their types are
    the ones the rest of the library uses. *)

module Id = Id
module Error = Error
module Handler = Handler
module Migration = Migration
module Service = Service

(** The integrator's operations for one ask instance, see {!Service.S}. *)
module type S = Service.S

(** [Make (Ask_service)] gives the integrator's operations on
    [Ask_service]'s pools. Pass it contexts of [Ask_service.Db] only. *)
module Make (Ask_service : Ask.S) : S with module Ask_service = Ask_service
