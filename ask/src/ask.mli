(** Questionnaires on veins: templates of typed questions, their answers and
    uploaded files, stored in MariaDB or PostgreSQL. *)

(** The modules are aliases, not [module type of] copies, so their types are
    the ones the rest of the library uses. *)

module Id = Id
module Error = Error
module Limits = Limits
module Country = Country
module Mime = Mime
module Sanitize = Sanitize
module Question = Question
module Template = Template
module Answer = Answer
module Answer_input = Answer_input
module Questionnaire = Questionnaire
module Storage = Storage
module Needs = Needs
module Migration = Migration
module Service = Service

(** ask's operations for one host, see {!Service.S}. *)
module type S = Service.S

(** [Make (Db) (St)] gives ask's operations on the pools [Db], with [St]
    storing the uploaded files. Pass it contexts of [Db] only. *)
module Make (Db : Veins.Pools_sig.Sig) (_ : Storage.S) : S with module Db = Db
