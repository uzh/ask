(** Typed ids.

    Each kind of id is its own abstract type, so a template id can't be passed
    where a questionnaire id is expected. All of them are UUIDs.

    Ids are not capabilities: [create] uses a non-cryptographic generator, and
    knowing an id grants nothing. Authorise through
    [Questionnaires.find_file] and the integrator's ownership lookups. *)

module type S = sig
  type t

  (** A random version 4 UUID. *)
  val create : unit -> t

  (** Parses the dashed form (["xxxxxxxx-xxxx-xxxx-xxxx-xxxxxxxxxxxx"]) in any
      case. Anything else, including trailing characters, gives [None]. *)
  val of_string : string -> t option

  (** [of_string] for literals in host code. Raises [Invalid_argument] if the
      string is not a dashed UUID. *)
  val of_string_exn : string -> t

  (** The dashed form, in lowercase. *)
  val to_string : t -> string

  val equal : t -> t -> bool
  val compare : t -> t -> int

  (** Prints [to_string]. *)
  val pp : Format.formatter -> t -> unit

  val show : t -> string

  module Set : Set.S with type elt = t
  module Map : Map.S with type key = t
end

module Template : S
module Question : S
module Questionnaire : S

(** A stored file. In QLU it is the sihl storage handle's uuid. *)
module Storage : S
