module type S = sig
  type t

  val create : unit -> t
  val of_string : string -> t option
  val of_string_exn : string -> t
  val to_string : t -> string
  val equal : t -> t -> bool
  val compare : t -> t -> int
  val pp : Format.formatter -> t -> unit
  val show : t -> string

  module Set : Set.S with type elt = t
  module Map : Map.S with type key = t
end

(* Every id draws a fresh seed from the system's entropy. A generator kept for
   the whole process would repeat its ids in every process a pre-forking host
   forks after the first id was drawn; ids are created rarely enough that the
   seeding costs nothing that matters. *)
let generate () = Uuidm.v4_gen (Random.State.make_self_init ()) ()

(* The length of the dashed form. Uuidm.of_string ignores trailing characters, so
   the length is checked first. *)
let dashed_length = 36

(* Generative, so that each application is a distinct type. *)
module Make () : S = struct
  type t = Uuidm.t

  let create () = generate ()
  let of_string s = if String.length s = dashed_length then Uuidm.of_string s else None

  let of_string_exn s =
    match of_string s with
    | Some id -> id
    | None -> invalid_arg "Ask.Id.of_string_exn: not a dashed UUID"
  ;;

  let to_string id = Uuidm.to_string id
  let equal = Uuidm.equal
  let compare = Uuidm.compare
  let pp formatter id = Format.pp_print_string formatter (to_string id)
  let show = to_string

  module Ordered = struct
    type nonrec t = t

    let compare = compare
  end

  module Set = Set.Make (Ordered)
  module Map = Map.Make (Ordered)
end

module Template = Make ()
module Question = Make ()
module Questionnaire = Make ()
module Storage = Make ()
