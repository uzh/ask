(* A fresh seed per id: a process-wide generator would repeat its ids in
   every child a pre-forking host forks after the first id. Ids are rare
   enough for the seeding cost not to matter. *)
let generate () = Uuidm.v4_gen (Random.State.make_self_init ()) ()

(* Uuidm.of_string ignores trailing characters, so check the dashed length
   first. *)
let dashed_length = 36

(* Ask.Id doesn't export its functor. Generative, so each id is a distinct
   type. *)
module Make () : Ask.Id.S = struct
  type t = Uuidm.t

  let create () = generate ()
  let of_string s = if String.length s = dashed_length then Uuidm.of_string s else None

  let of_string_exn s =
    match of_string s with
    | Some id -> id
    | None -> invalid_arg "Ask_integrator.Id.of_string_exn: not a dashed UUID"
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

module Member = Make ()
module Handler = Make ()
