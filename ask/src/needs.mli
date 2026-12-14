(** The rights ask's statements need.

    The tags are plain [`Read] and [`Write], so a host role typed
    [[ `Read | `Write ]] grants them without an adapter. Reads need [read];
    every statement that writes needs [read] and [write]. *)

(** Named ["ask.read"]. *)
val read : [> `Read ] Veins.Need.t

(** Named ["ask.write"]. *)
val write : [> `Write ] Veins.Need.t
