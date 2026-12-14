(** The rights ask's statements need: [read] for reads, [read] and [write]
    for writes.

    The tags are plain [`Read] and [`Write], so a host role typed
    [[ `Read | `Write ]] grants them without an adapter. *)

(** Named ["ask.read"]. *)
val read : [> `Read ] Veins.Need.t

(** Named ["ask.write"]. *)
val write : [> `Write ] Veins.Need.t
