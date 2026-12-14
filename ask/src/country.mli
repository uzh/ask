(** Countries, as country questions offer them. *)

(** [(ISO code, name)] pairs, in display order. A country answer stores the
    name. This is the list QLU stores, unchanged. *)
val all : (string * string) list

(** ["other"]: the answer a country question with [allow_other] accepts in
    addition to the names. It is the value QLU's form submits. *)
val other : string

(** [mem name] is whether [name] is the name of a country in {!all}, exactly.
    [mem other] is [false]. *)
val mem : string -> bool
