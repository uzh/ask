(** Countries, as country questions offer them. *)

(** [(ISO code, name)] pairs in display order, as in QLU. A country answer
    stores the name. *)
val all : (string * string) list

(** ["other"], the value QLU's form submits: a country question with
    [allow_other] accepts it besides the names. *)
val other : string

(** [mem name] is whether [name] is exactly a name in {!all}. [mem other] is
    [false]. *)
val mem : string -> bool
