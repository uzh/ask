(** IN lists of a fixed set of lengths.

    A lookup by many ids sends one statement per chunk of at most {!max} ids,
    padded to one of {!sizes}, so it has exactly four SQL texts, prepared once
    per connection. One placeholder per id would prepare a statement per
    count, and on MariaDB a static request whose SQL changes leaks a prepared
    statement per text. *)

(** [[ 1; 4; 16; 64 ]]: the lengths a chunk is padded to. *)
val sizes : int list

(** 64: the most ids one statement carries. *)
val max : int

(** [chunks ids] drops repeated ids (keeping the first), splits the rest in
    order into chunks of at most {!max}, and pads each to the next of
    {!sizes} by repeating its first id, which changes nothing in an [IN]
    list. [chunks []] is [[]]. *)
val chunks : string list -> string list list

(** [strings n] is the Caqti row type of exactly [n] string parameters, for
    an IN list of length [n]; encoding a list of another length fails the
    statement. Raises [Invalid_argument] if [n < 1]. *)
val strings : int -> string list Caqti.Template.Row_type.t
