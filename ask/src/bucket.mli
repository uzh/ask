(** IN lists of a fixed set of lengths.

    A lookup by many ids sends one statement per chunk of at most {!max} ids,
    with the chunk padded to one of {!sizes}. Each lookup so has exactly four
    SQL texts, which are prepared once per connection: an IN list with one
    placeholder per id would prepare a new statement for every count, and a
    static request whose SQL changes leaks a prepared statement per text on
    MariaDB. *)

(** [[ 1; 4; 16; 64 ]]: the lengths a chunk is padded to. *)
val sizes : int list

(** 64: the most ids one statement carries. *)
val max : int

(** [chunks ids] drops repeated ids (the first occurrence stays), splits the
    rest into chunks of at most {!max} ids, in order, and pads each chunk to
    the next of {!sizes} by repeating its first id. Padding changes nothing in
    an [IN] list. No ids give no chunks. *)
val chunks : string list -> string list list

(** [strings n] is the Caqti row type of exactly [n] string parameters, one
    per placeholder of an IN list of length [n]. Encoding a list of another
    length fails the statement.

    Raises [Invalid_argument] if [n < 1]. *)
val strings : int -> string list Caqti.Template.Row_type.t
