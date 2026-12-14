(** UTF-8 helpers for the model.

    Lengths are counted in Unicode code points, because that is what
    [VARCHAR(n)] counts on MariaDB (utf8mb4) and on PostgreSQL. Counting bytes
    would reject valid text with accents, and counting nothing would let the
    database refuse the write halfway through an operation. *)

(** [length s] is the number of code points in [s], or [None] when [s] is not
    valid UTF-8. *)
val length : string -> int option

(** [truncate n s] is the longest prefix of [s] that has at most [n] code
    points. It never cuts a character in half. [s] must be valid UTF-8. *)
val truncate : int -> string -> string

(** [filter f s] keeps the characters of [s] that [f] accepts, in order. Bytes
    that are not valid UTF-8 are dropped, so the result is always valid UTF-8. *)
val filter : (Uchar.t -> bool) -> string -> string
