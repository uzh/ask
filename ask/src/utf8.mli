(** UTF-8 helpers for the model.

    Lengths are counted in Unicode code points, because that is what
    [VARCHAR(n)] counts on MariaDB (utf8mb4) and on PostgreSQL. Counting bytes
    would reject valid text with accents, and counting nothing would let the
    database refuse the write halfway through an operation. *)

(** [length s] is the number of code points in [s], or [None] when [s] is not
    valid UTF-8 or contains U+0000. PostgreSQL can't store U+0000 in text (the
    driver would cut the value there), so ask treats it as an invalid encoding
    on both dialects. *)
val length : string -> int option

(** [truncate n s] is the longest prefix of [s] that has at most [n] code
    points. It never cuts a character in half. [s] must be valid UTF-8. *)
val truncate : int -> string -> string

(** [filter f s] keeps the characters of [s] that [f] accepts, in order. Bytes
    that are not valid UTF-8 are dropped, so the result is always valid UTF-8. *)
val filter : (Uchar.t -> bool) -> string -> string

(** [is_blank s] is [true] when [s] consists of white space only (Unicode's
    White_Space property, so also U+00A0 and U+3000), or is empty. Text that is
    not valid UTF-8 is not blank. *)
val is_blank : string -> bool
