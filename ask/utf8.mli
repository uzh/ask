(** UTF-8 helpers. Lengths count code points, as [VARCHAR(n)] does on
    MariaDB (utf8mb4) and PostgreSQL, so text that passes a length check fits
    its column. *)

(** [length s] is the number of code points in [s], or [None] when [s] is not
    valid UTF-8 or contains U+0000, which PostgreSQL can't store in text (the
    driver would cut the value there); ask rejects it on both dialects. *)
val length : string -> int option

(** [truncate n s] is the longest prefix of [s] with at most [n] code points,
    never splitting a character. [s] must be valid UTF-8. *)
val truncate : int -> string -> string

(** [filter f s] keeps the characters of [s] that [f] accepts, in order, and
    drops invalid bytes, so the result is valid UTF-8. *)
val filter : (Uchar.t -> bool) -> string -> string

(** [is_blank s]: [s] is empty or only white space (Unicode's White_Space,
    so also U+00A0 and U+3000). Invalid UTF-8 is not blank. *)
val is_blank : string -> bool
