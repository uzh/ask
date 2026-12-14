(** Every length and size bound of ask.

    Lengths are in Unicode code points and match the [VARCHAR(n)] columns on
    both dialects, so a value that passes these checks always fits its column.
    The migrations quote the same numbers. *)

(** Template label: 255. *)
val template_label : int

(** Template description: 1024. *)
val template_description : int

(** Question text, help text and default value: 512 each. *)
val question_text : int

(** Question label: 255. *)
val question_label : int

(** A text question's validation regex: 255. *)
val regex : int

(** Options and MIME types, stored comma-joined: 1024 for the joined string. *)
val options_joined : int

(** A text answer: 5000. *)
val answer_text : int

(** A stored filename: 255. *)
val filename : int

(** The smallest year a [Year] or [Date] answer accepts: 1000. *)
val year_min : int

(** The largest year a [Year] or [Date] answer accepts: 2999. *)
val year_max : int

(** The largest [max_file_size_mb] a file question may declare: 1024. *)
val max_file_size_mb : int

(** Bytes in one MB of [max_file_size_mb]: 1_000_000. File sizes are decimal,
    as in QLU. *)
val bytes_per_mb : int
