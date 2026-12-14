(** Countries, as country questions offer them. A country answer stores the
    code, never the name. *)

(** [(code, name)] pairs in display order, as in ask 0.2. The codes are ISO
    3166-1 alpha-2 codes, plus CLDR's [AC], [DG], [EA], [IC], [TA] and [XK]
    (Kosovo). *)
val all : (string * string) list

(** ["other"], for a form's "other" choice: a country question with
    [allow_other] accepts it besides the codes. *)
val other : string

(** [mem code] is whether [code] is exactly a code in {!all} (["CH"], not
    ["ch"] or ["Switzerland"]). [mem other] is [false]. *)
val mem : string -> bool

(** [name code] is the name {!all} gives [code], to display an answer. *)
val name : string -> string option

(** [of_name name] is the code of [name], a current name in {!all} or a name
    it used before a rename (["Turkey"] gives [Some "TR"]). It converts the
    answers of ask 0.2, which stored names. *)
val of_name : string -> string option
