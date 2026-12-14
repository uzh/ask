(** MIME types: syntax, the types ask recognises, and sniffing.

    ask never trusts a type a client declares. The type of an uploaded file is
    what {!sniff} finds in its bytes. *)

(** [is_valid s] is whether [s] is a [type/subtype] pair of RFC 6838
    restricted names, without parameters. Case is not significant. *)
val is_valid : string -> bool

(** The types {!sniff} can recognise, in lowercase: PDF, PNG, JPEG, GIF, WebP,
    zip, the Office Open XML types (docx, xlsx, pptx), [text/plain] and
    [text/csv]. A file question may only accept these. *)
val supported : string list

(** [sniff ~filename bytes] is the type of [bytes], from their magic bytes:

    - a zip is refined to docx, xlsx or pptx by [filename]'s extension, since
      those are zip archives;
    - [text/plain] ([.txt]) and [text/csv] ([.csv]) have no magic bytes, so
      they are chosen by extension, and only for valid UTF-8 without NUL;
    - [None] otherwise. *)
val sniff : filename:string -> string -> string option

(** [extension mime] is the usual extension of a supported type, with its dot:
    ["application/pdf"] gives [Some ".pdf"]. [None] for other types. *)
val extension : string -> string option
