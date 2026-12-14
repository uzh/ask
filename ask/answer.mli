(** Stored answers. *)

type file =
  { storage_id : Id.Storage.t
  ; filename : string (** Sanitised. For legacy rows without metadata, the storage id. *)
  ; size : int option
    (** In bytes, measured on the decoded data. [None] for legacy rows without
        metadata. *)
  ; mime : string option (** Sniffed from the bytes. *)
  }
[@@deriving eq, show]

type t =
  | Text of string
  | File of file
[@@deriving eq, show]

(** The text, or the file's name. *)
val text : t -> string
