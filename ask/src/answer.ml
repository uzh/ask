type file =
  { storage_id : Id.Storage.t
  ; filename : string
  ; size : int option
  ; mime : string option
  }
[@@deriving eq, show]

type t =
  | Text of string
  | File of file
[@@deriving eq, show]

let text = function
  | Text text -> text
  | File { filename; _ } -> filename
;;
