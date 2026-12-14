module File = struct
  type t =
    { storage_id : Id.Storage.t
    ; filename : string
    ; size : int option
    ; mime : string option
    }
  [@@deriving eq, show]
end

type t =
  | Text of string
  | File of File.t
[@@deriving eq, show]

let text = function
  | Text text -> text
  | File { filename; _ } -> filename
;;
