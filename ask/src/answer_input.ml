type t =
  | Text of string
  | File of
      { filename : string
      ; base64 : string
      }
  | Clear
[@@deriving eq]

let pp formatter = function
  | Text text ->
    let length = Option.value (Utf8.length text) ~default:(String.length text) in
    Format.fprintf formatter "<text, %d chars>" length
  | File { base64; _ } ->
    Format.fprintf formatter "<file, %d base64 chars>" (String.length base64)
  | Clear -> Format.pp_print_string formatter "<clear>"
;;
