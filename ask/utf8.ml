let length s =
  let rec loop index count =
    if index >= String.length s
    then Some count
    else (
      let decode = String.get_utf_8_uchar s index in
      if Uchar.utf_decode_is_valid decode && not (Char.equal s.[index] '\000')
      then loop (index + Uchar.utf_decode_length decode) (count + 1)
      else None)
  in
  loop 0 0
;;

let truncate n s =
  let rec loop index count =
    if index >= String.length s || count >= n
    then index
    else
      loop (index + Uchar.utf_decode_length (String.get_utf_8_uchar s index)) (count + 1)
  in
  let index = loop 0 0 in
  if index >= String.length s then s else String.sub s 0 index
;;

let filter f s =
  let buffer = Buffer.create (String.length s) in
  let rec loop index =
    if index < String.length s
    then (
      let decode = String.get_utf_8_uchar s index in
      let uchar = Uchar.utf_decode_uchar decode in
      if Uchar.utf_decode_is_valid decode && f uchar
      then Buffer.add_utf_8_uchar buffer uchar;
      loop (index + Uchar.utf_decode_length decode))
  in
  loop 0;
  Buffer.contents buffer
;;

(* Unicode's White_Space property. *)
let is_space u =
  match Uchar.to_int u with
  | 0x09 | 0x0A | 0x0B | 0x0C | 0x0D | 0x20 | 0x85 | 0xA0 | 0x1680 -> true
  | n when n >= 0x2000 && n <= 0x200A -> true
  | 0x2028 | 0x2029 | 0x202F | 0x205F | 0x3000 -> true
  | _ -> false
;;

let is_blank s =
  let rec loop index =
    if index >= String.length s
    then true
    else (
      let decode = String.get_utf_8_uchar s index in
      Uchar.utf_decode_is_valid decode
      && is_space (Uchar.utf_decode_uchar decode)
      && loop (index + Uchar.utf_decode_length decode))
  in
  loop 0
;;
