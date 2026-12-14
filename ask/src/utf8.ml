let length s =
  let rec loop index count =
    if index >= String.length s
    then Some count
    else (
      let decode = String.get_utf_8_uchar s index in
      if Uchar.utf_decode_is_valid decode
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
