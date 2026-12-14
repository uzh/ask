(* The bytes that stand for the non-ASCII characters a pattern names, and the
   byte for all other non-ASCII characters. All are Latin-1 letters, which is
   how Re's \w and [:alpha:] treat them, so those classes see every non-ASCII
   character alike. *)
let named =
  List.init 63 (fun i -> Char.chr (0xC0 + i))
  |> List.filter (fun c -> not (Char.equal c '\xD7' || Char.equal c '\xF7'))
  |> Array.of_list
;;

let max_named = Array.length named
let other = '\xFF'

type t =
  { re : Re.re
  ; table : (int, char) Hashtbl.t (* Code point to byte, for named characters. *)
  }

exception Rejected of string

let decode s =
  let rec loop index acc =
    if index >= String.length s
    then Array.of_list (List.rev acc)
    else (
      let decode = String.get_utf_8_uchar s index in
      if not (Uchar.utf_decode_is_valid decode) then raise (Rejected "not valid UTF-8");
      loop
        (index + Uchar.utf_decode_length decode)
        (Uchar.to_int (Uchar.utf_decode_uchar decode) :: acc))
  in
  loop 0 []
;;

(* The pattern with one byte per code point. Only character classes need to be
   understood: inside them a range must have ASCII endpoints, because the bytes
   of named characters are not in code point order. *)
let translate pattern =
  let table = Hashtbl.create 8 in
  let byte_of code =
    if code < 0x80
    then Char.chr code
    else (
      match Hashtbl.find_opt table code with
      | Some byte -> byte
      | None ->
        let index = Hashtbl.length table in
        if index >= max_named
        then raise (Rejected "too many distinct non-ASCII characters");
        Hashtbl.add table code named.(index);
        named.(index))
  in
  let codes = decode pattern in
  let n = Array.length codes in
  let buffer = Buffer.create (String.length pattern) in
  let is c i = i < n && codes.(i) = Char.code c in
  let emit i = Buffer.add_char buffer (byte_of codes.(i)) in
  let ascii i = codes.(i) < 0x80 in
  (* One class member: a character, or an escape and the character after it.
     Returns the next index and whether the member is ASCII. *)
  let member i =
    if is '\\' i && i + 1 < n
    then (
      emit i;
      emit (i + 1);
      i + 2, ascii (i + 1))
    else (
      emit i;
      i + 1, ascii i)
  in
  (* The index of the "]" that closes a POSIX class "[:name:]" starting at
     [i], if there is one. *)
  let posix_close i =
    if is '[' i && (is ':' (i + 1) || is '=' (i + 1) || is '.' (i + 1))
    then (
      let delimiter = codes.(i + 1) in
      let rec find j =
        if j + 1 >= n
        then None
        else if codes.(j) = delimiter && is ']' (j + 1)
        then Some (j + 1)
        else find (j + 1)
      in
      find (i + 2))
    else None
  in
  let rec outside i =
    if i < n
    then
      if is '\\' i && i + 1 < n
      then (
        emit i;
        emit (i + 1);
        outside (i + 2))
      else if is '[' i
      then (
        emit i;
        class_start (i + 1))
      else (
        emit i;
        outside (i + 1))
  and class_start i =
    let i =
      if is '^' i
      then (
        emit i;
        i + 1)
      else i
    in
    (* A "]" right at the start is a member. *)
    if is ']' i
    then (
      emit i;
      in_class (i + 1) ~previous:(Some true))
    else in_class i ~previous:None
  (* [previous] is whether the last member was ASCII, [None] at the start of
     the class or after a range, where a "-" is a member. *)
  and in_class i ~previous =
    if i < n
    then
      if is ']' i
      then (
        emit i;
        outside (i + 1))
      else (
        match posix_close i, previous with
        | Some close, _ ->
          for j = i to close do
            emit j
          done;
          in_class (close + 1) ~previous:(Some true)
        | None, Some start_ascii when is '-' i && i + 1 < n && not (is ']' (i + 1)) ->
          emit i;
          let next, end_ascii = member (i + 1) in
          if not (start_ascii && end_ascii)
          then raise (Rejected "range with a non-ASCII endpoint");
          in_class next ~previous:None
        | None, _ ->
          let next, member_ascii = member i in
          in_class next ~previous:(Some member_ascii))
  in
  outside 0;
  Buffer.contents buffer, table
;;

let translate_value table value =
  let buffer = Buffer.create (String.length value) in
  let rec loop index =
    if index < String.length value
    then (
      let decode = String.get_utf_8_uchar value index in
      let code = Uchar.to_int (Uchar.utf_decode_uchar decode) in
      Buffer.add_char
        buffer
        (if not (Uchar.utf_decode_is_valid decode)
         then other
         else if code < 0x80
         then Char.chr code
         else Option.value (Hashtbl.find_opt table code) ~default:other);
      loop (index + Uchar.utf_decode_length decode))
  in
  loop 0;
  Buffer.contents buffer
;;

let compile pattern =
  match translate pattern with
  | exception Rejected reason -> Error reason
  | translated, table ->
    (match Re.compile (Re.whole_string (Re.Perl.re ~opts:[ `Dotall ] translated)) with
     | re -> Ok { re; table }
     | exception Re.Perl.Parse_error -> Error "syntax"
     | exception Re.Perl.Not_supported -> Error "unsupported feature")
;;

let matches { re; table } value = Re.execp re (translate_value table value)
