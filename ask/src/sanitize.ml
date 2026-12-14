let basename name =
  let after c =
    match String.rindex_opt name c with
    | None -> 0
    | Some i -> i + 1
  in
  let start = max (after '/') (after '\\') in
  String.sub name start (String.length name - start)
;;

let is_dropped uchar =
  match Uchar.to_int uchar with
  (* C0 and C1 control characters, including CR, LF and DEL. *)
  | c when c < 0x20 || (c >= 0x7f && c <= 0x9f) -> true
  (* Bidirectional formatting characters can make "fdp.exe" display as
     "exe.pdf". *)
  | 0x200e | 0x200f | 0x061c -> true
  | c when (c >= 0x202a && c <= 0x202e) || (c >= 0x2066 && c <= 0x2069) -> true
  | c when c < 0x80 ->
    (match Char.chr c with
     | '"' | '\'' | '<' | '>' | ':' | '|' | '*' | '?' | ';' -> true
     | _ -> false)
  | _ -> false
;;

let trim_blanks_and_dots s =
  let is_trimmed = function
    | ' ' | '.' -> true
    | _ -> false
  in
  let length = String.length s in
  let rec first i = if i < length && is_trimmed s.[i] then first (i + 1) else i in
  let rec last i = if i >= 0 && is_trimmed s.[i] then last (i - 1) else i in
  let first = first 0 in
  let last = last (length - 1) in
  if first > last then "" else String.sub s first (last - first + 1)
;;

(* An extension longer than this is more likely part of the name than a type,
   so truncation doesn't protect it. *)
let max_extension = 16

(* [(stem, ".ext")], or [(name, "")] when the name has no extension. A leading dot
   can't occur: the name is trimmed. *)
let split_extension name =
  match String.rindex_opt name '.' with
  | Some i when i > 0 && i < String.length name - 1 ->
    let extension = String.sub name i (String.length name - i) in
    (match Utf8.length extension with
     | Some length when length <= max_extension -> String.sub name 0 i, extension
     | _ -> name, "")
  | _ -> name, ""
;;

let matches ~expected extension =
  let extension = String.lowercase_ascii extension in
  String.equal extension expected
  (* Mime.extension names one extension per type; JPEG has two in common use. *)
  || (String.equal expected ".jpg" && String.equal extension ".jpeg")
;;

let filename ~fallback ~mime name =
  let name = name |> basename |> Utf8.filter (fun u -> not (is_dropped u)) in
  let name = trim_blanks_and_dots name in
  let stem, extension =
    let stem, extension = split_extension name in
    match Mime.extension mime with
    | Some expected when not (matches ~expected extension) -> name, expected
    | Some _ | None -> stem, extension
  in
  if String.equal stem ""
  then fallback ^ extension
  else (
    let extension_length = Option.value ~default:0 (Utf8.length extension) in
    Utf8.truncate (Limits.filename - extension_length) stem ^ extension)
;;

let label = String.trim
