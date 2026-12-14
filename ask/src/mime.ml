let pdf = "application/pdf"
let png = "image/png"
let jpeg = "image/jpeg"
let gif = "image/gif"
let webp = "image/webp"
let zip = "application/zip"
let docx = "application/vnd.openxmlformats-officedocument.wordprocessingml.document"
let xlsx = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet"
let pptx = "application/vnd.openxmlformats-officedocument.presentationml.presentation"
let text_plain = "text/plain"
let text_csv = "text/csv"

let extensions =
  [ pdf, ".pdf"
  ; png, ".png"
  ; jpeg, ".jpg"
  ; gif, ".gif"
  ; webp, ".webp"
  ; zip, ".zip"
  ; docx, ".docx"
  ; xlsx, ".xlsx"
  ; pptx, ".pptx"
  ; text_plain, ".txt"
  ; text_csv, ".csv"
  ]
;;

let supported = List.map fst extensions
let extension mime = List.assoc_opt mime extensions

(* RFC 6838, section 4.2: restricted-name = restricted-name-first
 *126restricted-name-chars. *)
let is_restricted_name s =
  let is_alnum = function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' -> true
    | _ -> false
  in
  let is_char = function
    | '!' | '#' | '$' | '&' | '-' | '^' | '_' | '.' | '+' -> true
    | c -> is_alnum c
  in
  String.length s >= 1
  && String.length s <= 127
  && is_alnum s.[0]
  && String.for_all is_char s
;;

let is_valid s =
  match String.split_on_char '/' s with
  | [ type_; subtype ] -> is_restricted_name type_ && is_restricted_name subtype
  | _ -> false
;;

(* The lowercase extension of the last path segment, without the dot. *)
let filename_extension filename =
  let start =
    match String.rindex_opt filename '/', String.rindex_opt filename '\\' with
    | None, None -> 0
    | Some i, None | None, Some i -> i + 1
    | Some i, Some j -> max i j + 1
  in
  let name = String.sub filename start (String.length filename - start) in
  match String.rindex_opt name '.' with
  | None -> ""
  | Some i ->
    String.lowercase_ascii (String.sub name (i + 1) (String.length name - i - 1))
;;

let has_prefix_at ~at prefix s =
  String.length s >= at + String.length prefix
  && String.equal (String.sub s at (String.length prefix)) prefix
;;

let is_text bytes = String.is_valid_utf_8 bytes && not (String.contains bytes '\000')

let sniff ~filename bytes =
  let starts_with prefix = has_prefix_at ~at:0 prefix bytes in
  if starts_with "%PDF-"
  then Some pdf
  else if starts_with "\x89PNG\r\n\x1a\n"
  then Some png
  else if starts_with "\xff\xd8\xff"
  then Some jpeg
  else if starts_with "GIF87a" || starts_with "GIF89a"
  then Some gif
  else if starts_with "RIFF" && has_prefix_at ~at:8 "WEBP" bytes
  then Some webp
  else if
    (* A local file header, or the end-of-central-directory record that is all
       an empty archive has. *)
    starts_with "PK\x03\x04" || starts_with "PK\x05\x06"
  then (
    match filename_extension filename with
    | "docx" -> Some docx
    | "xlsx" -> Some xlsx
    | "pptx" -> Some pptx
    | _ -> Some zip)
  else if is_text bytes
  then (
    match filename_extension filename with
    | "txt" -> Some text_plain
    | "csv" -> Some text_csv
    | _ -> None)
  else None
;;
