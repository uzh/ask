type kind =
  | Text of
      { default : string option
      ; regex : string
      }
  | Country of { allow_other : bool }
  | Select of { options : string list }
  | Yes_no
  | Date
  | File of
      { mime_types : string list
      ; max_file_size_mb : int
      }
  | Year
[@@deriving eq, show]

type t =
  { id : Id.Question.t
  ; label : string option
  ; help_text : string option
  ; text : string
  ; required : bool
  ; kind : kind
  }
[@@deriving eq, show]

let make ?(id = Id.Question.create ()) ?label ?help_text ?(required = false) ~text kind =
  { id; label; help_text; text; required; kind }
;;

let text_kind ?default ?(regex = ".+") () = Text { default; regex }

let type_name = function
  | Text _ -> "text"
  | Country _ -> "country"
  | Select _ -> "select"
  | Yes_no -> "y/n"
  | Date -> "date"
  | File _ -> "file"
  | Year -> "year"
;;

let display_label question = Option.value question.label ~default:question.text

let is_file question =
  match question.kind with
  | File _ -> true
  | Text _ | Country _ | Select _ | Yes_no | Date | Year -> false
;;

let with_required required question = { question with required }

(* The problems of one text field, at most one: an invalid encoding makes the
   length meaningless. *)
let check_text ~field ~max value : Error.definition list =
  match Utf8.length value with
  | None -> [ Error.Invalid_encoding field ]
  | Some length when length > max -> [ Error.Too_long { field; max } ]
  | Some _ -> []
;;

let check_optional ~field ~max = function
  | None -> []
  | Some value -> check_text ~field ~max value
;;

(* The same options as Validation, so that a regex accepted here can be
   validated against later. *)
let check_regex regex =
  match Re.Perl.re ~opts:[ `Dotall ] regex with
  | _ -> []
  | exception Re.Perl.Parse_error -> [ Error.Invalid_regex { regex; reason = "syntax" } ]
  | exception Re.Perl.Not_supported ->
    [ Error.Invalid_regex { regex; reason = "unsupported feature" } ]
;;

let duplicates entries =
  let rec loop seen reported = function
    | [] -> List.rev reported
    | entry :: rest ->
      if List.mem entry seen && not (List.mem entry reported)
      then loop seen (entry :: reported) rest
      else loop (entry :: seen) reported rest
  in
  loop [] [] entries
;;

(* Options and MIME types are stored comma-joined in one column. *)
let check_joined ~field entries =
  check_text ~field ~max:Limits.options_joined (String.concat "," entries)
;;

let check_options options =
  if List.is_empty options
  then [ Error.No_options ]
  else (
    let entry option =
      if String.equal (String.trim option) ""
      then [ Error.Empty "options" ]
      else if String.contains option ','
      then [ Error.Option_contains_comma option ]
      else []
    in
    List.concat_map entry options
    @ List.map (fun option -> Error.Duplicate_option option) (duplicates options)
    @ check_joined ~field:"options" options)
;;

let check_mime_types mime_types =
  if List.is_empty mime_types
  then [ Error.No_mime_types ]
  else (
    let entry mime =
      if not (Mime.is_valid mime)
      then [ Error.Invalid_mime_type mime ]
      else if not (List.mem mime Mime.supported)
      then [ Error.Unsupported_mime_type mime ]
      else []
    in
    List.concat_map entry mime_types
    @ List.map (fun mime -> Error.Duplicate_option mime) (duplicates mime_types)
    @ check_joined ~field:"mime_types" mime_types)
;;

let check_kind = function
  | Text { default; regex } ->
    check_optional ~field:"default" ~max:Limits.question_text default
    @
      (match check_text ~field:"regex" ~max:Limits.regex regex with
      | [] -> check_regex regex
      | errors -> errors)
  | Select { options } -> check_options options
  | File { mime_types; max_file_size_mb } ->
    check_mime_types mime_types
    @
    if max_file_size_mb < 1 || max_file_size_mb > Limits.max_file_size_mb
    then [ Error.Invalid_max_file_size max_file_size_mb ]
    else []
  | Country _ | Yes_no | Date | Year -> []
;;

let check question =
  let text =
    if String.equal (String.trim question.text) ""
    then [ Error.Empty "text" ]
    else check_text ~field:"text" ~max:Limits.question_text question.text
  in
  let errors =
    text
    @ check_optional ~field:"label" ~max:Limits.question_label question.label
    @ check_optional ~field:"help_text" ~max:Limits.question_text question.help_text
    @ check_kind question.kind
  in
  if List.is_empty errors then Ok () else Error errors
;;
