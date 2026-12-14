module Kind = struct
  type t =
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

  let create_text ?default ?(regex = ".+") () = Text { default; regex }
  let create_country ?(allow_other = false) () = Country { allow_other }
  let create_select options = Select { options }
  let create_file ~mime_types ~max_file_size_mb = File { mime_types; max_file_size_mb }

  let type_name = function
    | Text _ -> "text"
    | Country _ -> "country"
    | Select _ -> "select"
    | Yes_no -> "y/n"
    | Date -> "date"
    | File _ -> "file"
    | Year -> "year"
  ;;
end

type t =
  { id : Id.Question.t
  ; label : string option
  ; help_text : string option
  ; text : string
  ; required : bool
  ; kind : Kind.t
  }
[@@deriving eq, show]

let make ?(id = Id.Question.create ()) ?label ?help_text ?(required = false) ~text kind =
  { id; label; help_text; text; required; kind }
;;

let display_label question = Option.value question.label ~default:question.text

let is_file question =
  match question.kind with
  | File _ -> true
  | Text _ | Country _ | Select _ | Yes_no | Date | Year -> false
;;

let with_required required question = { question with required }

(* At most one problem: with an invalid encoding the length means nothing. *)
let check_text ~field ~max value : Error.Definition.t list =
  match Utf8.length value with
  | None -> [ Error.Definition.Invalid_encoding field ]
  | Some length when length > max -> [ Error.Definition.Too_long { field; max } ]
  | Some _ -> []
;;

let check_optional ~field ~max = function
  | None -> []
  | Some value -> check_text ~field ~max value
;;

(* Compiled as Validation compiles it, so an accepted regex can be matched
   later. *)
let check_regex regex =
  match Regex.compile regex with
  | Ok (_ : Regex.t) -> []
  | Error reason -> [ Error.Definition.Invalid_regex { regex; reason } ]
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
  then [ Error.Definition.No_options ]
  else (
    let entry option =
      if String.equal (String.trim option) ""
      then [ Error.Definition.Empty "options" ]
      else if String.contains option ','
      then [ Error.Definition.Option_contains_comma option ]
      else if not (String.equal (String.trim option) option)
      then [ Error.Definition.Option_not_trimmed option ]
      else []
    in
    List.concat_map entry options
    @ List.map
        (fun option -> Error.Definition.Duplicate_option option)
        (duplicates options)
    @ check_joined ~field:"options" options)
;;

let check_mime_types mime_types =
  if List.is_empty mime_types
  then [ Error.Definition.No_mime_types ]
  else (
    let entry mime =
      if not (Mime.is_valid mime)
      then [ Error.Definition.Invalid_mime_type mime ]
      else if not (List.mem mime Mime.supported)
      then [ Error.Definition.Unsupported_mime_type mime ]
      else []
    in
    List.concat_map entry mime_types
    @ List.map
        (fun mime -> Error.Definition.Duplicate_option mime)
        (duplicates mime_types)
    @ check_joined ~field:"mime_types" mime_types)
;;

let check_kind : Kind.t -> Error.Definition.t list = function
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
    then [ Error.Definition.Invalid_max_file_size max_file_size_mb ]
    else []
  | Country _ | Yes_no | Date | Year -> []
;;

let check question =
  let text =
    if String.equal (String.trim question.text) ""
    then [ Error.Definition.Empty "text" ]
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
