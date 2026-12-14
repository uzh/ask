type file =
  { storage_id : Id.Storage.t
  ; filename : string
  ; size : int
  ; mime : string
  ; base64 : string
  }

type input =
  | Submitted of Answer_input.t
  | Uploaded of file

type change =
  | Set_text of string
  | Set_file of file
  | Remove

type planned =
  { question : Question.t
  ; current : Answer.t option
  ; change : change
  }

(* A stored regex is compiled once per call and question: a call has at most one
   input per question. A regex that doesn't compile is legacy data, reported as
   [Broken_definition] instead of raising. *)
let regex_matches regex value : (unit, Error.answer) result =
  if String.equal regex ""
  then Ok ()
  else (
    match Re.compile (Re.whole_string (Re.Perl.re ~opts:[ `Dotall ] regex)) with
    | re -> if Re.execp re value then Ok () else Error Error.Invalid_value
    | exception (Re.Perl.Parse_error | Re.Perl.Not_supported) ->
      Error Error.Broken_definition)
;;

let is_digit = function
  | '0' .. '9' -> true
  | _ -> false
;;

let year_in_range year = year >= Limits.year_min && year <= Limits.year_max

let is_year value =
  String.length value = 4
  && String.for_all is_digit value
  && year_in_range (int_of_string value)
;;

let date_shape =
  Re.(
    compile
      (whole_string
         (seq
            [ repn digit 4 (Some 4)
            ; char '-'
            ; repn digit 2 (Some 2)
            ; char '-'
            ; repn digit 2 (Some 2)
            ])))
;;

let is_date value =
  Re.execp date_shape value
  &&
  let number start length = int_of_string (String.sub value start length) in
  let year = number 0 4 in
  year_in_range year && Option.is_some (Ptime.of_date (year, number 5 2, number 8 2))
;;

let check_value (kind : Question.kind) value : (unit, Error.answer) result =
  match kind with
  | Text { regex; _ } -> regex_matches regex value
  | Country { allow_other } ->
    if Country.mem value || (allow_other && String.equal value Country.other)
    then Ok ()
    else Error Error.Unknown_country
  | Select { options = [] } -> Error Error.Broken_definition
  | Select { options } ->
    if List.exists (String.equal value) options then Ok () else Error Error.Not_an_option
  | Yes_no ->
    (match value with
     | "Yes" | "No" -> Ok ()
     | _ -> Error Error.Not_yes_no)
  | Year -> if is_year value then Ok () else Error Error.Invalid_year
  | Date -> if is_date value then Ok () else Error Error.Invalid_date
  | File _ -> Error Error.Wrong_kind
;;

(* The kind is checked first: text for a file question is the wrong kind whatever
   the text is. *)
let check_text (kind : Question.kind) value : (unit, Error.answer) result =
  match kind, Utf8.length value with
  | File _, _ -> Error Error.Wrong_kind
  | _, None -> Error Error.Invalid_encoding
  | _, Some length when length > Limits.answer_text ->
    Error (Error.Too_long { max = Limits.answer_text })
  | _, Some _ -> check_value kind value
;;

(* The definition of a file question, or why no file can be accepted for it. *)
let file_limits (kind : Question.kind) : (string list * int, Error.answer) result =
  match kind with
  | File { mime_types; max_file_size_mb } ->
    if List.is_empty mime_types || max_file_size_mb < 1
    then Error Error.Broken_definition
    else Ok (mime_types, max_file_size_mb * Limits.bytes_per_mb)
  | Text _ | Country _ | Select _ | Yes_no | Date | Year -> Error Error.Wrong_kind
;;

let ( let* ) = Result.bind

(* The longest base64 text that can decode to [max_bytes] bytes, with slack for
   padding. Anything longer is rejected before it is decoded. *)
let max_base64_length max_bytes = (4 * ((max_bytes + 2) / 3)) + 4

let check_file kind ~filename ~base64 : (file, Error.answer) result =
  let* mime_types, max_bytes = file_limits kind in
  if String.length base64 > max_base64_length max_bytes
  then Error (Error.File_too_large { max_bytes })
  else
    (* The decoder sihl-storage uses, so whatever ask accepts the host's
       storage can decode too. *)
    let* bytes =
      Base64.decode base64 |> Result.map_error (fun _ -> Error.Invalid_base64)
    in
    let size = String.length bytes in
    if size = 0
    then Error Error.Empty_file
    else if size > max_bytes
    then Error (Error.File_too_large { max_bytes })
    else (
      match Mime.sniff ~filename bytes with
      | Some mime when List.mem mime mime_types ->
        let storage_id = Id.Storage.create () in
        let filename =
          Sanitize.filename ~fallback:(Id.Storage.to_string storage_id) ~mime filename
        in
        Ok { storage_id; filename; size; mime; base64 }
      | detected -> Error (Error.Mime_not_allowed { detected; allowed = mime_types }))
;;

(* An uploaded file was checked against the definition loaded before the
   transaction; check it again against the one reloaded under the lock. *)
let check_uploaded kind file : (file, Error.answer) result =
  let* mime_types, max_bytes = file_limits kind in
  if file.size > max_bytes
  then Error (Error.File_too_large { max_bytes })
  else if not (List.mem file.mime mime_types)
  then Error (Error.Mime_not_allowed { detected = Some file.mime; allowed = mime_types })
  else Ok file
;;

let is_blank value = String.equal (String.trim value) ""

(* [Ok None] means the input changes nothing. *)
let decide (question : Question.t) current input : (change option, Error.answer) result =
  match input with
  | Submitted (Text value) when is_blank value ->
    if question.required && Option.is_none current then Error Error.Required else Ok None
  | Submitted Clear ->
    if question.required
    then Error Error.Required
    else Ok (Option.map (fun _ -> Remove) current)
  | Submitted (Text value) ->
    let* () = check_text question.kind value in
    (match current with
     | Some (Answer.Text stored) when String.equal stored value -> Ok None
     | Some _ | None -> Ok (Some (Set_text value)))
  | Submitted (File { filename; base64 }) ->
    let* file = check_file question.kind ~filename ~base64 in
    Ok (Some (Set_file file))
  | Uploaded file ->
    let* file = check_uploaded question.kind file in
    Ok (Some (Set_file file))
;;

let must_be_answered ~required (question : Question.t) =
  question.required
  &&
  match required with
  | `Listed -> false
  | `Except_files -> not (Question.is_file question)
  | `All -> true
;;

type slot =
  | One of input
  | Repeated

let changes ~required items inputs =
  let slots, order =
    List.fold_left
      (fun (slots, order) (id, input) ->
         match Id.Question.Map.find_opt id slots with
         | None -> Id.Question.Map.add id (One input) slots, id :: order
         | Some _ -> Id.Question.Map.add id Repeated slots, order)
      (Id.Question.Map.empty, [])
      inputs
  in
  let planned, errors =
    List.fold_left
      (fun (planned, errors) ((question : Question.t), current) ->
         let fail error = planned, (question.id, error) :: errors in
         match Id.Question.Map.find_opt question.id slots with
         | None ->
           if must_be_answered ~required question && Option.is_none current
           then fail Error.Required
           else planned, errors
         | Some Repeated -> fail Error.Duplicate_answer
         | Some (One input) ->
           (match decide question current input with
            | Ok None -> planned, errors
            | Ok (Some change) -> { question; current; change } :: planned, errors
            | Error error -> fail error))
      ([], [])
      items
  in
  let known =
    List.fold_left
      (fun known ((question : Question.t), _) -> Id.Question.Set.add question.id known)
      Id.Question.Set.empty
      items
  in
  let unknown =
    List.rev order
    |> List.filter (fun id -> not (Id.Question.Set.mem id known))
    |> List.map (fun id -> id, Error.Unknown_question)
  in
  match List.rev_append errors unknown with
  | [] -> Ok (List.rev planned)
  | errors -> Error errors
;;
