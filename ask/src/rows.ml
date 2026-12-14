module T = Caqti.Template.Row_type
open Veins.Caqti_encoders

let src = Logs.Src.create "ask.rows" ~doc:"ask: decoding stored rows"

module Log = (val Logs.src_log src : Logs.LOG)

(* Row types of results never bind parameters, and those of parameters never
   decode a result. *)
let read_only _ = Error "read-only row type"
let write_only _ = Error "write-only row type"

let id (type a) (module M : Id.S with type t = a) : a T.t =
  T.custom
    ~encode:(fun id -> Ok (M.to_string id))
    ~decode:(fun s ->
      match M.of_string s with
      | Some id -> Ok id
      | None -> Error "not a dashed UUID")
    T.string
;;

let template_id = id (module Id.Template)
let question_id = id (module Id.Question)
let questionnaire_id = id (module Id.Questionnaire)
let storage_id = id (module Id.Storage)

type question =
  { mapping : int
  ; order : int
  ; question : Question.t
  }

(* Options and MIME types are stored comma-joined. Splitting tolerates legacy
   data: blanks around a piece and empty pieces are dropped. *)
let split = function
  | None -> []
  | Some joined ->
    String.split_on_char ',' joined
    |> List.map String.trim
    |> List.filter (fun piece -> not (String.equal piece ""))
;;

let kind
      ~(id : Id.Question.t)
      ~type_name
      ~default
      ~regex
      ~max_file_size_mb
      ~mime_types
      ~options
      ~allow_other
  : Question.kind
  =
  match type_name with
  | "text" -> Text { default; regex }
  | "country" -> Country { allow_other }
  | "select" -> Select { options = split options }
  | "y/n" -> Yes_no
  | "date" -> Date
  | "year" -> Year
  | "file" ->
    File
      { mime_types = split mime_types
      ; max_file_size_mb = Option.value max_file_size_mb ~default:0
      }
  | _ ->
    Log.warn (fun m ->
      m "question %a has an unknown type; it is read as a text question" Id.Question.pp id);
    Text { default; regex }
;;

let question =
  custom
    ~encode:read_only
    ~decode:
      (fun
        ( mapping
        , ( order
          , ( id
            , ( label
              , ( help_text
                , ( text
                  , ( required
                    , ( default
                      , ( regex
                        , ( type_name
                          , (max_file_size_mb, (mime_types, (options, (allow_other, ()))))
                          ) ) ) ) ) ) ) ) ) ) ->
      match mapping, order, id, text with
      | Some mapping, Some order, Some id, Some text ->
        let kind =
          kind
            ~id
            ~type_name
            ~default
            ~regex
            ~max_file_size_mb
            ~mime_types
            ~options
            ~allow_other
        in
        Ok
          (Some
             { mapping; order; question = { id; label; help_text; text; required; kind } })
      | _ -> Ok None)
    Schema.
      [ T.option T.int
      ; T.option T.int
      ; T.option question_id
      ; T.option T.string
      ; T.option T.string
      ; T.option T.string
      ; T.bool
      ; T.option T.string
      ; T.string
      ; T.string
      ; T.option T.int
      ; T.option T.string
      ; T.option T.string
      ; T.bool
      ]
;;

type template_row =
  { template : Id.Template.t
  ; label : string
  ; description : string option
  ; question : question option
  }

let template_row =
  custom
    ~encode:read_only
    ~decode:(fun (template, (label, (description, (question, ())))) ->
      Ok { template; label; description; question })
    Schema.[ template_id; T.string; T.option T.string; question ]
;;

type header =
  { internal_id : int
  ; internal_template : int
  ; version : int
  ; questionnaire : Id.Questionnaire.t
  ; template : Id.Template.t
  ; label : string
  ; description : string option
  }

let header =
  custom
    ~encode:read_only
    ~decode:
      (fun
        ( internal_id
        , ( internal_template
          , (version, (questionnaire, (template, (label, (description, ()))))) ) ) ->
      Ok
        { internal_id
        ; internal_template
        ; version
        ; questionnaire
        ; template
        ; label
        ; description
        })
    Schema.
      [ T.int; T.int; T.int; questionnaire_id; template_id; T.string; T.option T.string ]
;;

(* A file whose metadata is missing (rows copied from QLU without a storage
   handle row) is still a file: its name falls back to its storage id. *)
let file ~storage_id ~filename ~size ~mime : Answer.file =
  { storage_id
  ; filename = Option.value filename ~default:(Id.Storage.to_string storage_id)
  ; size
  ; mime
  }
;;

let answer_columns =
  custom
    ~encode:read_only
    ~decode:(fun (text, (storage_id, (filename, (size, (mime, ()))))) ->
      Ok
        (match storage_id, text with
         | Some storage_id, _ ->
           Some (Answer.File (file ~storage_id ~filename ~size ~mime))
         | None, Some text -> Some (Answer.Text text)
         | None, None -> None))
    Schema.
      [ T.option T.string
      ; T.option storage_id
      ; T.option T.string
      ; T.option T.int
      ; T.option T.string
      ]
;;

type load =
  { header : header
  ; question : question option
  ; answer : Answer.t option
  }

(* The check runs on the whole row, because the answer columns alone don't
   know the question's kind. *)
let warn_on_mismatch (question : question option) (answer : Answer.t option) =
  match question, answer with
  | Some { question; _ }, Some answer ->
    (match Question.is_file question, answer with
     | true, Text _ ->
       Log.warn (fun m ->
         m "file question %a has a text answer" Id.Question.pp question.id)
     | false, File _ ->
       Log.warn (fun m ->
         m "non-file question %a has a file answer" Id.Question.pp question.id)
     | true, File _ | false, Text _ -> ())
  | None, Some _ | _, None -> ()
;;

let load =
  T.custom
    ~encode:read_only
    ~decode:(fun (header, question, answer) ->
      warn_on_mismatch question answer;
      Ok { header; question; answer })
    (T.t3 header question answer_columns)
;;

type locked =
  { id : int
  ; template : int
  ; version : int
  }

let locked =
  T.custom
    ~encode:read_only
    ~decode:(fun (id, template, version) -> Ok { id; template; version })
    (T.t3 T.int T.int T.int)
;;

type file_owner =
  { questionnaire : Id.Questionnaire.t
  ; question : Id.Question.t
  ; file : Answer.file
  }

let file_owner =
  custom
    ~encode:read_only
    ~decode:
      (fun
        (questionnaire, (question, (storage_id, (filename, (size, (mime, ())))))) ->
      Ok { questionnaire; question; file = file ~storage_id ~filename ~size ~mime })
    Schema.
      [ questionnaire_id
      ; question_id
      ; storage_id
      ; T.option T.string
      ; T.option T.int
      ; T.option T.string
      ]
;;

let template_insert = T.t3 template_id T.string (T.option T.string)

let question_insert =
  custom
    ~encode:(fun ({ id; text; label; help_text; kind; required = _ } : Question.t) ->
      let default, regex, max_file_size_mb, mime_types, options, allow_other =
        match kind with
        | Text { default; regex } -> default, Some regex, None, None, None, false
        | Country { allow_other } -> None, None, None, None, None, allow_other
        | Select { options } ->
          None, None, None, None, Some (String.concat "," options), false
        | File { mime_types; max_file_size_mb } ->
          ( None
          , None
          , Some max_file_size_mb
          , Some (String.concat "," mime_types)
          , None
          , false )
        | Yes_no | Date | Year -> None, None, None, None, None, false
      in
      Ok
        Data.
          [ id
          ; text
          ; label
          ; help_text
          ; default
          ; regex
          ; Question.type_name kind
          ; max_file_size_mb
          ; mime_types
          ; options
          ; allow_other
          ])
    ~decode:write_only
    Schema.
      [ question_id
      ; T.string
      ; T.option T.string
      ; T.option T.string
      ; T.option T.string
      ; T.option T.string
      ; T.string
      ; T.option T.int
      ; T.option T.string
      ; T.option T.string
      ; T.bool
      ]
;;

type mapping =
  { template : int
  ; question : int
  ; order : int
  ; required : bool
  }

let mapping =
  custom
    ~encode:(fun (uuid, { template; question; order; required }) ->
      Ok Data.[ uuid; template; question; order; required ])
    ~decode:write_only
    Schema.[ T.string; T.int; T.int; T.int; T.bool ]
;;

type value =
  | Text of string
  | File of
      { storage_id : Id.Storage.t
      ; filename : string
      ; size : int
      ; mime : string
      }

type answer =
  { questionnaire : int
  ; template : int
  ; mapping : int
  ; value : value
  }

let answer =
  custom
    ~encode:(fun (uuid, { questionnaire; template; mapping; value }) ->
      let text, storage_id, filename, size, mime =
        match value with
        | Text text -> Some text, None, None, None, None
        | File { storage_id; filename; size; mime } ->
          None, Some storage_id, Some filename, Some size, Some mime
      in
      Ok
        Data.
          [ uuid
          ; questionnaire
          ; template
          ; mapping
          ; text
          ; storage_id
          ; filename
          ; size
          ; mime
          ])
    ~decode:write_only
    Schema.
      [ T.string
      ; T.int
      ; T.int
      ; T.int
      ; T.redacted (T.option T.string)
      ; T.option storage_id
      ; T.redacted (T.option T.string)
      ; T.option T.int
      ; T.option T.string
      ]
;;
