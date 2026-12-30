(* The model without a database: ids, question definitions, templates,
   questionnaires, answers, countries, needs and error texts. *)

open Ask

let raw_id = "6f1c5e5e-9d5b-4bb4-9a2a-1f0c7e2d3a4b"
let question_id = Alcotest.testable Id.Question.pp Id.Question.equal

let definitions =
  Alcotest.(result unit (list (testable Error.Definition.pp Error.Definition.equal)))
;;

(* A pre-forking host forks after drawing ids: parent and child must not draw
   the same ones afterwards. *)
let distinct_after_fork create () =
  let (_ : string) = create () in
  let read_end, write_end = Unix.pipe () in
  match Unix.fork () with
  | 0 ->
    let channel = Unix.out_channel_of_descr write_end in
    output_string channel (create ());
    close_out channel;
    Unix._exit 0
  | child ->
    Unix.close write_end;
    let channel = Unix.in_channel_of_descr read_end in
    let from_child = In_channel.input_all channel in
    close_in channel;
    let (_ : int * Unix.process_status) = Unix.waitpid [] child in
    Alcotest.(check int) "child wrote an id" 36 (String.length from_child);
    Alcotest.(check bool) "distinct" false (String.equal from_child (create ()))
;;

let ids =
  let open Alcotest in
  [ test_case "round_trip" `Quick (fun () ->
      let id = Id.Template.create () in
      check
        (option (testable Id.Template.pp Id.Template.equal))
        "parsed"
        (Some id)
        (Id.Template.of_string (Id.Template.to_string id)))
  ; test_case "create_distinct" `Quick (fun () ->
      check
        bool
        "distinct"
        false
        (Id.Question.equal (Id.Question.create ()) (Id.Question.create ())))
  ; test_case
      "distinct_after_fork"
      `Quick
      (distinct_after_fork (fun () -> Id.Storage.(to_string (create ()))))
  ; test_case "row_ids_distinct_after_fork" `Quick (distinct_after_fork Row_id.create)
  ; test_case "any_case_lowercase_out" `Quick (fun () ->
      let id = Id.Question.of_string_exn (String.uppercase_ascii raw_id) in
      check string "lowercase" raw_id (Id.Question.to_string id);
      check string "show" raw_id (Id.Question.show id);
      check string "pp" raw_id (Format.asprintf "%a" Id.Question.pp id))
  ; test_case "ids_from_separate_strings_equal" `Quick (fun () ->
      (* Equal contents, different addresses. *)
      let a = Id.Question.of_string_exn (String.sub (raw_id ^ "x") 0 36) in
      let b =
        Id.Question.of_string_exn
          (String.concat "" [ String.sub raw_id 0 8; String.sub raw_id 8 28 ])
      in
      check question_id "equal" a b;
      check int "compare" 0 (Id.Question.compare a b))
  ; test_case "invalid_strings" `Quick (fun () ->
      List.iter
        (fun s -> check bool s true (Option.is_none (Id.Questionnaire.of_string s)))
        [ ""
        ; "not a uuid"
        ; raw_id ^ "x"
        ; raw_id ^ " "
        ; " " ^ raw_id
        ; String.concat "" (String.split_on_char '-' raw_id)
        ; "6f1c5e5e-9d5b-4bb4-9a2a-1f0c7e2d3a4g"
        ])
  ; test_case "of_string_exn_raises" `Quick (fun () ->
      match Id.Storage.of_string_exn "nope" with
      | _ -> fail "expected Invalid_argument"
      | exception Invalid_argument _ -> ())
  ; test_case "set_and_map" `Quick (fun () ->
      let a = Id.Question.of_string_exn raw_id in
      let b = Id.Question.of_string_exn (String.uppercase_ascii raw_id) in
      check int "set" 1 (Id.Question.Set.cardinal (Id.Question.Set.of_list [ a; b ]));
      check
        (option string)
        "map"
        (Some "x")
        (Id.Question.Map.find_opt b (Id.Question.Map.singleton a "x")))
  ]
;;

let questions =
  let open Alcotest in
  let text = Question.make ~text:"First name" (Question.Kind.create_text ()) in
  [ test_case "make_defaults" `Quick (fun () ->
      check bool "optional" false text.required;
      check (option string) "label" None text.label;
      check (option string) "help text" None text.help_text;
      check
        bool
        "fresh ids"
        false
        (Id.Question.equal text.id (Question.make ~text:"x" Question.Kind.Year).id))
  ; test_case "make_with_id" `Quick (fun () ->
      let id = Id.Question.of_string_exn raw_id in
      check question_id "id" id (Question.make ~id ~text:"x" Question.Kind.Date).id)
  ; test_case "create_text_defaults" `Quick (fun () ->
      check
        (testable Question.Kind.pp Question.Kind.equal)
        "kind"
        (Question.Kind.Text { default = None; regex = ".+" })
        (Question.Kind.create_text ()))
  ; test_case "create_others" `Quick (fun () ->
      let kind = testable Question.Kind.pp Question.Kind.equal in
      check
        kind
        "country"
        (Question.Kind.Country { allow_other = false })
        (Question.Kind.create_country ());
      check
        kind
        "country with other"
        (Question.Kind.Country { allow_other = true })
        (Question.Kind.create_country ~allow_other:true ());
      check
        kind
        "select"
        (Question.Kind.Select { options = [ "a"; "b" ] })
        (Question.Kind.create_select [ "a"; "b" ]);
      check
        kind
        "file"
        (Question.Kind.File { mime_types = [ "image/png" ]; max_file_size_mb = 2 })
        (Question.Kind.create_file ~mime_types:[ "image/png" ] ~max_file_size_mb:2))
  ; test_case "type_name" `Quick (fun () ->
      check
        (list string)
        "names"
        [ "text"; "country"; "select"; "y/n"; "date"; "file"; "year" ]
        (List.map
           Question.Kind.type_name
           [ Question.Kind.create_text ()
           ; Country { allow_other = true }
           ; Select { options = [ "a" ] }
           ; Yes_no
           ; Date
           ; File { mime_types = [ "application/pdf" ]; max_file_size_mb = 1 }
           ; Year
           ]))
  ; test_case "display_label" `Quick (fun () ->
      check string "text" "First name" (Question.display_label text);
      check
        string
        "label"
        "Name"
        (Question.display_label
           (Question.make ~label:"Name" ~text:"First name" Question.Kind.Year)))
  ; test_case "is_file" `Quick (fun () ->
      check bool "text" false (Question.is_file text);
      check
        bool
        "file"
        true
        (Question.is_file
           (Question.make
              ~text:"CV"
              (File { mime_types = [ "application/pdf" ]; max_file_size_mb = 1 }))))
  ; test_case "with_required" `Quick (fun () ->
      let required = Question.with_required true text in
      check bool "required" true required.required;
      check bool "original unchanged" false text.required;
      check question_id "same id" text.id required.id)
  ]
;;

let check_question ?label ?help_text kind expected =
  let question = Question.make ?label ?help_text ~text:"Text" kind in
  Alcotest.check definitions "check" expected (Question.check question)
;;

let repeat n s = String.concat "" (List.init n (fun _ -> s))
let e_acute = "\xc3\xa9"

let question_checks =
  let open Alcotest in
  let pdf = "application/pdf" in
  let file ?(mime_types = [ pdf ]) ?(max_file_size_mb = 1) () =
    Question.Kind.File { mime_types; max_file_size_mb }
  in
  let select options = Question.Kind.Select { options } in
  [ test_case "valid_kinds" `Quick (fun () ->
      List.iter
        (fun kind -> check_question kind (Ok ()))
        [ Question.Kind.create_text ()
        ; Question.Kind.create_text ~regex:"" ~default:"x" ()
        ; Question.Kind.create_text ~regex:"[0-9]{4}" ()
        ; Country { allow_other = false }
        ; select [ "a"; "b c" ]
        ; Yes_no
        ; Date
        ; Year
        ; file ~mime_types:Mime.supported ~max_file_size_mb:1024 ()
        ])
  ; test_case "empty_text" `Quick (fun () ->
      check
        definitions
        "blank"
        (Error [ Empty "text" ])
        (Question.check (Question.make ~text:"  " Question.Kind.Year)))
  ; test_case "too_long_text" `Quick (fun () ->
      check
        definitions
        "512"
        (Ok ())
        (Question.check (Question.make ~text:(repeat 512 e_acute) Question.Kind.Year));
      check
        definitions
        "513"
        (Error [ Too_long { field = "text"; max = 512 } ])
        (Question.check (Question.make ~text:(repeat 513 "a") Question.Kind.Year)))
  ; test_case "too_long_label" `Quick (fun () ->
      check_question ~label:(repeat 255 e_acute) Question.Kind.Year (Ok ());
      check_question
        ~label:(repeat 256 "a")
        Question.Kind.Year
        (Error [ Too_long { field = "label"; max = 255 } ]))
  ; test_case "too_long_help_text" `Quick (fun () ->
      check_question
        ~help_text:(repeat 513 "a")
        Question.Kind.Year
        (Error [ Too_long { field = "help_text"; max = 512 } ]))
  ; test_case "too_long_default" `Quick (fun () ->
      check_question
        (Question.Kind.create_text ~default:(repeat 513 "a") ())
        (Error [ Too_long { field = "default"; max = 512 } ]))
  ; test_case "too_long_regex" `Quick (fun () ->
      check_question
        (Question.Kind.create_text ~regex:(repeat 256 "a") ())
        (Error [ Too_long { field = "regex"; max = 255 } ]))
  ; test_case "invalid_utf8_text" `Quick (fun () ->
      check
        definitions
        "text"
        (Error [ Invalid_encoding "text" ])
        (Question.check (Question.make ~text:"\xff" Question.Kind.Year)))
  ; test_case "invalid_utf8_label" `Quick (fun () ->
      check_question ~label:"\xc3" Question.Kind.Year (Error [ Invalid_encoding "label" ]))
  ; test_case "invalid_regex" `Quick (fun () ->
      check_question
        (Question.Kind.create_text ~regex:"(" ())
        (Error [ Invalid_regex { regex = "("; reason = "syntax" } ]))
  ; test_case "nul_text" `Quick (fun () ->
      check
        definitions
        "text"
        (Error [ Invalid_encoding "text" ])
        (Question.check (Question.make ~text:"Text\000" Question.Kind.Year)))
  ; test_case "regex_non_ascii_range" `Quick (fun () ->
      let regex = "[\xc3\xa0-\xc3\xbf]" in
      check_question
        (Question.Kind.create_text ~regex ())
        (Error [ Invalid_regex { regex; reason = "range with a non-ASCII endpoint" } ]))
  ; test_case "regex_range_to_non_ascii" `Quick (fun () ->
      let regex = "[a-\xc3\xa4]" in
      check_question
        (Question.Kind.create_text ~regex ())
        (Error [ Invalid_regex { regex; reason = "range with a non-ASCII endpoint" } ]))
  ; test_case "regex_ascii_range_and_non_ascii" `Quick (fun () ->
      check_question (Question.Kind.create_text ~regex:"[a-z\xc3\xa4-]+" ()) (Ok ()))
  ; test_case "regex_named_characters_limit" `Quick (fun () ->
      let named n =
        let buffer = Buffer.create (2 * n) in
        for code = 0xC0 to 0xC0 + n - 1 do
          Buffer.add_utf_8_uchar buffer (Uchar.of_int code)
        done;
        "[" ^ Buffer.contents buffer ^ "]"
      in
      check_question (Question.Kind.create_text ~regex:(named 61) ()) (Ok ());
      let regex = named 62 in
      check_question
        (Question.Kind.create_text ~regex ())
        (Error
           [ Invalid_regex { regex; reason = "too many distinct non-ASCII characters" } ]))
  ; test_case "no_options" `Quick (fun () ->
      check_question (select []) (Error [ No_options ]))
  ; test_case "option_with_comma_rejected" `Quick (fun () ->
      check_question (select [ "a"; "b,c" ]) (Error [ Option_contains_comma "b,c" ]))
  ; test_case "duplicate_option" `Quick (fun () ->
      check_question (select [ "a"; "b"; "a"; "a" ]) (Error [ Duplicate_option "a" ]))
  ; test_case "option_not_trimmed" `Quick (fun () ->
      (* Stored options are read back trimmed. *)
      check_question (select [ "Yes "; "No" ]) (Error [ Option_not_trimmed "Yes " ]))
  ; test_case "options_equal_after_trimming" `Quick (fun () ->
      check_question (select [ "a"; " a" ]) (Error [ Option_not_trimmed " a" ]))
  ; test_case "empty_option" `Quick (fun () ->
      check_question (select [ "a"; " " ]) (Error [ Empty "options" ]))
  ; test_case "options_joined_too_long" `Quick (fun () ->
      (* 103 options of 9 characters and 102 commas: 1029 characters. *)
      let options = List.init 103 (fun i -> Printf.sprintf "option%03d" i) in
      check_question
        (select options)
        (Error [ Too_long { field = "options"; max = 1024 } ]))
  ; test_case "no_mime_types" `Quick (fun () ->
      check_question (file ~mime_types:[] ()) (Error [ No_mime_types ]))
  ; test_case "invalid_mime_type" `Quick (fun () ->
      check_question
        (file ~mime_types:[ "pdf"; "application/pdf,image/png" ] ())
        (Error [ Invalid_mime_type "pdf"; Invalid_mime_type "application/pdf,image/png" ]))
  ; test_case "unsupported_mime_type" `Quick (fun () ->
      check_question
        (file ~mime_types:[ "text/html" ] ())
        (Error [ Unsupported_mime_type "text/html" ]))
  ; test_case "duplicate_mime_type" `Quick (fun () ->
      check_question (file ~mime_types:[ pdf; pdf ] ()) (Error [ Duplicate_option pdf ]))
  ; test_case "max_file_size_range" `Quick (fun () ->
      check_question (file ~max_file_size_mb:0 ()) (Error [ Invalid_max_file_size 0 ]);
      check_question
        (file ~max_file_size_mb:1025 ())
        (Error [ Invalid_max_file_size 1025 ]))
  ; test_case "every_problem_reported" `Quick (fun () ->
      check
        definitions
        "all"
        (Error
           [ Empty "text"
           ; Invalid_encoding "label"
           ; No_mime_types
           ; Invalid_max_file_size 0
           ])
        (Question.check
           (Question.make
              ~label:"\xff"
              ~text:""
              (file ~mime_types:[] ~max_file_size_mb:0 ()))))
  ]
;;

let template_and_questionnaire =
  let open Alcotest in
  let first = Question.make ~required:true ~text:"First" (Question.Kind.create_text ()) in
  let second = Question.make ~text:"Second" Question.Kind.Year in
  let file =
    Question.make
      ~required:true
      ~text:"CV"
      (File { mime_types = [ "application/pdf" ]; max_file_size_mb = 1 })
  in
  let template =
    Template.create
      ~id:(Id.Template.create ())
      ~label:"Personal details"
      ~description:"About you"
      [ 5, file; 0, first; 2, second ]
  in
  let stored_file =
    Answer.File
      { storage_id = Id.Storage.of_string_exn raw_id
      ; filename = "cv.pdf"
      ; size = Some 3
      ; mime = Some "application/pdf"
      }
  in
  let questionnaire answers =
    Questionnaire.create ~id:(Id.Questionnaire.create ()) template answers
  in
  let ids questionnaire =
    List.map
      (fun (item : Questionnaire.Item.t) -> item.question.id)
      questionnaire.Questionnaire.items
  in
  [ test_case "template_sorted_by_order" `Quick (fun () ->
      check (list int) "orders" [ 0; 2; 5 ] (List.map fst template.questions))
  ; test_case "questionnaire_from_template" `Quick (fun () ->
      let questionnaire =
        questionnaire
          [ second.id, Answer.Text "1999"; Id.Question.create (), Answer.Text "x" ]
      in
      check string "label" "Personal details" questionnaire.label;
      check (option string) "description" (Some "About you") questionnaire.description;
      check
        (testable Id.Template.pp Id.Template.equal)
        "template"
        template.id
        questionnaire.template_id;
      check
        (list question_id)
        "question order"
        [ first.id; second.id; file.id ]
        (ids questionnaire);
      check
        (option string)
        "answer"
        (Some "1999")
        (Questionnaire.text second.id questionnaire);
      check (option string) "unanswered" None (Questionnaire.text first.id questionnaire))
  ; test_case "find_item" `Quick (fun () ->
      let questionnaire = questionnaire [] in
      check
        bool
        "known"
        true
        (Option.is_some (Questionnaire.find_item file.id questionnaire));
      check
        bool
        "unknown"
        true
        (Option.is_none (Questionnaire.find_item (Id.Question.create ()) questionnaire)))
  ; test_case "text_of_file_is_filename" `Quick (fun () ->
      check
        (option string)
        "filename"
        (Some "cv.pdf")
        (Questionnaire.text file.id (questionnaire [ file.id, stored_file ])))
  ; test_case "missing_required" `Quick (fun () ->
      let empty = questionnaire [] in
      check
        (list question_id)
        "all"
        [ first.id; file.id ]
        (Questionnaire.missing_required empty);
      check
        (list question_id)
        "except files"
        [ first.id ]
        (Questionnaire.missing_required ~except_files:true empty);
      check bool "incomplete" false (Questionnaire.is_complete empty);
      check
        bool
        "complete"
        true
        (Questionnaire.is_complete
           (questionnaire [ first.id, Answer.Text "x"; file.id, stored_file ])))
  ; test_case "with_submitted" `Quick (fun () ->
      let base = questionnaire [ first.id, Answer.Text "old"; file.id, stored_file ] in
      let overlaid =
        Questionnaire.with_submitted
          [ first.id, Answer_input.Clear
          ; second.id, Answer_input.Text "2000"
          ; file.id, Answer_input.File { filename = "new.pdf"; base64 = "" }
          ; Id.Question.create (), Answer_input.Text "ignored"
          ]
          base
      in
      check (option string) "cleared" None (Questionnaire.text first.id overlaid);
      check (option string) "text" (Some "2000") (Questionnaire.text second.id overlaid);
      check
        (option string)
        "file unchanged"
        (Some "cv.pdf")
        (Questionnaire.text file.id overlaid);
      check (list question_id) "same questions" (ids base) (ids overlaid))
  ]
;;

let answers =
  let open Alcotest in
  let input = testable Answer_input.pp Answer_input.equal in
  [ test_case "answer_text" `Quick (fun () ->
      check string "text" "hello" (Answer.text (Answer.Text "hello"));
      check
        string
        "file"
        "cv.pdf"
        (Answer.text
           (Answer.File
              { storage_id = Id.Storage.create ()
              ; filename = "cv.pdf"
              ; size = None
              ; mime = None
              })))
  ; test_case "answer_input_equal" `Quick (fun () ->
      check input "text" (Answer_input.Text "a") (Answer_input.Text "a");
      check bool "differs" false (Answer_input.equal (Text "a") Clear))
  ; test_case "answer_input_pp_hides_data" `Quick (fun () ->
      let show input = Format.asprintf "%a" Answer_input.pp input in
      check string "text" "<text, 6 chars>" (show (Text "secr\xc3\xa9t"));
      check
        string
        "file"
        "<file, 8 base64 chars>"
        (show (File { filename = "secret.pdf"; base64 = "c2VjcmV0" }));
      check string "clear" "<clear>" (show Clear))
  ]
;;

let countries =
  let open Alcotest in
  [ test_case "mem" `Quick (fun () ->
      check bool "code" true (Country.mem "CH");
      check bool "extra CLDR code" true (Country.mem "XK");
      check bool "lowercase code" false (Country.mem "ch");
      check bool "name" false (Country.mem "Switzerland");
      check bool "other" false (Country.mem Country.other))
  ; test_case "other" `Quick (fun () -> check string "value" "other" Country.other)
  ; test_case "list" `Quick (fun () ->
      check int "entries" 253 (List.length Country.all);
      check (pair string string) "first" ("AF", "Afghanistan") (List.hd Country.all);
      List.iter
        (fun (code, name) ->
           check bool code true (Country.mem code);
           check (option string) code (Some name) (Country.name code);
           check (option string) name (Some code) (Country.of_name name))
        Country.all)
  ; test_case "name" `Quick (fun () ->
      check (option string) "renamed" (Some "T\xc3\xbcrkiye") (Country.name "TR");
      check (option string) "unicode" (Some "\xc3\x85land Islands") (Country.name "AX");
      check (option string) "unknown" None (Country.name "ZZ");
      check (option string) "a name" None (Country.name "Switzerland"))
  ; test_case "of_name" `Quick (fun () ->
      check (option string) "current" (Some "CH") (Country.of_name "Switzerland");
      check (option string) "former TR" (Some "TR") (Country.of_name "Turkey");
      check
        (option string)
        "former TF"
        (Some "TF")
        (Country.of_name "French Southern Territories");
      check (option string) "case matters" None (Country.of_name "switzerland");
      check (option string) "a code" None (Country.of_name "CH");
      check (option string) "other" None (Country.of_name Country.other))
  ]
;;

let needs =
  let open Alcotest in
  [ test_case "names" `Quick (fun () ->
      check (list string) "read" [ "ask.read" ] (Veins.Need.names Needs.read);
      check (list string) "write" [ "ask.write" ] (Veins.Need.names Needs.write))
  ]
;;

(* Every answer error, with ask 0.2's text where 0.2 had one. *)
let all_messages : (Error.Answer.t * string) list =
  [ Required, "Required"
  ; Invalid_value, "Invalid value provided"
  ; Invalid_encoding, "Invalid value provided"
  ; Too_long { max = 5000 }, "Too long (max. 5000 characters)"
  ; Not_an_option, "Please select on of the options"
  ; Not_yes_no, "Please answer with 'Yes' or 'No'"
  ; Invalid_year, "Please enter a year in the format 1999"
  ; Invalid_date, "Please enter a date in the format 1990-11-25"
  ; Unknown_country, "Invalid value provided"
  ; Wrong_kind, "Invalid value provided"
  ; Unknown_question, "Invalid value provided"
  ; Duplicate_answer, "Answered twice"
  ; Empty_file, "The file is empty"
  ; Invalid_base64, "The file could not be read"
  ; File_too_large { max_bytes = 3_000_000 }, "Asset file size too big (max. 3 MB)"
  ; ( Mime_not_allowed { detected = Some "image/png"; allowed = [ "application/pdf" ] }
    , "Invalid value provided" )
  ; Broken_definition, "Invalid value provided"
  ]
;;

(* Whether [s] contains a dashed UUID, in any case. *)
let contains_uuid s =
  let is_hex = function
    | '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true
    | _ -> false
  in
  let matches_at start =
    String.length s - start >= 36
    && List.for_all
         (fun i ->
            let c = s.[start + i] in
            if i = 8 || i = 13 || i = 18 || i = 23 then Char.equal c '-' else is_hex c)
         (List.init 36 Fun.id)
  in
  List.exists matches_at (List.init (String.length s + 1) Fun.id)
;;

let messages =
  let open Alcotest in
  [ test_case "texts_of_0_2" `Quick (fun () ->
      List.iter
        (fun (error, expected) ->
           check string (Error.Answer.show error) expected (Error.Answer.message error))
        all_messages)
  ; test_case "messages_have_no_uuid" `Quick (fun () ->
      check bool "detector works" true (contains_uuid ("x" ^ raw_id ^ "y"));
      List.iter
        (fun (error, _) ->
           let message = Error.Answer.message error in
           check bool message false (contains_uuid message);
           (* ask 0.2's encoding was "<uuid>,<message>". *)
           check bool message false (String.contains message ','))
        all_messages)
  ]
;;

let limits =
  let open Alcotest in
  [ test_case "year_range" `Quick (fun () ->
      check (pair int int) "0.2's range" (1000, 2999) (Limits.year_min, Limits.year_max))
  ; test_case "columns" `Quick (fun () ->
      check
        (list int)
        "lengths"
        [ 255; 1024; 512; 255; 255; 1024; 5000; 255; 1024; 1_000_000 ]
        Limits.
          [ template_label
          ; template_description
          ; question_text
          ; question_label
          ; regex
          ; options_joined
          ; answer_text
          ; filename
          ; max_file_size_mb
          ; bytes_per_mb
          ])
  ]
;;

let () =
  Alcotest.run
    "model"
    [ "id", ids
    ; "question", questions
    ; "question_check", question_checks
    ; "questionnaire", template_and_questionnaire
    ; "answer", answers
    ; "country", countries
    ; "needs", needs
    ; "error_message", messages
    ; "limits", limits
    ]
;;
