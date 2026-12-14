(* The validation rules of Questionnaire.validate and Questionnaire.changes,
   shared with Questionnaires.answer. Questionnaires are built in memory: no
   database. *)

open Ask

(* base64 for file inputs: ask's dependencies are not visible here
   (implicit_transitive_deps false). Standard alphabet, padded. *)
let base64 data =
  let alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/" in
  let length = String.length data in
  let buffer = Buffer.create (((length + 2) / 3 * 4) + 1) in
  let byte i = if i < length then Char.code data.[i] else 0 in
  let rec loop i =
    if i < length
    then (
      let triple = (byte i lsl 16) lor (byte (i + 1) lsl 8) lor byte (i + 2) in
      let sextet n = alphabet.[(triple lsr (18 - (6 * n))) land 63] in
      Buffer.add_char buffer (sextet 0);
      Buffer.add_char buffer (sextet 1);
      Buffer.add_char buffer (if i + 1 < length then sextet 2 else '=');
      Buffer.add_char buffer (if i + 2 < length then sextet 3 else '=');
      loop (i + 3))
  in
  loop 0;
  Buffer.contents buffer
;;

let pdf_bytes size = "%PDF-" ^ String.make (size - 5) 'x'
let png_bytes = "\x89PNG\r\n\x1a\n" ^ String.make 32 '\x00'
let zip_bytes = "PK\x03\x04" ^ String.make 32 '\x00'
let pdf = "application/pdf"
let png = "image/png"
let docx = "application/vnd.openxmlformats-officedocument.wordprocessingml.document"

let file_kind ?(mime_types = [ pdf; png ]) ?(max_file_size_mb = 1) () =
  Question.Kind.File { mime_types; max_file_size_mb }
;;

let question ?(required = false) kind = Question.make ~required ~text:"Question" kind

let questionnaire items =
  let template =
    Template.create
      ~id:(Id.Template.create ())
      ~label:"template"
      (List.mapi (fun order (question, _) -> order, question) items)
  in
  let answers =
    List.filter_map
      (fun ((question : Question.t), answer) ->
         Option.map (fun answer -> question.id, answer) answer)
      items
  in
  Questionnaire.create ~id:(Id.Questionnaire.create ()) template answers
;;

let stored_file =
  Answer.File
    { storage_id = Id.Storage.create ()
    ; filename = "old.pdf"
    ; size = Some 10
    ; mime = Some pdf
    }
;;

type outcome = ((Id.Question.t * [ `Write | `Delete ]) list, Error.t) result

let outcome : outcome Alcotest.testable =
  let pp_change formatter = function
    | `Write -> Format.pp_print_string formatter "write"
    | `Delete -> Format.pp_print_string formatter "delete"
  in
  let equal_change a b =
    match a, b with
    | `Write, `Write | `Delete, `Delete -> true
    | `Write, `Delete | `Delete, `Write -> false
  in
  Alcotest.(
    result
      (list
         (pair
            (testable Id.Question.pp Id.Question.equal)
            (testable pp_change equal_change)))
      (testable Error.pp Error.equal))
;;

(* [changes] on a questionnaire of one question. *)
let single ?(required = `Listed) ?answer question input =
  Questionnaire.changes
    ~required
    (questionnaire [ question, answer ])
    [ question.id, input ]
;;

let rejected (question : Question.t) error : outcome =
  Error (Invalid_answers [ question.id, error ])
;;

let written (question : Question.t) : outcome = Ok [ question.id, `Write ]
let unchanged : outcome = Ok []
let text value = Answer_input.Text value

let file ?(filename = "document.pdf") data =
  Answer_input.File { filename; base64 = base64 data }
;;

let check_outcome name expected actual = Alcotest.check outcome name expected actual

(* Every kind of question, with a value it accepts and a stored answer. *)
let kinds =
  [ "text", Question.Kind.create_text (), Answer.Text "stored"
  ; "country", Question.Kind.Country { allow_other = false }, Answer.Text "CH"
  ; "select", Question.Kind.Select { options = [ "a"; "b" ] }, Answer.Text "a"
  ; "yes_no", Question.Kind.Yes_no, Answer.Text "Yes"
  ; "date", Question.Kind.Date, Answer.Text "1990-11-25"
  ; "year", Question.Kind.Year, Answer.Text "1999"
  ; "file", file_kind (), stored_file
  ]
;;

let matching =
  let open Alcotest in
  [ test_case "answer_by_id" `Quick (fun () ->
      (* Ids parsed from separate strings: only comparing contents matches them. *)
      let raw = "6f1c5e5e-9d5b-4bb4-9a2a-1f0c7e2d3a4b" in
      let id = Id.Question.of_string_exn (String.concat "" [ raw ]) in
      let question =
        Question.make ~id ~label:"Label" ~text:"Text" (Question.Kind.create_text ())
      in
      let input_id = Id.Question.of_string_exn (String.uppercase_ascii raw) in
      check_outcome
        "matched"
        (written question)
        (Questionnaire.changes
           ~required:`Listed
           (questionnaire [ question, None ])
           [ input_id, text "value" ]))
  ; test_case "duplicate_answer" `Quick (fun () ->
      let question = question (Question.Kind.create_text ()) in
      check_outcome
        "duplicate"
        (rejected question Duplicate_answer)
        (Questionnaire.changes
           ~required:`Listed
           (questionnaire [ question, None ])
           [ question.id, text "a"; question.id, text "b" ]))
  ; test_case "unknown_question" `Quick (fun () ->
      let question = question (Question.Kind.create_text ()) in
      let unknown = Id.Question.create () in
      check_outcome
        "unknown"
        (Error (Invalid_answers [ unknown, Unknown_question ]))
        (Questionnaire.changes
           ~required:`Listed
           (questionnaire [ question, None ])
           [ unknown, text "a" ]))
  ; test_case "all_errors_reported" `Quick (fun () ->
      let first = question Question.Kind.Year in
      let second = question ~required:true (Question.Kind.create_text ()) in
      let third = question (Question.Kind.Select { options = [ "a" ] }) in
      let fourth = question Question.Kind.Yes_no in
      let unknown_a = Id.Question.create () in
      let unknown_b = Id.Question.create () in
      check_outcome
        "every error, in question order, unknown questions last"
        (Error
           (Invalid_answers
              [ first.id, Invalid_year
              ; second.id, Required
              ; third.id, Not_an_option
              ; unknown_a, Unknown_question
              ; unknown_b, Unknown_question
              ]))
        (Questionnaire.changes
           ~required:`Except_files
           (questionnaire [ first, None; second, None; third, None; fourth, None ])
           [ unknown_a, text "x"
           ; third.id, text "c"
           ; fourth.id, text "Yes"
           ; unknown_b, text "y"
           ; first.id, text "abcd"
           ]))
  ; test_case "inputs_listed_in_any_order" `Quick (fun () ->
      let first = question (Question.Kind.create_text ()) in
      let second = question Question.Kind.Yes_no in
      check_outcome
        "changes in question order"
        (Ok [ first.id, `Write; second.id, `Write ])
        (Questionnaire.changes
           ~required:`Listed
           (questionnaire [ first, None; second, None ])
           [ second.id, text "No"; first.id, text "x" ]))
  ]
;;

(* User decision 6: a blank text changes nothing, for every kind. *)
let blanks =
  List.concat_map
    (fun (name, kind, stored) ->
       List.concat_map
         (fun blank ->
            let case label f =
              Alcotest.test_case (Printf.sprintf "%s_%s_%S" name label blank) `Quick f
            in
            [ case "required_unanswered" (fun () ->
                let question = question ~required:true kind in
                check_outcome
                  "required"
                  (rejected question Required)
                  (single question (text blank)))
            ; case "required_answered_keeps" (fun () ->
                let question = question ~required:true kind in
                check_outcome
                  "kept"
                  unchanged
                  (single ~answer:stored question (text blank)))
            ; case "optional_unanswered" (fun () ->
                check_outcome "no-op" unchanged (single (question kind) (text blank)))
            ; case "optional_answered_keeps" (fun () ->
                check_outcome
                  "kept"
                  unchanged
                  (single ~answer:stored (question kind) (text blank)))
            ])
         (* U+00A0 and U+3000 are white space, though String.trim keeps them. *)
         [ ""; "  "; "\t\n"; "\xc2\xa0"; " \xe3\x80\x80 " ])
    kinds
;;

let clears =
  List.concat_map
    (fun (name, kind, stored) ->
       let case label f = Alcotest.test_case (name ^ "_" ^ label) `Quick f in
       [ case "clear_required" (fun () ->
           let question = question ~required:true kind in
           check_outcome
             "required"
             (rejected question Required)
             (single ~answer:stored question Clear))
       ; case "clear_required_unanswered" (fun () ->
           let question = question ~required:true kind in
           check_outcome "required" (rejected question Required) (single question Clear))
       ; case "clear_optional_answered" (fun () ->
           let question = question kind in
           check_outcome
             "deleted"
             (Ok [ question.id, `Delete ])
             (single ~answer:stored question Clear))
       ; case "clear_optional_unanswered" (fun () ->
           check_outcome "no-op" unchanged (single (question kind) Clear))
       ])
    kinds
;;

let wrong_kind =
  let open Alcotest in
  let pdf_input = file (pdf_bytes 100) in
  List.filter_map
    (fun (name, kind, _) ->
       match kind with
       | Question.Kind.File _ -> None
       | _ ->
         Some
           (test_case ("file_for_" ^ name) `Quick (fun () ->
              let question = question kind in
              check_outcome
                "wrong kind"
                (rejected question Wrong_kind)
                (single question pdf_input))))
    kinds
  @ [ test_case "text_for_file_wrong_kind" `Quick (fun () ->
        let question = question (file_kind ()) in
        check_outcome
          "wrong kind"
          (rejected question Wrong_kind)
          (single question (text "x")))
    ]
;;

let text_answers =
  let open Alcotest in
  let text_kinds =
    List.filter (fun (name, _, _) -> not (String.equal name "file")) kinds
  in
  List.concat_map
    (fun (name, kind, _) ->
       [ test_case ("invalid_utf8_" ^ name) `Quick (fun () ->
           let question = question kind in
           check_outcome
             "encoding"
             (rejected question Invalid_encoding)
             (single question (text "\xff\xfe")))
       ; test_case ("nul_" ^ name) `Quick (fun () ->
           (* PostgreSQL would store the text cut at U+0000. *)
           let question = question kind in
           check_outcome
             "nul"
             (rejected question Invalid_encoding)
             (single question (text "Yes\000")))
       ; test_case ("too_long_" ^ name) `Quick (fun () ->
           let question = question kind in
           check_outcome
             "length"
             (rejected question (Too_long { max = 5000 }))
             (single question (text (String.make 5001 'a'))))
       ])
    text_kinds
  @ [ test_case "length_in_code_points" `Quick (fun () ->
        (* 5000 two-byte characters are 10000 bytes and still fit VARCHAR(5000). *)
        let question = question (Question.Kind.create_text ()) in
        let at_limit = String.concat "" (List.init 5000 (fun _ -> "\xc3\xa9")) in
        check_outcome
          "5000 code points"
          (written question)
          (single question (text at_limit));
        check_outcome
          "5001 code points"
          (rejected question (Too_long { max = 5000 }))
          (single question (text (at_limit ^ "e"))))
    ; test_case "four_byte_emoji" `Quick (fun () ->
        let question = question (Question.Kind.create_text ()) in
        check_outcome
          "emoji"
          (written question)
          (single question (text "\xf0\x9f\x98\x80")))
    ]
;;

let regexes =
  let open Alcotest in
  let accepts regex value () =
    let question = question (Question.Kind.create_text ~regex ()) in
    check_outcome value (written question) (single question (text value))
  in
  let rejects regex value () =
    let question = question (Question.Kind.create_text ~regex ()) in
    check_outcome value (rejected question Invalid_value) (single question (text value))
  in
  [ test_case "empty_regex_accepts_anything" `Quick (accepts "" " anything\n at all ")
  ; test_case "default_regex_accepts_non_blank" `Quick (accepts ".+" "x")
  ; test_case "default_regex_spans_lines" `Quick (accepts ".+" "first\nsecond")
  ; test_case "regex_anchored_suffix" `Quick (rejects "[0-9]+" "abc1")
  ; test_case "regex_anchored_prefix" `Quick (rejects "[0-9]+" "1abc")
  ; test_case "regex_match" `Quick (accepts "[0-9]+" "123")
  ; test_case "regex_alternation_anchored" `Quick (rejects "a|b" "ab")
    (* Regexes match per character, not per byte. *)
  ; test_case
      "class_of_umlauts"
      `Quick
      (accepts "[A-Za-z\xc3\xa4\xc3\xb6\xc3\xbc]+" "M\xc3\xbcller")
  ; test_case
      "class_member_is_one_character"
      `Quick
      (accepts "[\xc3\xa4\xc3\xb6\xc3\xbc]" "\xc3\xa4")
  ; test_case
      "class_rejects_other_non_ascii"
      `Quick
      (rejects "[\xc3\xa4\xc3\xb6]" "\xc3\xbc")
  ; test_case "dot_is_one_character" `Quick (accepts "." "\xc3\xa4")
  ; test_case "count_in_characters" `Quick (accepts ".{1,3}" "\xc3\xa4\xc3\xb6\xc3\xbc")
  ; test_case
      "count_in_characters_max"
      `Quick
      (rejects ".{1,3}" "\xc3\xa4\xc3\xb6\xc3\xbcx")
  ; test_case "quantified_non_ascii" `Quick (accepts "\xc3\xa4+" "\xc3\xa4\xc3\xa4")
  ; test_case
      "negated_class_non_ascii"
      `Quick
      (accepts "[^,]+" "\xc3\xbc\xe2\x82\xac\xf0\x9f\x98\x80")
  ; test_case "negated_class_excludes_named" `Quick (rejects "[^\xc3\xa4]" "\xc3\xa4")
  ; test_case "literal_non_ascii" `Quick (accepts "Z\xc3\xbcrich" "Z\xc3\xbcrich")
  ; test_case
      "literal_needs_same_character"
      `Quick
      (rejects "Z\xc3\xbcrich" "Z\xc3\xa4rich")
  ; test_case "word_class_non_ascii" `Quick (accepts "\\w+" "\xc3\xa9t\xc3\xa9")
  ; test_case "posix_class_non_ascii" `Quick (accepts "[[:alpha:]]+" "\xc3\xa9t\xc3\xa9")
  ; test_case "hyphen_member" `Quick (accepts "[\xc3\xa4-]+" "\xc3\xa4-")
  ; test_case "leading_bracket_member" `Quick (accepts "[]\xc3\xa4]+" "]\xc3\xa4")
  ; test_case "broken_stored_regex_no_raise" `Quick (fun () ->
      let question = question (Question.Kind.create_text ~regex:"(" ()) in
      check_outcome
        "broken"
        (rejected question Broken_definition)
        (single question (text "x")))
  ]
;;

let values =
  let open Alcotest in
  let accepts name kind value =
    test_case (Printf.sprintf "%s_accepts_%S" name value) `Quick (fun () ->
      let question = question kind in
      check_outcome value (written question) (single question (text value)))
  in
  let rejects name kind error value =
    test_case (Printf.sprintf "%s_rejects_%S" name value) `Quick (fun () ->
      let question = question kind in
      check_outcome value (rejected question error) (single question (text value)))
  in
  let country = Question.Kind.Country { allow_other = false } in
  let country_other = Question.Kind.Country { allow_other = true } in
  let select = Question.Kind.Select { options = [ "a"; "b c" ] } in
  [ accepts "country" country "CH"
  ; accepts "country" country "XK"
  ; rejects "country_name" country Unknown_country "Switzerland"
  ; rejects "country_name" country Unknown_country "T\xc3\xbcrkiye"
  ; rejects "country" country Unknown_country "Narnia"
  ; rejects "country" country Unknown_country "ch"
  ; rejects "country" country Unknown_country "CHE"
  ; rejects "country_without_other" country Unknown_country "other"
  ; accepts "country_with_other" country_other "other"
  ; accepts "country_with_other" country_other "CH"
  ; rejects "country_with_other" country_other Unknown_country "Other"
  ; accepts "select" select "a"
  ; accepts "select" select "b c"
  ; rejects "select" select Not_an_option "c"
  ; rejects "select" select Not_an_option "A"
  ; rejects "select" select Not_an_option " a"
  ; rejects
      "select_without_options"
      (Question.Kind.Select { options = [] })
      Broken_definition
      "a"
  ; accepts "yes_no" Question.Kind.Yes_no "Yes"
  ; accepts "yes_no" Question.Kind.Yes_no "No"
  ; rejects "yes_no" Question.Kind.Yes_no Not_yes_no "yes"
  ; rejects "yes_no" Question.Kind.Yes_no Not_yes_no "Yes "
  ; accepts "year" Question.Kind.Year "1000"
  ; accepts "year" Question.Kind.Year "1999"
  ; accepts "year" Question.Kind.Year "2999"
  ; rejects "year" Question.Kind.Year Invalid_year "0999"
  ; rejects "year" Question.Kind.Year Invalid_year "3000"
  ; rejects "year" Question.Kind.Year Invalid_year "999"
  ; rejects "year" Question.Kind.Year Invalid_year "19999"
  ; rejects "year" Question.Kind.Year Invalid_year "19a9"
  ; rejects "year" Question.Kind.Year Invalid_year "+999"
  ; accepts "date" Question.Kind.Date "1990-11-25"
  ; accepts "date" Question.Kind.Date "2020-02-29"
  ; accepts "date" Question.Kind.Date "1000-01-01"
  ; accepts "date" Question.Kind.Date "2999-12-31"
  ; rejects "date" Question.Kind.Date Invalid_date "2021-02-31"
  ; rejects "date" Question.Kind.Date Invalid_date "2021-02-29"
  ; rejects "date" Question.Kind.Date Invalid_date "2021-13-01"
  ; rejects "date" Question.Kind.Date Invalid_date "2021-00-10"
  ; rejects "date" Question.Kind.Date Invalid_date "2021-01-00"
  ; rejects "date" Question.Kind.Date Invalid_date "0999-01-01"
  ; rejects "date" Question.Kind.Date Invalid_date "3000-01-01"
  ; rejects "date" Question.Kind.Date Invalid_date "1990-1-25"
  ; rejects "date" Question.Kind.Date Invalid_date "1990/11/25"
  ; rejects "date" Question.Kind.Date Invalid_date "25.11.1990"
  ; rejects "date" Question.Kind.Date Invalid_date "1990-11-25 "
  ]
;;

let files =
  let open Alcotest in
  let megabyte = 1_000_000 in
  let file_question ?mime_types ?max_file_size_mb () =
    question (file_kind ?mime_types ?max_file_size_mb ())
  in
  [ test_case "file_size_boundary" `Quick (fun () ->
      let question = file_question () in
      check_outcome
        "exactly 1 MB"
        (written question)
        (single question (file (pdf_bytes megabyte)));
      check_outcome
        "1 byte over"
        (rejected question (File_too_large { max_bytes = megabyte }))
        (single question (file (pdf_bytes (megabyte + 1)))))
  ; test_case "oversize_rejected_before_decode" `Quick (fun () ->
      (* Not base64: decoding would give Invalid_base64. *)
      let question = file_question () in
      let base64 = String.make ((4 * ((megabyte + 2) / 3)) + 5) '!' in
      check_outcome
        "too large"
        (rejected question (File_too_large { max_bytes = megabyte }))
        (single question (File { filename = "big.pdf"; base64 })))
  ; test_case "invalid_base64" `Quick (fun () ->
      let question = file_question () in
      check_outcome
        "invalid"
        (rejected question Invalid_base64)
        (single question (File { filename = "x.pdf"; base64 = "%%%%" })))
  ; test_case "empty_file" `Quick (fun () ->
      let question = file_question () in
      check_outcome
        "empty"
        (rejected question Empty_file)
        (single question (File { filename = "x.pdf"; base64 = "" })))
  ; test_case "pdf_accepted" `Quick (fun () ->
      let question = file_question () in
      check_outcome "pdf" (written question) (single question (file (pdf_bytes 100))))
  ; test_case "png_named_pdf_rejected" `Quick (fun () ->
      let question = file_question ~mime_types:[ pdf ] () in
      check_outcome
        "png"
        (rejected question (Mime_not_allowed { detected = Some png; allowed = [ pdf ] }))
        (single question (file ~filename:"scan.pdf" png_bytes)))
  ; test_case "unknown_bytes_rejected" `Quick (fun () ->
      let question = file_question () in
      check_outcome
        "unknown"
        (rejected question (Mime_not_allowed { detected = None; allowed = [ pdf; png ] }))
        (single question (file ~filename:"x.pdf" "\x00\x01\x02\x03")))
  ; test_case "zip_as_docx" `Quick (fun () ->
      let question = file_question ~mime_types:[ docx ] () in
      check_outcome
        "docx"
        (written question)
        (single question (file ~filename:"letter.docx" zip_bytes)))
  ; test_case "zip_not_docx_by_name" `Quick (fun () ->
      let question = file_question ~mime_types:[ docx ] () in
      check_outcome
        "zip"
        (rejected
           question
           (Mime_not_allowed { detected = Some "application/zip"; allowed = [ docx ] }))
        (single question (file ~filename:"letter.zip" zip_bytes)))
  ; test_case "csv_accepted" `Quick (fun () ->
      let question = file_question ~mime_types:[ "text/csv" ] () in
      check_outcome
        "csv"
        (written question)
        (single question (file ~filename:"data.csv" "a,b\n\xc3\xa9,2\n")))
  ; test_case "csv_with_nul_rejected" `Quick (fun () ->
      let question = file_question ~mime_types:[ "text/csv" ] () in
      check_outcome
        "nul"
        (rejected
           question
           (Mime_not_allowed { detected = None; allowed = [ "text/csv" ] }))
        (single question (file ~filename:"data.csv" "a,b\x00\n")))
  ; test_case "new_file_replaces_stored" `Quick (fun () ->
      (* Files are copy-on-write: even the same bytes are a new file. *)
      let question = file_question () in
      check_outcome
        "write"
        (written question)
        (single ~answer:stored_file question (file (pdf_bytes 10))))
  ; test_case "file_without_mime_types_broken" `Quick (fun () ->
      let question = file_question ~mime_types:[] () in
      check_outcome
        "broken"
        (rejected question Broken_definition)
        (single question (file (pdf_bytes 10))))
  ; test_case "file_without_size_broken" `Quick (fun () ->
      let question = file_question ~max_file_size_mb:0 () in
      check_outcome
        "broken"
        (rejected question Broken_definition)
        (single question (file (pdf_bytes 10))))
  ]
;;

let unchanged_texts =
  let open Alcotest in
  [ test_case "unchanged_text_no_write" `Quick (fun () ->
      let question = question (Question.Kind.create_text ()) in
      check_outcome
        "same"
        unchanged
        (single ~answer:(Answer.Text "same") question (text "same")))
  ; test_case "changed_text_written" `Quick (fun () ->
      let question = question (Question.Kind.create_text ()) in
      check_outcome
        "different"
        (written question)
        (single ~answer:(Answer.Text "old") question (text "new")))
  ; test_case "text_over_legacy_file_written" `Quick (fun () ->
      let question = question (Question.Kind.create_text ()) in
      check_outcome
        "text replaces file"
        (written question)
        (single ~answer:stored_file question (text "new")))
  ]
;;

let required_modes =
  let open Alcotest in
  let text_question = question ~required:true (Question.Kind.create_text ()) in
  let file_question = question ~required:true (file_kind ()) in
  let optional = question (Question.Kind.create_text ()) in
  let unanswered =
    questionnaire [ text_question, None; file_question, None; optional, None ]
  in
  let answered =
    questionnaire
      [ text_question, Some (Answer.Text "x")
      ; file_question, Some stored_file
      ; optional, None
      ]
  in
  let inputs = [ optional.id, text "y" ] in
  let changes required questionnaire =
    Questionnaire.changes ~required questionnaire inputs
  in
  [ test_case "listed_checks_only_listed" `Quick (fun () ->
      check_outcome "listed" (written optional) (changes `Listed unanswered))
  ; test_case "except_files_reports_text" `Quick (fun () ->
      check_outcome
        "text missing"
        (rejected text_question Required)
        (changes `Except_files unanswered))
  ; test_case "required_all_reports_files" `Quick (fun () ->
      check_outcome
        "text and file missing"
        (Error
           (Invalid_answers [ text_question.id, Required; file_question.id, Required ]))
        (changes `All unanswered))
  ; test_case "required_answered_before" `Quick (fun () ->
      check_outcome "all answered" (written optional) (changes `All answered))
  ; test_case "required_answered_in_call" `Quick (fun () ->
      check_outcome
        "answered by this call"
        (Ok [ text_question.id, `Write; optional.id, `Write ])
        (Questionnaire.changes
           ~required:`Except_files
           unanswered
           [ optional.id, text "y"; text_question.id, text "x" ]))
  ]
;;

let validate =
  let open Alcotest in
  let result = result unit (testable Error.pp Error.equal) in
  [ test_case "validate_agrees_with_changes" `Quick (fun () ->
      let question = question ~required:true Question.Kind.Year in
      let questionnaire = questionnaire [ question, None ] in
      check
        result
        "ok"
        (Ok ())
        (Questionnaire.validate ~required:`All questionnaire [ question.id, text "1999" ]);
      check
        result
        "error"
        (Error (Invalid_answers [ question.id, Invalid_year ]))
        (Questionnaire.validate ~required:`All questionnaire [ question.id, text "99" ]))
  ]
;;

let () =
  Alcotest.run
    "validation"
    [ "matching", matching
    ; "blank", blanks
    ; "clear", clears
    ; "wrong_kind", wrong_kind
    ; "text", text_answers
    ; "regex", regexes
    ; "values", values
    ; "file", files
    ; "unchanged", unchanged_texts
    ; "required", required_modes
    ; "validate", validate
    ]
;;
