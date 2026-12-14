(* Filenames from clients, and labels. *)

open Ask

let pdf = "application/pdf"
let fallback = "6f1c5e5e-9d5b-4bb4-9a2a-1f0c7e2d3a4b"

let sanitises ?(mime = pdf) name raw expected =
  Alcotest.test_case name `Quick (fun () ->
    Alcotest.(check string) name expected (Sanitize.filename ~fallback ~mime raw))
;;

let code_points s =
  let rec loop index count =
    if index >= String.length s
    then count
    else
      loop (index + Uchar.utf_decode_length (String.get_utf_8_uchar s index)) (count + 1)
  in
  loop 0 0
;;

let filenames =
  [ sanitises "plain" "report.pdf" "report.pdf"
  ; sanitises "unicode_kept" "Lebenslauf M\xc3\xbcller.pdf" "Lebenslauf M\xc3\xbcller.pdf"
  ; sanitises "path_traversal" "../../x" "x.pdf"
  ; sanitises "windows_path" "C:\\Users\\me\\cv.pdf" "cv.pdf"
  ; sanitises "cr_lf" "a\r\nSet-Cookie: x.pdf" "aSet-Cookie x.pdf"
  ; sanitises "quotes_and_specials" "\"a'<b>|c*?;d\".pdf" "abcd.pdf"
  ; sanitises "control_characters" "a\x00b\x07c\x7f.pdf" "abc.pdf"
  ; sanitises "c1_control" "a\xc2\x85b.pdf" "ab.pdf"
  ; sanitises "bidi_override" "cv\xe2\x80\xaefdp.exe" "cvfdp.exe.pdf"
  ; sanitises "invalid_utf8_dropped" "caf\xe9.pdf" "caf.pdf"
  ; sanitises "trim_blanks_and_dots" " . report.pdf . " "report.pdf"
  ; sanitises "invoice_pdf_exe" "invoice.pdf.exe" "invoice.pdf.exe.pdf"
  ; sanitises "no_extension" "report" "report.pdf"
  ; sanitises "extension_case" "REPORT.PDF" "REPORT.PDF"
  ; sanitises ~mime:"image/jpeg" "jpeg_alias" "photo.jpeg" "photo.jpeg"
  ; sanitises ~mime:"image/jpeg" "jpg" "photo.jpg" "photo.jpg"
  ; sanitises ~mime:"image/png" "wrong_image_extension" "photo.jpg" "photo.jpg.png"
  ; sanitises
      ~mime:"application/x-unknown"
      "unknown_mime_keeps_name"
      "data.bin"
      "data.bin"
  ; sanitises "empty_uses_fallback" "" (fallback ^ ".pdf")
  ; sanitises "only_dots_uses_fallback" " ..  . " (fallback ^ ".pdf")
  ; sanitises "only_dropped_uses_fallback" "\"<>|" (fallback ^ ".pdf")
  ; sanitises "directory_only_uses_fallback" "docs/" (fallback ^ ".pdf")
  ; sanitises ~mime:"application/x-unknown" "fallback_without_extension" "" fallback
  ; Alcotest.test_case "overlong_keeps_extension" `Quick (fun () ->
      let raw = String.concat "" (List.init 300 (fun _ -> "\xc3\xa9")) ^ ".pdf" in
      let result = Sanitize.filename ~fallback ~mime:pdf raw in
      Alcotest.(check int) "code points" 255 (code_points result);
      Alcotest.(check bool) "extension" true (String.ends_with ~suffix:".pdf" result);
      Alcotest.(check bool) "valid UTF-8" true (String.is_valid_utf_8 result))
  ; Alcotest.test_case "overlong_appended_extension" `Quick (fun () ->
      let result = Sanitize.filename ~fallback ~mime:pdf (String.make 400 'a' ^ ".exe") in
      Alcotest.(check int) "length" 255 (String.length result);
      Alcotest.(check bool) "extension" true (String.ends_with ~suffix:".pdf" result))
  ; Alcotest.test_case "short_name_untouched" `Quick (fun () ->
      let raw = String.make 251 'a' ^ ".pdf" in
      Alcotest.(check string) "255" raw (Sanitize.filename ~fallback ~mime:pdf raw))
  ]
;;

let labels =
  [ Alcotest.test_case "label_trims" `Quick (fun () ->
      Alcotest.(check string)
        "trimmed"
        "personal details"
        (Sanitize.label "  personal details \n"))
  ; Alcotest.test_case "label_keeps_inner_and_case" `Quick (fun () ->
      Alcotest.(check string) "kept" "A  b" (Sanitize.label "A  b"))
  ]
;;

let () = Alcotest.run "sanitize" [ "filename", filenames; "label", labels ]
