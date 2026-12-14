(* MIME syntax, the supported types, their extensions and sniffing from bytes. *)

open Ask

let pdf = "application/pdf"
let docx = "application/vnd.openxmlformats-officedocument.wordprocessingml.document"
let xlsx = "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet"
let pptx = "application/vnd.openxmlformats-officedocument.presentationml.presentation"
let zip = "PK\x03\x04" ^ String.make 26 '\x00'

let sniffs name ~filename bytes expected =
  Alcotest.test_case name `Quick (fun () ->
    Alcotest.(check (option string)) name expected (Mime.sniff ~filename bytes))
;;

let sniffing =
  [ sniffs "pdf" ~filename:"a.pdf" "%PDF-1.7\n..." (Some pdf)
  ; sniffs "pdf_named_txt" ~filename:"a.txt" "%PDF-1.7\n..." (Some pdf)
  ; sniffs "png" ~filename:"a.png" "\x89PNG\r\n\x1a\n\x00\x00" (Some "image/png")
  ; sniffs
      "png_named_pdf"
      ~filename:"scan.pdf"
      "\x89PNG\r\n\x1a\n\x00\x00"
      (Some "image/png")
  ; sniffs "jpeg" ~filename:"a.jpg" "\xff\xd8\xff\xe0\x00\x10JFIF" (Some "image/jpeg")
  ; sniffs "gif87" ~filename:"a.gif" "GIF87a\x01\x00" (Some "image/gif")
  ; sniffs "gif89" ~filename:"a.gif" "GIF89a\x01\x00" (Some "image/gif")
  ; sniffs "webp" ~filename:"a.webp" "RIFF\x10\x00\x00\x00WEBPVP8 " (Some "image/webp")
  ; sniffs "riff_not_webp" ~filename:"a.wav" "RIFF\x10\x00\x00\x00WAVEfmt " None
  ; sniffs "zip" ~filename:"a.zip" zip (Some "application/zip")
  ; sniffs
      "empty_zip"
      ~filename:"a.zip"
      ("PK\x05\x06" ^ String.make 18 '\x00')
      (Some "application/zip")
  ; sniffs "zip_as_docx" ~filename:"letter.docx" zip (Some docx)
  ; sniffs "zip_as_docx_upper" ~filename:"LETTER.DOCX" zip (Some docx)
  ; sniffs "zip_as_xlsx" ~filename:"sheet.xlsx" zip (Some xlsx)
  ; sniffs "zip_as_pptx" ~filename:"slides.pptx" zip (Some pptx)
  ; sniffs
      "zip_docx_in_path_only"
      ~filename:"x.docx/letter.zip"
      zip
      (Some "application/zip")
  ; sniffs "text_plain" ~filename:"notes.txt" "hello\n" (Some "text/plain")
  ; sniffs "text_csv_utf8" ~filename:"data.csv" "a,b\n\xc3\xa9,1\n" (Some "text/csv")
  ; sniffs "text_with_nul" ~filename:"notes.txt" "hel\x00lo" None
  ; sniffs "text_invalid_utf8" ~filename:"data.csv" "caf\xe9" None
  ; sniffs "text_other_extension" ~filename:"page.html" "<html></html>" None
  ; sniffs "text_no_extension" ~filename:"README" "hello" None
  ; sniffs "unknown_bytes" ~filename:"a.pdf" "\x00\x01\x02" None
  ; sniffs "empty" ~filename:"a.txt" "" (Some "text/plain")
  ; sniffs "short_pdf_prefix" ~filename:"a.pdf" "%PD" None
  ]
;;

let syntax =
  let open Alcotest in
  [ test_case "is_valid" `Quick (fun () ->
      List.iter
        (fun s -> check bool s true (Mime.is_valid s))
        [ pdf; "image/svg+xml"; "Text/CSV"; docx; "application/x-7z-compressed" ];
      List.iter
        (fun s -> check bool s false (Mime.is_valid s))
        [ ""
        ; "pdf"
        ; "application/"
        ; "/pdf"
        ; "application/pdf/x"
        ; "application/pdf; charset=utf-8"
        ; "application/pdf,image/png"
        ; "text/ plain"
        ; "-text/plain"
        ; "text/" ^ String.make 128 'a'
        ])
  ; test_case "supported_are_valid_with_extension" `Quick (fun () ->
      check int "count" 11 (List.length Mime.supported);
      List.iter
        (fun mime ->
           check bool mime true (Mime.is_valid mime);
           check bool mime true (Option.is_some (Mime.extension mime)))
        Mime.supported)
  ; test_case "extension" `Quick (fun () ->
      (* QLU's mime_to_ext answered "pdf" for everything (#19). *)
      check (option string) "pdf" (Some ".pdf") (Mime.extension pdf);
      check (option string) "png" (Some ".png") (Mime.extension "image/png");
      check (option string) "jpeg" (Some ".jpg") (Mime.extension "image/jpeg");
      check (option string) "docx" (Some ".docx") (Mime.extension docx);
      check (option string) "csv" (Some ".csv") (Mime.extension "text/csv");
      check (option string) "unknown" None (Mime.extension "text/html"))
  ]
;;

let () = Alcotest.run "mime" [ "sniff", sniffing; "syntax", syntax ]
