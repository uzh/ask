(* ask's SQL texts and IN-list buckets, without a database. [Sql] and [Bucket]
   are private to the library; dune copies their sources into this directory
   (see dune), so these are the very texts the library sends. *)

let dialects = [ Veins.Dialect.Mariadb, "mariadb"; Postgresql, "postgresql" ]

(* ask's texts and ask-integrator's, which dune copies here as
   Integrator_sql. *)
let all =
  Sql.all @ List.map (fun (name, sql) -> "integrator " ^ name, sql) Integrator_sql.all
;;

let render kind name (sql : Sql.t) =
  match sql kind with
  | text -> text
  | exception exn -> Alcotest.failf "%s does not render: %s" name (Printexc.to_string exn)
;;

let renders () =
  List.iter
    (fun (kind, dialect) ->
       List.iter
         (fun (name, sql) ->
            let text = render kind name sql in
            if String.equal (String.trim text) ""
            then Alcotest.failf "%s is empty on %s" name dialect;
            (* Caqti parses the text the same way when the request is first
               rendered for a connection. *)
            match Caqti.Template.Query.parse text with
            | _ -> ()
            | exception exn ->
              Alcotest.failf
                "%s does not parse on %s: %s"
                name
                dialect
                (Printexc.to_string exn))
         all)
    dialects
;;

(* Finding the lists a statement returns to the client. The texts are ask's
   own, written with upper-case keywords and without parentheses inside string
   literals, which keeps this scanner small. *)

let keyword_at s i keyword =
  let length = String.length keyword in
  let boundary j =
    j < 0
    || j >= String.length s
    ||
    match s.[j] with
    | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' -> false
    | _ -> true
  in
  i + length <= String.length s
  && String.equal (String.sub s i length) keyword
  && boundary (i - 1)
  && boundary (i + length)
;;

(* The first [keyword] at parenthesis depth 0 from [start]. *)
let find_top_level s ~start keyword =
  let rec scan i depth =
    if i >= String.length s
    then None
    else (
      match s.[i] with
      | '(' -> scan (i + 1) (depth + 1)
      | ')' -> scan (i + 1) (depth - 1)
      | _ when depth = 0 && keyword_at s i keyword -> Some i
      | _ -> scan (i + 1) depth)
  in
  scan start 0
;;

(* The SELECT list of a statement that is a SELECT, and the RETURNING list of
   any statement. The SELECT of an INSERT … SELECT feeds the insert and
   returns nothing. *)
let returned_lists text =
  let text = String.trim text in
  let select =
    if keyword_at text 0 "SELECT"
    then (
      let start = String.length "SELECT" in
      let stop =
        Option.value (find_top_level text ~start "FROM") ~default:(String.length text)
      in
      [ String.sub text start (stop - start) ])
    else []
  in
  let returning =
    match find_top_level text ~start:0 "RETURNING" with
    | Some i -> [ String.sub text i (String.length text - i) ]
    | None -> []
  in
  select @ returning
;;

(* Removes every parenthesised group that starts with SELECT: a subquery's
   columns are not returned. *)
let without_subqueries s =
  let buffer = Buffer.create (String.length s) in
  let rec skip i depth =
    if i >= String.length s
    then i
    else (
      match s.[i] with
      | '(' -> skip (i + 1) (depth + 1)
      | ')' -> if depth = 1 then i + 1 else skip (i + 1) (depth - 1)
      | _ -> skip (i + 1) depth)
  in
  let rec copy i =
    if i < String.length s
    then
      if
        s.[i] = '('
        && keyword_at
             (String.trim (String.sub s (i + 1) (String.length s - i - 1)))
             0
             "SELECT"
      then copy (skip i 0)
      else (
        Buffer.add_char buffer s.[i];
        copy (i + 1))
  in
  copy 0;
  Buffer.contents buffer
;;

(* The dialect's select fragment with any column in place of the field. *)
let wrapped kind =
  let marker = "\000" in
  let field = Re.(rep1 (alt [ wordc; char '.' ])) in
  let parts =
    String.split_on_char
      marker.[0]
      (Veins.Dialect.uuid_select_fragment kind ~field:marker)
  in
  let rec interleave = function
    | [] -> []
    | [ last ] -> [ Re.str last ]
    | part :: rest -> Re.str part :: field :: interleave rest
  in
  Re.compile (Re.seq (interleave parts))
;;

let uuid_column =
  Re.(
    compile
      (seq
         [ bow
         ; opt (seq [ rep1 wordc; char '.' ])
         ; alt [ str "uuid"; str "storage_handle"; str "storage_id"; str "member_uuid" ]
         ; eow
         ]))
;;

(* The UUID columns a statement returns unwrapped. *)
let unwrapped kind text =
  List.concat_map
    (fun list ->
       let list = Re.replace_string (wrapped kind) ~by:"<wrapped>" list in
       Re.matches uuid_column (without_subqueries list))
    (returned_lists text)
;;

let checker_finds_unwrapped () =
  List.iter
    (fun (kind, dialect) ->
       let check expected text =
         Alcotest.(check (list string))
           (dialect ^ ": " ^ text)
           expected
           (unwrapped kind text)
       in
       let select = Veins.Dialect.uuid_select_fragment kind in
       check [ "uuid" ] "SELECT uuid, label FROM ask_templates";
       check [ "a.storage_handle" ] "SELECT a.text, a.storage_handle FROM ask_answers a";
       check
         [ "storage_id" ]
         "DELETE FROM ask_storage_ledger WHERE storage_id = ? RETURNING storage_id";
       check
         []
         (Printf.sprintf
            "SELECT %s, label FROM ask_templates WHERE uuid = ?"
            (select ~field:"uuid"));
       check
         []
         "SELECT EXISTS (SELECT 1 FROM ask_questions WHERE uuid = ?) FROM ask_templates";
       check [] "INSERT INTO t (storage_id) SELECT a.storage_handle FROM ask_answers a")
    dialects
;;

let sql_uuid_columns_wrapped () =
  List.iter
    (fun (kind, dialect) ->
       List.iter
         (fun (name, sql) ->
            match unwrapped kind (render kind name sql) with
            | [] -> ()
            | columns ->
              Alcotest.failf
                "%s returns unwrapped UUID columns on %s: %s"
                name
                dialect
                (String.concat ", " columns))
         all)
    dialects
;;

let count ~sub s = List.length (Re.matches (Re.compile (Re.str sub)) s)

let in_list_lengths () =
  List.iter
    (fun (kind, dialect) ->
       let placeholder = Veins.Dialect.uuid_value_fragment kind "?" in
       List.iter
         (fun size ->
            Alcotest.(check int)
              (Printf.sprintf "%s, %d ids" dialect size)
              size
              (count ~sub:placeholder (Sql.in_list kind size));
            Alcotest.(check int)
              (Printf.sprintf "load on %s, %d ids" dialect size)
              size
              (count ~sub:"?" (Sql.load size kind)))
         Bucket.sizes)
    dialects
;;

let ids n = List.init n (Printf.sprintf "id%d")
let chunk_lengths ids = List.map List.length (Bucket.chunks ids)

let bucket_sizes () =
  let check name expected ids =
    Alcotest.(check (list int)) name expected (chunk_lengths ids)
  in
  check "none" [] [];
  check "1" [ 1 ] (ids 1);
  check "2" [ 4 ] (ids 2);
  check "4" [ 4 ] (ids 4);
  check "5" [ 16 ] (ids 5);
  check "16" [ 16 ] (ids 16);
  check "17" [ 64 ] (ids 17);
  check "64" [ 64 ] (ids 64);
  check "65" [ 64; 1 ] (ids 65);
  check "130" [ 64; 64; 4 ] (ids 130)
;;

let bucket_padding_and_order () =
  Alcotest.(check (list (list string)))
    "duplicates dropped, order kept, padded with the first id"
    [ [ "b"; "a"; "c"; "b" ] ]
    (Bucket.chunks [ "b"; "a"; "b"; "c"; "a" ]);
  let chunks = Bucket.chunks (ids 65) in
  Alcotest.(check (list string))
    "the second chunk holds the 65th id"
    [ "id64" ]
    (List.nth chunks 1);
  Alcotest.(check (list string)) "every id once, in order" (ids 65) (List.concat chunks)
;;

let () =
  Alcotest.run
    "sql"
    [ ( "sql"
      , [ Alcotest.test_case "every text renders and parses" `Quick renders
        ; Alcotest.test_case
            "the checker finds unwrapped columns"
            `Quick
            checker_finds_unwrapped
        ; Alcotest.test_case "sql_uuid_columns_wrapped" `Quick sql_uuid_columns_wrapped
        ; Alcotest.test_case "IN lists have one placeholder per id" `Quick in_list_lengths
        ] )
    ; ( "bucket"
      , [ Alcotest.test_case "chunk sizes" `Quick bucket_sizes
        ; Alcotest.test_case "padding and order" `Quick bucket_padding_and_order
        ] )
    ]
;;
