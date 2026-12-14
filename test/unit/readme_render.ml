(* Prints README.md with each of its ocaml code blocks replaced by the region of
   readme_example.ml at the same position. The runtest rule in this directory
   diffs the output against README.md, so a README whose code drifts from the
   compiled example fails the tests, and [dune promote] copies the example's
   code into the README. *)

let begin_marker = "(* README begin *)"
let end_marker = "(* README end *)"
let fence_open = "```ocaml"
let fence_close = "```"

let fail fmt =
  Printf.ksprintf
    (fun message ->
       prerr_endline ("readme_render: " ^ message);
       exit 1)
    fmt
;;

let read_lines path = In_channel.with_open_text path In_channel.input_lines
let is_blank line = String.trim line = ""

(* Blank lines at either end of a region are layout of the example file, not
   part of the code the README shows. *)
let trim_blank_lines lines =
  let drop_leading lines =
    let rec loop = function
      | line :: rest when is_blank line -> loop rest
      | lines -> lines
    in
    loop lines
  in
  lines |> drop_leading |> List.rev |> drop_leading |> List.rev
;;

let regions example lines =
  let rec outside regions = function
    | [] -> List.rev regions
    | line :: rest when String.equal line begin_marker -> inside regions [] rest
    | line :: _ when String.equal line end_marker ->
      fail "%s: %S without %S" example end_marker begin_marker
    | _ :: rest -> outside regions rest
  and inside regions region = function
    | [] -> fail "%s: %S without %S" example begin_marker end_marker
    | line :: rest when String.equal line end_marker ->
      outside (trim_blank_lines (List.rev region) :: regions) rest
    | line :: _ when String.equal line begin_marker ->
      fail "%s: nested %S" example begin_marker
    | line :: rest -> inside regions (line :: region) rest
  in
  outside [] lines
;;

let render ~readme ~example =
  let regions = regions example (read_lines example) in
  let output = Buffer.create 65536 in
  let add line =
    Buffer.add_string output line;
    Buffer.add_char output '\n'
  in
  let rec text regions = function
    | [] ->
      if not (List.is_empty regions)
      then
        fail
          "%s has %d region(s) more than %s has ocaml blocks"
          example
          (List.length regions)
          readme
    | line :: rest when String.equal line fence_open ->
      (match regions with
       | [] -> fail "%s has more ocaml blocks than %s has regions" readme example
       | region :: regions ->
         add line;
         List.iter add region;
         code regions rest)
    | line :: rest ->
      add line;
      text regions rest
  and code regions = function
    | [] -> fail "%s: an ocaml block is not closed" readme
    | line :: rest when String.equal line fence_close ->
      add line;
      text regions rest
    | _ :: rest -> code regions rest
  in
  text regions (read_lines readme);
  Buffer.contents output
;;

let () =
  match Sys.argv with
  | [| _; readme; example |] -> print_string (render ~readme ~example)
  | _ -> fail "usage: readme_render README.md readme_example.ml"
;;
