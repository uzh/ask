let sizes = [ 1; 4; 16; 64 ]
let max = 64

let dedup ids =
  let seen = Hashtbl.create (List.length ids) in
  List.filter
    (fun id ->
       if Hashtbl.mem seen id
       then false
       else (
         Hashtbl.add seen id ();
         true))
    ids
;;

let pad = function
  | [] -> []
  | first :: _ as chunk ->
    let length = List.length chunk in
    let size = List.find (fun size -> size >= length) sizes in
    chunk @ List.init (size - length) (fun _ -> first)
;;

let chunks ids =
  let rec split acc current count = function
    | [] -> List.rev (if List.is_empty current then acc else List.rev current :: acc)
    | id :: rest ->
      if count = max
      then split (List.rev current :: acc) [ id ] 1 rest
      else split acc (id :: current) (count + 1) rest
  in
  List.map pad (split [] [] 0 (dedup ids))
;;

let rec strings n : string list Caqti.Template.Row_type.t =
  let module T = Caqti.Template.Row_type in
  let wrong_length = Error "wrong number of ids for the IN list" in
  if n < 1
  then invalid_arg "Bucket.strings"
  else if n = 1
  then
    T.custom
      ~encode:(function
        | [ id ] -> Ok id
        | _ -> wrong_length)
      ~decode:(fun id -> Ok [ id ])
      T.string
  else
    T.custom
      ~encode:(function
        | id :: rest -> Ok (id, rest)
        | [] -> wrong_length)
      ~decode:(fun (id, rest) -> Ok (id :: rest))
      (T.t2 T.string (strings (n - 1)))
;;
