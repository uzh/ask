open Caqti.Templater.T

type ('a, 'b, 'm, 'g) t = ('a, 'b, 'm, 'g) Veins.Request.t
  constraint 'm = [< `Zero | `One | `Many ]

type zero = [ `Zero ]
type one = [ `One ]

type zero_or_one =
  [ `Zero
  | `One
  ]

type many =
  [ `Zero
  | `One
  | `Many
  ]

type read = [ `Read ]

type write =
  [ `Read
  | `Write
  ]

(* Statements that write, and the locks that only writers take, need both
   rights. *)
let read = Ask.Needs.read
let write = Veins.Need.(Ask.Needs.read & Ask.Needs.write)

let request ~needs request_type sql =
  Veins.Request.create ~needs (Veins.Dialect.request Static request_type sql)
;;

(* One request per bucket size, all built here at module initialisation, so
   the SQL texts are fixed and each is prepared once per connection. *)
let bucketed make =
  let requests = List.map (fun size -> size, make size) Bucket.sizes in
  fun size ->
    match List.assoc_opt size requests with
    | Some request -> request
    | None -> invalid_arg "Requests: not a bucket size"
;;

(* Handlers *)

let handler_find =
  request ~needs:read (Rows.handler_id -->* Rows.handler_row) Sql.handler_find
;;

let handler_find_internal =
  request ~needs:read (int -->* Rows.handler_row) Sql.handler_find_internal
;;

let handler_find_by_member =
  request
    ~needs:read
    (t2 Rows.member_id string -->* Rows.handler_row)
    Sql.handler_find_by_member
;;

let handler_find_by_members =
  bucketed (fun size ->
    request
      ~needs:read
      (t2 string (Bucket.strings size) -->* Rows.handler_row)
      (Sql.handler_find_by_members size))
;;

let handler_find_by_questionnaire =
  request
    ~needs:read
    (Rows.questionnaire_id -->* Rows.handler_row)
    Sql.handler_find_by_questionnaire
;;

let handler_lock = request ~needs:write (Rows.handler_id -->? int) Sql.handler_lock

let handler_lock_by_member =
  request
    ~needs:write
    (t2 Rows.member_id string -->! t2 int Rows.handler_id)
    Sql.handler_lock_by_member
;;

let handler_ensure = request ~needs:write (Rows.handler_key -->. unit) Sql.handler_ensure

let handler_probe =
  request ~needs:read (Rows.handler_key -->* Rows.handler_key) Sql.handler_probe
;;

let handler_insert = request ~needs:write (Rows.handler_key -->? int) Sql.handler_insert
let handler_touch = request ~needs:write (int -->. unit) Sql.handler_touch
let handler_delete = request ~needs:write (int -->. unit) Sql.handler_delete

(* Templates and questionnaires *)

let templates_lock =
  bucketed (fun size ->
    request
      ~needs:write
      (Bucket.strings size -->* Rows.template_id)
      (Sql.templates_lock size))
;;

let questionnaires_lock =
  bucketed (fun size ->
    request
      ~needs:write
      (Bucket.strings size -->* Rows.locked_questionnaire)
      (Sql.questionnaires_lock size))
;;

let questionnaires_linked =
  bucketed (fun size ->
    request
      ~needs:read
      (Bucket.strings size -->* Rows.questionnaire_id)
      (Sql.questionnaires_linked size))
;;

(* Links *)

let link_insert = request ~needs:write (Rows.link -->. unit) Sql.link_insert
let link_relabel = request ~needs:write (t3 string int string -->. unit) Sql.link_relabel
let link_delete = request ~needs:write (t2 int string -->. unit) Sql.link_delete

(* Reads across members *)

let member_questionnaires =
  bucketed (fun size ->
    request
      ~needs:read
      (t3 string string (Bucket.strings size) -->* t2 Rows.member_id Rows.questionnaire_id)
      (Sql.member_questionnaires size))
;;

let text_answers =
  bucketed (fun size ->
    request
      ~needs:read
      (t3 string string (Bucket.strings size) -->* Rows.text_answer)
      (Sql.text_answers size))
;;
