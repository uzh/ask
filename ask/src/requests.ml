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

(* Statements that write, and the locking reads that only writers take, need
   both rights. *)
let read = Needs.read
let write = Veins.Need.(Needs.read & Needs.write)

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

(* Templates *)

let template_probe =
  request
    ~needs:read
    (t2 Rows.template_id string -->* t2 Rows.template_id string)
    Sql.template_probe
;;

let template_probe_latest =
  request
    ~needs:write
    (t2 Rows.template_id string -->* t2 Rows.template_id string)
    Sql.template_probe_latest
;;

let template_insert =
  request ~needs:write (Rows.template_insert -->? int) Sql.template_insert
;;

let template_find =
  request ~needs:read (Rows.template_id -->* Rows.template_row) Sql.template_find
;;

let template_find_by_label =
  request ~needs:read (string -->* Rows.template_row) Sql.template_find_by_label
;;

let template_lock = request ~needs:write (Rows.template_id -->? int) Sql.template_lock

let question_probe =
  request ~needs:read (t3 Rows.question_id int int -->! t2 bool bool) Sql.question_probe
;;

let question_insert =
  request ~needs:write (Rows.question_insert -->! int) Sql.question_insert
;;

let mapping_insert = request ~needs:write (Rows.mapping -->. unit) Sql.mapping_insert

let mapping_find =
  request ~needs:read (t2 Rows.template_id Rows.question_id -->? int) Sql.mapping_find
;;

let mapping_set_required =
  request ~needs:write (t2 bool int -->. unit) Sql.mapping_set_required
;;

(* Questionnaires *)

let questionnaire_exists =
  request ~needs:read (Rows.questionnaire_id -->! bool) Sql.questionnaire_exists
;;

let questionnaire_insert =
  request
    ~needs:write
    (t2 Rows.questionnaire_id Rows.template_id -->? int)
    Sql.questionnaire_insert
;;

let load =
  bucketed (fun size ->
    request ~needs:read (Bucket.strings size -->* Rows.load) (Sql.load size))
;;

let load_locked =
  request ~needs:write (Rows.questionnaire_id -->* Rows.load) Sql.load_locked
;;

let questionnaire_lock =
  request ~needs:write (Rows.questionnaire_id -->? Rows.locked) Sql.questionnaire_lock
;;

let questionnaire_bump = request ~needs:write (int -->. unit) Sql.questionnaire_bump
let file_find = request ~needs:read (Rows.storage_id -->? Rows.file_owner) Sql.file_find
let answer_upsert = request ~needs:write (Rows.answer -->. unit) Sql.answer_upsert
let answer_delete = request ~needs:write (t3 int int int -->. unit) Sql.answer_delete

let questionnaires_lock =
  bucketed (fun size ->
    request ~needs:write (Bucket.strings size -->* int) (Sql.questionnaires_lock size))
;;

let questionnaires_release_files =
  bucketed (fun size ->
    request
      ~needs:write
      (Bucket.strings size -->* Rows.storage_id)
      (Sql.questionnaires_release_files size))
;;

let questionnaires_delete =
  bucketed (fun size ->
    request ~needs:write (Bucket.strings size -->. unit) (Sql.questionnaires_delete size))
;;

(* Storage ledger *)

let ledger_insert_pending =
  request ~needs:write (Rows.storage_id -->. unit) Sql.ledger_insert_pending
;;

let ledger_insert_released =
  request ~needs:write (Rows.storage_id -->. unit) Sql.ledger_insert_released
;;

let ledger_activate =
  bucketed (fun size ->
    request
      ~needs:write
      (Bucket.strings size -->* Rows.storage_id)
      (Sql.ledger_activate size))
;;

let ledger_delete_released =
  request ~needs:write (Rows.storage_id -->. unit) Sql.ledger_delete_released
;;

let ledger_claim_stale = request ~needs:write (int64 -->. unit) Sql.ledger_claim_stale
let ledger_released = request ~needs:read (int -->* Rows.storage_id) Sql.ledger_released
