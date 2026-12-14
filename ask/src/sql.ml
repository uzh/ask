type t = Veins.Dialect.kind -> string

let select kind field = Veins.Dialect.uuid_select_fragment kind ~field
let value kind = Veins.Dialect.uuid_value_fragment kind "?"

let now : Veins.Dialect.kind -> string = function
  | Mariadb -> "CURRENT_TIMESTAMP(6)"
  | Postgresql -> "CURRENT_TIMESTAMP"
;;

let in_list kind n = String.concat ", " (List.init n (fun _ -> value kind))

(* Templates *)

let template_probe kind =
  Printf.sprintf
    "SELECT %s, label FROM ask_templates WHERE uuid = %s OR label = ?"
    (select kind "uuid")
    (value kind)
;;

(* After an insert found the id or label taken: a locking read returns the
   latest committed rows, also on MariaDB, whose plain reads keep the
   transaction's first snapshot and would miss the row that took it. *)
let template_probe_latest (kind : Veins.Dialect.kind) =
  template_probe kind
  ^
  match kind with
  | Mariadb -> " LOCK IN SHARE MODE"
  | Postgresql -> " FOR SHARE"
;;

let template_insert (kind : Veins.Dialect.kind) =
  let insert =
    Printf.sprintf
      "INSERT INTO ask_templates (uuid, label, description) VALUES (%s, ?, ?)"
      (value kind)
  in
  match kind with
  | Mariadb -> insert ^ " RETURNING id"
  | Postgresql -> insert ^ " ON CONFLICT DO NOTHING RETURNING id"
;;

(* The question columns of the template and questionnaire reads. The mapping
   and question are one LEFT JOIN operand, so a template without questions
   still gives a row. NULLs in nullable columns read as QLU read them. *)
let question_columns kind =
  Printf.sprintf
    "m.id, m.question_order, %s, q.label, q.help_text, q.text, COALESCE(m.required, \
     FALSE), q.default_value, COALESCE(q.validation_regex, '.+'), \
     COALESCE(q.question_type, 'text'), q.max_file_size_mb, q.mime_types, \
     q.possible_options, COALESCE(q.allow_other, FALSE)"
    (select kind "q.uuid")
;;

let questions_join =
  "LEFT JOIN (ask_template_question_mappings m JOIN ask_questions q ON q.id = \
   m.ask_question) ON m.ask_template = t.id"
;;

let template_find_where kind ~where =
  Printf.sprintf
    "SELECT %s, t.label, t.description, %s FROM ask_templates t %s WHERE %s ORDER BY \
     m.question_order"
    (select kind "t.uuid")
    (question_columns kind)
    questions_join
    where
;;

let template_find kind =
  template_find_where kind ~where:(Printf.sprintf "t.uuid = %s" (value kind))
;;

let template_find_by_label kind = template_find_where kind ~where:"t.label = ?"

let template_lock kind =
  Printf.sprintf "SELECT id FROM ask_templates WHERE uuid = %s FOR UPDATE" (value kind)
;;

let question_probe kind =
  Printf.sprintf
    "SELECT EXISTS (SELECT 1 FROM ask_questions WHERE uuid = %s), EXISTS (SELECT 1 FROM \
     ask_template_question_mappings WHERE ask_template = ? AND question_order = ?)"
    (value kind)
;;

let question_insert kind =
  Printf.sprintf
    "INSERT INTO ask_questions (uuid, text, label, help_text, default_value, \
     validation_regex, question_type, max_file_size_mb, mime_types, possible_options, \
     allow_other) VALUES (%s, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?) RETURNING id"
    (value kind)
;;

let mapping_insert kind =
  Printf.sprintf
    "INSERT INTO ask_template_question_mappings (uuid, ask_template, ask_question, \
     question_order, required) VALUES (%s, ?, ?, ?, ?)"
    (value kind)
;;

let mapping_find kind =
  Printf.sprintf
    "SELECT m.id FROM ask_template_question_mappings m JOIN ask_templates t ON t.id = \
     m.ask_template JOIN ask_questions q ON q.id = m.ask_question WHERE t.uuid = %s AND \
     q.uuid = %s"
    (value kind)
    (value kind)
;;

let mapping_set_required kind =
  Printf.sprintf
    "UPDATE ask_template_question_mappings SET required = ?, updated = %s WHERE id = ?"
    (now kind)
;;

(* Questionnaires *)

let questionnaire_exists kind =
  Printf.sprintf
    "SELECT EXISTS (SELECT 1 FROM ask_questionnaires WHERE uuid = %s)"
    (value kind)
;;

let questionnaire_insert kind =
  Printf.sprintf
    "INSERT INTO ask_questionnaires (uuid, ask_template) SELECT %s, id FROM \
     ask_templates WHERE uuid = %s RETURNING id"
    (value kind)
    (value kind)
;;

let load_where kind ~where =
  Printf.sprintf
    "SELECT qn.id, qn.ask_template, qn.version, %s, %s, t.label, t.description, %s, \
     a.text, %s, a.asset_filename, a.asset_size, a.asset_mime FROM ask_questionnaires qn \
     JOIN ask_templates t ON t.id = qn.ask_template %s LEFT JOIN ask_answers a ON \
     a.ask_questionnaire = qn.id AND a.ask_template = qn.ask_template AND \
     a.ask_template_question_mapping = m.id WHERE %s ORDER BY qn.id, m.question_order"
    (select kind "qn.uuid")
    (select kind "t.uuid")
    (question_columns kind)
    (select kind "a.storage_handle")
    questions_join
    where
;;

let load n kind =
  load_where kind ~where:(Printf.sprintf "qn.uuid IN (%s)" (in_list kind n))
;;

(* Only for the rare reload after a stale plain read (see the interface):
   on MariaDB this locking read takes shared next-key locks on the answers'
   unique index, gaps included, which [answer_upsert]'s inserts into other
   questionnaires can wait on. *)
let load_locked (kind : Veins.Dialect.kind) =
  let load = load_where kind ~where:(Printf.sprintf "qn.uuid = %s" (value kind)) in
  match kind with
  | Mariadb -> load ^ " LOCK IN SHARE MODE"
  | Postgresql -> load
;;

let questionnaire_lock kind =
  Printf.sprintf
    "SELECT id, ask_template, version FROM ask_questionnaires WHERE uuid = %s FOR UPDATE"
    (value kind)
;;

let questionnaire_bump kind =
  Printf.sprintf
    "UPDATE ask_questionnaires SET version = version + 1, updated = %s WHERE id = ?"
    (now kind)
;;

let file_find kind =
  Printf.sprintf
    "SELECT %s, %s, %s, a.asset_filename, a.asset_size, a.asset_mime FROM ask_answers a \
     JOIN ask_questionnaires qn ON qn.id = a.ask_questionnaire JOIN \
     ask_template_question_mappings m ON m.id = a.ask_template_question_mapping JOIN \
     ask_questions q ON q.id = m.ask_question WHERE a.storage_handle = %s"
    (select kind "qn.uuid")
    (select kind "q.uuid")
    (select kind "a.storage_handle")
    (value kind)
;;

(* The guard on [updated] keeps the timestamp of an answer that didn't change.
   MariaDB applies the assignments left to right, so [updated] is assigned
   first, while [ask_answers.text] still holds the stored value. *)
let answer_upsert (kind : Veins.Dialect.kind) =
  let insert =
    Printf.sprintf
      "INSERT INTO ask_answers (uuid, ask_questionnaire, ask_template, \
       ask_template_question_mapping, text, storage_handle, asset_filename, asset_size, \
       asset_mime) VALUES (%s, ?, ?, ?, ?, %s, ?, ?, ?)"
      (value kind)
      (value kind)
  in
  match kind with
  | Mariadb ->
    insert
    ^ " ON DUPLICATE KEY UPDATE updated = IF(ask_answers.text <=> VALUES(text) AND \
       ask_answers.storage_handle <=> VALUES(storage_handle), ask_answers.updated, \
       CURRENT_TIMESTAMP(6)), text = VALUES(text), storage_handle = \
       VALUES(storage_handle), asset_filename = VALUES(asset_filename), asset_size = \
       VALUES(asset_size), asset_mime = VALUES(asset_mime)"
  | Postgresql ->
    insert
    ^ " ON CONFLICT (ask_questionnaire, ask_template, ask_template_question_mapping) DO \
       UPDATE SET text = EXCLUDED.text, storage_handle = EXCLUDED.storage_handle, \
       asset_filename = EXCLUDED.asset_filename, asset_size = EXCLUDED.asset_size, \
       asset_mime = EXCLUDED.asset_mime, updated = CURRENT_TIMESTAMP WHERE \
       ask_answers.text IS DISTINCT FROM EXCLUDED.text OR ask_answers.storage_handle IS \
       DISTINCT FROM EXCLUDED.storage_handle"
;;

(* By the full unique key: with the questionnaire and mapping only, MariaDB
   may scan a prefix of the key, or the mapping's index across every
   questionnaire, and lock each row it passes, the gaps between them and the
   row after them, which belongs to another questionnaire. *)
let answer_delete (_ : Veins.Dialect.kind) =
  "DELETE FROM ask_answers WHERE ask_questionnaire = ? AND ask_template = ? AND \
   ask_template_question_mapping = ?"
;;

let questionnaires_lock n kind =
  Printf.sprintf
    "SELECT id FROM ask_questionnaires WHERE uuid IN (%s) FOR UPDATE"
    (in_list kind n)
;;

let questionnaires_release_files n kind =
  Printf.sprintf
    "INSERT INTO ask_storage_ledger (storage_id, state) SELECT a.storage_handle, \
     'released' FROM ask_answers a JOIN ask_questionnaires qn ON qn.id = \
     a.ask_questionnaire WHERE qn.uuid IN (%s) AND a.storage_handle IS NOT NULL \
     RETURNING %s"
    (in_list kind n)
    (select kind "storage_id")
;;

let questionnaires_delete n kind =
  Printf.sprintf "DELETE FROM ask_questionnaires WHERE uuid IN (%s)" (in_list kind n)
;;

(* Storage ledger *)

let ledger_insert ~state kind =
  Printf.sprintf
    "INSERT INTO ask_storage_ledger (storage_id, state) VALUES (%s, '%s')"
    (value kind)
    state
;;

let ledger_insert_pending = ledger_insert ~state:"pending"
let ledger_insert_released = ledger_insert ~state:"released"

let ledger_activate n kind =
  Printf.sprintf
    "DELETE FROM ask_storage_ledger WHERE storage_id IN (%s) AND state = 'pending' \
     RETURNING %s"
    (in_list kind n)
    (select kind "storage_id")
;;

let ledger_delete_released kind =
  Printf.sprintf
    "DELETE FROM ask_storage_ledger WHERE storage_id = %s AND state = 'released'"
    (value kind)
;;

let ledger_claim_stale (kind : Veins.Dialect.kind) =
  let cutoff =
    match kind with
    | Mariadb -> "CURRENT_TIMESTAMP(6) - INTERVAL ? MICROSECOND"
    | Postgresql -> "CURRENT_TIMESTAMP - ? * INTERVAL '1 microsecond'"
  in
  Printf.sprintf
    "UPDATE ask_storage_ledger SET state = 'released', updated = %s WHERE state = \
     'pending' AND created < %s"
    (now kind)
    cutoff
;;

let ledger_released kind =
  Printf.sprintf
    "SELECT %s FROM ask_storage_ledger WHERE state = 'released' ORDER BY id LIMIT ?"
    (select kind "storage_id")
;;

let all =
  let bucketed name sql =
    List.map (fun n -> Printf.sprintf "%s %d" name n, sql n) Bucket.sizes
  in
  [ "template_probe", template_probe
  ; "template_probe_latest", template_probe_latest
  ; "template_insert", template_insert
  ; "template_find", template_find
  ; "template_find_by_label", template_find_by_label
  ; "template_lock", template_lock
  ; "question_probe", question_probe
  ; "question_insert", question_insert
  ; "mapping_insert", mapping_insert
  ; "mapping_find", mapping_find
  ; "mapping_set_required", mapping_set_required
  ; "questionnaire_exists", questionnaire_exists
  ; "questionnaire_insert", questionnaire_insert
  ; "load_locked", load_locked
  ; "questionnaire_lock", questionnaire_lock
  ; "questionnaire_bump", questionnaire_bump
  ; "file_find", file_find
  ; "answer_upsert", answer_upsert
  ; "answer_delete", answer_delete
  ; "ledger_insert_pending", ledger_insert_pending
  ; "ledger_insert_released", ledger_insert_released
  ; "ledger_delete_released", ledger_delete_released
  ; "ledger_claim_stale", ledger_claim_stale
  ; "ledger_released", ledger_released
  ]
  @ bucketed "load" load
  @ bucketed "questionnaires_lock" questionnaires_lock
  @ bucketed "questionnaires_release_files" questionnaires_release_files
  @ bucketed "questionnaires_delete" questionnaires_delete
  @ bucketed "ledger_activate" ledger_activate
;;
