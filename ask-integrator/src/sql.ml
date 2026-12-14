type t = Veins.Dialect.kind -> string

let select kind field = Veins.Dialect.uuid_select_fragment kind ~field
let value kind = Veins.Dialect.uuid_value_fragment kind "?"

let now : Veins.Dialect.kind -> string = function
  | Mariadb -> "CURRENT_TIMESTAMP(6)"
  | Postgresql -> "CURRENT_TIMESTAMP"
;;

let in_list kind n = String.concat ", " (List.init n (fun _ -> value kind))

(* Handlers *)

(* The links and their questionnaires are one LEFT JOIN operand, so a handler
   without links still gives a row. The links are sorted by label in OCaml
   (Handler.create), not here, because the dialects collate text
   differently. *)
let handler_find_where kind ~where =
  Printf.sprintf
    "SELECT %s, %s, sm.member_label, sm.created, sm.updated, im.questionnaire_label, %s, \
     %s, im.created FROM ask_integration_service_mappings sm LEFT JOIN \
     (ask_integration_questionnaire_mappings im JOIN ask_questionnaires qn ON qn.id = \
     im.ask_questionnaire JOIN ask_templates t ON t.id = qn.ask_template) ON \
     im.ask_integration_service_mapping = sm.id WHERE %s ORDER BY sm.id"
    (select kind "sm.uuid")
    (select kind "sm.member_uuid")
    (select kind "qn.uuid")
    (select kind "t.uuid")
    where
;;

let handler_find kind =
  handler_find_where kind ~where:(Printf.sprintf "sm.uuid = %s" (value kind))
;;

let handler_find_internal kind = handler_find_where kind ~where:"sm.id = ?"

let handler_find_by_member kind =
  handler_find_where
    kind
    ~where:(Printf.sprintf "sm.member_uuid = %s AND sm.member_label = ?" (value kind))
;;

let handler_find_by_members n kind =
  handler_find_where
    kind
    ~where:
      (Printf.sprintf "sm.member_label = ? AND sm.member_uuid IN (%s)" (in_list kind n))
;;

let handler_find_by_questionnaire kind =
  handler_find_where
    kind
    ~where:
      (Printf.sprintf
         "sm.id = (SELECT im2.ask_integration_service_mapping FROM \
          ask_integration_questionnaire_mappings im2 JOIN ask_questionnaires qn2 ON \
          qn2.id = im2.ask_questionnaire WHERE qn2.uuid = %s)"
         (value kind))
;;

let handler_lock kind =
  Printf.sprintf
    "SELECT id FROM ask_integration_service_mappings WHERE uuid = %s FOR UPDATE"
    (value kind)
;;

let handler_lock_by_member kind =
  Printf.sprintf
    "SELECT id, %s FROM ask_integration_service_mappings WHERE member_uuid = %s AND \
     member_label = ? FOR UPDATE"
    (select kind "uuid")
    (value kind)
;;

let handler_insert_values kind =
  Printf.sprintf
    "INSERT INTO ask_integration_service_mappings (uuid, member_uuid, member_label) \
     VALUES (%s, %s, ?)"
    (value kind)
    (value kind)
;;

(* Both forms leave the row locked by the transaction, inserted or not:
   MariaDB's ON DUPLICATE KEY UPDATE locks the existing row, and so does
   PostgreSQL's ON CONFLICT DO UPDATE, where DO NOTHING would lock nothing
   and let a delete in between make the handler vanish before its lock. The
   update sets [updated] to itself, a column outside every key, so the row's
   keys and its time stay as they were. *)
let handler_ensure (kind : Veins.Dialect.kind) =
  match kind with
  | Mariadb -> handler_insert_values kind ^ " ON DUPLICATE KEY UPDATE id = id"
  | Postgresql ->
    handler_insert_values kind
    ^ " ON CONFLICT (member_uuid, member_label) DO UPDATE SET updated = \
       ask_integration_service_mappings.updated"
;;

let handler_probe kind =
  Printf.sprintf
    "SELECT %s, %s, member_label FROM ask_integration_service_mappings WHERE uuid = %s \
     OR (member_uuid = %s AND member_label = ?)"
    (select kind "uuid")
    (select kind "member_uuid")
    (value kind)
    (value kind)
;;

let handler_insert (kind : Veins.Dialect.kind) =
  match kind with
  | Mariadb -> handler_insert_values kind ^ " RETURNING id"
  | Postgresql -> handler_insert_values kind ^ " ON CONFLICT DO NOTHING RETURNING id"
;;

let handler_touch kind =
  Printf.sprintf
    "UPDATE ask_integration_service_mappings SET updated = %s WHERE id = ?"
    (now kind)
;;

let handler_delete (_ : Veins.Dialect.kind) =
  "DELETE FROM ask_integration_service_mappings WHERE id = ?"
;;

(* Templates and questionnaires *)

let templates_lock n (kind : Veins.Dialect.kind) =
  let select =
    Printf.sprintf
      "SELECT %s FROM ask_templates WHERE uuid IN (%s)"
      (select kind "uuid")
      (in_list kind n)
  in
  match kind with
  | Mariadb -> select ^ " LOCK IN SHARE MODE"
  | Postgresql -> select ^ " FOR SHARE"
;;

let questionnaires_lock n kind =
  Printf.sprintf
    "SELECT id, %s FROM ask_questionnaires WHERE uuid IN (%s) FOR UPDATE"
    (select kind "uuid")
    (in_list kind n)
;;

let questionnaires_linked n kind =
  Printf.sprintf
    "SELECT %s FROM ask_integration_questionnaire_mappings im JOIN ask_questionnaires qn \
     ON qn.id = im.ask_questionnaire WHERE qn.uuid IN (%s)"
    (select kind "qn.uuid")
    (in_list kind n)
;;

(* Links *)

let links_table = "ask_integration_questionnaire_mappings"

let links_columns =
  [ "ask_integration_service_mapping"; "ask_questionnaire"; "questionnaire_label" ]
;;

let link_insert (_ : Veins.Dialect.kind) =
  Printf.sprintf
    "INSERT INTO %s (%s) VALUES (?, ?, ?)"
    links_table
    (String.concat ", " links_columns)
;;

(* Keyed on the handler's foreign key and the label, which identify one link:
   QLU's port compared the link's own id with the handler's (#26 #46 #62). *)
let link_relabel kind =
  Printf.sprintf
    "UPDATE ask_integration_questionnaire_mappings SET questionnaire_label = ?, updated \
     = %s WHERE ask_integration_service_mapping = ? AND questionnaire_label = ?"
    (now kind)
;;

let link_delete (_ : Veins.Dialect.kind) =
  "DELETE FROM ask_integration_questionnaire_mappings WHERE \
   ask_integration_service_mapping = ? AND questionnaire_label = ?"
;;

(* Reads across members *)

let member_questionnaires n kind =
  Printf.sprintf
    "SELECT %s, %s FROM ask_integration_service_mappings sm JOIN \
     ask_integration_questionnaire_mappings im ON im.ask_integration_service_mapping = \
     sm.id JOIN ask_questionnaires qn ON qn.id = im.ask_questionnaire WHERE \
     sm.member_label = ? AND im.questionnaire_label = ? AND sm.member_uuid IN (%s)"
    (select kind "sm.member_uuid")
    (select kind "qn.uuid")
    (in_list kind n)
;;

let text_answers n kind =
  Printf.sprintf
    "SELECT %s, %s, a.text FROM ask_integration_service_mappings sm JOIN \
     ask_integration_questionnaire_mappings im ON im.ask_integration_service_mapping = \
     sm.id AND im.questionnaire_label = ? JOIN ask_answers a ON a.ask_questionnaire = \
     im.ask_questionnaire JOIN ask_template_question_mappings m ON m.id = \
     a.ask_template_question_mapping JOIN ask_questions q ON q.id = m.ask_question WHERE \
     sm.member_label = ? AND sm.member_uuid IN (%s) AND a.text IS NOT NULL"
    (select kind "sm.member_uuid")
    (select kind "q.uuid")
    (in_list kind n)
;;

let all =
  let bucketed name sql =
    List.map (fun n -> Printf.sprintf "%s %d" name n, sql n) Bucket.sizes
  in
  [ "handler_find", handler_find
  ; "handler_find_internal", handler_find_internal
  ; "handler_find_by_member", handler_find_by_member
  ; "handler_find_by_questionnaire", handler_find_by_questionnaire
  ; "handler_lock", handler_lock
  ; "handler_lock_by_member", handler_lock_by_member
  ; "handler_ensure", handler_ensure
  ; "handler_probe", handler_probe
  ; "handler_insert", handler_insert
  ; "handler_touch", handler_touch
  ; "handler_delete", handler_delete
  ; "link_insert", link_insert
  ; "link_relabel", link_relabel
  ; "link_delete", link_delete
  ]
  @ bucketed "handler_find_by_members" handler_find_by_members
  @ bucketed "templates_lock" templates_lock
  @ bucketed "questionnaires_lock" questionnaires_lock
  @ bucketed "questionnaires_linked" questionnaires_linked
  @ bucketed "member_questionnaires" member_questionnaires
  @ bucketed "text_answers" text_answers
;;
