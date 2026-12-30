(** Dashed UUIDs for the rows of mappings and answers, never read back. *)

(** Seeded afresh per call, as in {!Id}: a process-wide generator would repeat
    its ids in every child of a pre-forking host. On MariaDB a repeated answer
    id would be worse than an error: [Sql.answer_upsert]'s ON DUPLICATE KEY
    also fires on the id's unique key and would overwrite the other
    questionnaire's answer. *)
val create : unit -> string
