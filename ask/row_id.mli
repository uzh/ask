(** Dashed UUIDs for the rows of mappings and answers, never read back. *)

(** Seeded afresh per call, as in {!Id}, so forked processes don't repeat ids:
    on MariaDB, [Sql.answer_upsert] would overwrite the answer that has the
    same id. *)
val create : unit -> string
