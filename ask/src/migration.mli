(** ask's schema, as {!Veins.Migration.t} values for the host to register.

    ask never calls {!Veins.Migration.register}: the host decides the set (the
    default set, or a typed set with [Sets.register]) and registers {!all}
    next to its own migrations. Every step has SQL for MariaDB and PostgreSQL.

    {b Ordering.} A host may move [written_at] ([{ m with written_at }]), for
    example after its own newest migration; the step ids derive from the
    namespace and don't change. Keep ask's [written_at] at or before
    ask-integrator's, whose tables refer to ask's:
    [Ask_integrator.Migration.shift_written_at] moves both together.

    {b Roll-forward only.} A released migration never gets new steps. A schema
    change is a new [ask_<timestamp>] migration appended to {!all}. *)

(** ["ask_202612111200"]. The step ids derive from it, so it never changes. *)
val namespace : string

(** The tables of ask 0.3.0, written at 2026-12-11T12:00:00Z, in 10 steps:
    one [CREATE TABLE] or [CREATE INDEX] each, without [IF NOT EXISTS], so a
    database that already has one of the tables fails the step loudly. *)
val questionnaires : Veins.Migration.t

(** Every migration of ask, in the order they were written: register each of
    them. *)
val all : Veins.Migration.t list

(** ask's tables, children before parents, for a host's test cleaner: delete
    their rows in this order (with [DELETE], never [TRUNCATE], which needs
    more than row grants). *)
val tables : string list
