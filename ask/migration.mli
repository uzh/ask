(** ask's schema, as [Veins.Migration.t] values with SQL for MariaDB and
    PostgreSQL in every step.

    ask never calls [Veins.Migration.register]: the host registers {!all} in
    the set it chooses (the default set, or a typed set with
    [Sets.register]) next to its own migrations.

    {b Ordering.} A host may move [written_at] ([{ m with written_at }]), e.g.
    after its newest migration; step ids derive from the namespace and don't
    change. Keep ask's [written_at] at or before ask-integrator's, whose
    tables refer to ask's; [Ask_integrator.Migration.shift_written_at] moves
    both.

    {b Roll-forward only.} A released migration never gets new steps; a schema
    change is a new [ask_<timestamp>] migration appended to {!all}. *)

(** ["ask_202612111200"]. The step ids derive from it, so it never changes. *)
val namespace : string

(** The tables of ask 0.3.0, written at 2026-12-11T12:00:00Z, in 11 steps of
    one [CREATE TABLE] or [CREATE INDEX] each, without [IF NOT EXISTS]: a
    database that already has one of the tables fails loudly. *)
val questionnaires : Veins.Migration.t

(** Every migration of ask, oldest first. Register them all. *)
val all : Veins.Migration.t list

(** ask's tables, children before parents, for a host's test cleaner: delete
    their rows in this order, with [DELETE] ([TRUNCATE] needs more than row
    grants). *)
val tables : string list
