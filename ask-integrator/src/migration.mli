(** The integrator's schema, as [Veins.Migration.t] values for the host to
    register, next to {!Ask.Migration.all}.

    The integrator never calls [Veins.Migration.register]. Its tables refer
    to ask's, so its migrations must run after ask's: a host that moves
    [written_at] keeps ask's at or before the integrator's, most simply with
    {!shift_written_at}.

    {b Roll-forward only.} A released migration never gets new steps. A
    schema change is a new [ask_integrator_<timestamp>] migration appended to
    {!all}. *)

(** ["ask_integrator_202612111201"]. The step ids derive from it, so it never
    changes. *)
val namespace : string

(** The handler tables, written at 2026-12-11T12:01:00Z (a minute after
    ask's), in 2 steps: [service_mappings] (a handler per member and member
    label) and [questionnaire_mappings] (its labelled links to
    questionnaires). Plain [CREATE TABLE] statements, so a database that
    already has one of the tables fails the step loudly. *)
val handlers : Veins.Migration.t

(** Every migration of the integrator, in the order they were written:
    register each of them after {!Ask.Migration.all}. *)
val all : Veins.Migration.t list

(** The integrator's tables, children before parents. A host's test cleaner
    deletes their rows in this order, before ask's tables
    ({!Ask.Migration.tables}), with [DELETE], never [TRUNCATE]. *)
val tables : string list

(** [shift_written_at at] is [Ask.Migration.all @ all] with [written_at]
    moved to [at] for ask's migrations and to a minute later for the
    integrator's, so they keep their order. For a host whose own migrations
    are newer than both and whose set refuses migrations written before
    those it applied. *)
val shift_written_at : Ptime.t -> Veins.Migration.t list
