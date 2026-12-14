open Lwt.Syntax
module T = Caqti.Templater.T

let label = Veins.Label.create "ask_test"
let single_label = Veins.Label.create "ask_test_single"
let wide_label = Veins.Label.create "ask_test_wide"
let wide_pool_size = 48
let admin : [> `Admin ] Veins.Need.t = Veins.Need.v "ask_test.admin"
let writer_login = Veins.Login.create "writer"
let migrator_login = Veins.Login.create "migrator"
let writer : [ `Read | `Write ] Veins.Role.t = Veins.Role.v ~login:writer_login "writer"

let migrator : [ `Read | `Write ] Veins.Role.t =
  Veins.Role.v ~login:migrator_login "migrator"
;;

let owner : [ `Read | `Write | `Admin ] Veins.Role.t = Veins.Role.owner

let database ~env label =
  let login login role =
    Option.map (fun url -> login, Veins.Url.create url) (Env.role_url env role)
  in
  Veins.Database.create
    ~logins:
      (List.filter_map
         Fun.id
         [ login writer_login "WRITER"; login migrator_login "MIGRATOR" ])
    label
    (Veins.Url.create (Env.url env))
;;

let recorded : Veins.Pool_options.failure list ref = ref []

let options =
  { Veins.Pool_options.default with
    on_failure =
      Some
        (fun failure ->
          recorded := failure :: !recorded;
          Lwt.return_unit)
  }
;;

let failures () = List.rev !recorded
let clear_failures () = recorded := []

(* The default set is global, and registering a namespace twice raises. *)
let registered = ref false

let register () =
  if not !registered
  then (
    List.iter Veins.Migration.register (Ask.Migration.all @ Ask_integrator.Migration.all);
    registered := true)
;;

let list_tables =
  Veins.Dialect.request
    Caqti.Template.Request.Direct
    T.(unit -->* string)
    Veins.Dialect.list_tables
  |> Veins.Request.create ~needs:admin
;;

let statement sql =
  Caqti.Templater.direct T.(unit -->. unit) sql |> Veins.Request.create ~needs:admin
;;

module Make (Db : Veins.Pools_sig.Sig) = struct
  module Migrations = Veins.Migration.App.Make (Db)

  let kind_of ctx =
    Db.query ~needs:admin ctx (fun (module C : Caqti_lwt.CONNECTION) ->
      Lwt.return_ok (Veins.Dialect.kind C.dialect))
  ;;

  let kind () = kind_of (Db.label_ctx ~role:owner label)

  let drop_all_tables () =
    Db.connection_ctx ~role:owner label (fun ctx ->
      let* kind = kind_of ctx in
      let exec_opt = function
        | None -> Lwt.return_unit
        | Some sql -> Db.exec ctx (statement sql) ()
      in
      let* tables = Db.collect ctx list_tables () in
      let* () = exec_opt (Veins.Dialect.set_fk_checks kind false) in
      let* () =
        Lwt_list.iter_s
          (fun table -> Db.exec ctx (statement (Veins.Dialect.drop kind ~table)) ())
          tables
      in
      exec_opt (Veins.Dialect.set_fk_checks kind true))
  ;;

  (* ask counts lengths in code points, as VARCHAR(n) does on a UTF8
     database. A PostgreSQL database in another encoding (SQL_ASCII counts
     bytes) refuses answers ask accepts, so the suite refuses it up front. *)
  let check_encoding () =
    let* kind = kind () in
    match kind with
    | Mariadb -> Lwt.return_unit
    | Postgresql ->
      let+ encoding =
        Db.find
          (Db.label_ctx ~role:owner label)
          (Caqti.Templater.direct T.(unit -->! string) "SHOW server_encoding"
           |> Veins.Request.create ~needs:admin)
          ()
      in
      if not (String.equal encoding "UTF8")
      then Alcotest.failf "the test database's encoding is %s, not UTF8" encoding
  ;;

  let run () =
    let* () = check_encoding () in
    let* () = drop_all_tables () in
    register ();
    let* migrated = Migrations.migrate ~role:migrator label in
    let* () =
      match migrated with
      | Ok () -> Lwt.return_unit
      | Error error -> Alcotest.failf "migrate: %a" Veins.Error.pp error
    in
    let+ status = Migrations.ready ~role:migrator label in
    match status with
    | Ok Veins.Migration.Status.Ready -> ()
    | Ok status -> Alcotest.failf "ready: %a" Veins.Migration.Status.pp status
    | Error error -> Alcotest.failf "ready: %a" Veins.Error.pp error
  ;;
end
