(* Shared definitions for the cases in cases_integrator/, compiled by check.sh
   rather than by dune. Compiling it first shows that the libraries' interfaces
   are found, so a case can only fail for the reason it names. The uses at the
   end must compile: they are the correct counterparts of the cases. *)

module Db = Veins.Pools.Make (struct
    let database () =
      Veins.Database.create (Veins.Label.create "x") (Veins.Url.create "mariadb://x/y")
    ;;

    let database_pool_size = 1
    let expected_databases = 1

    module Driver = Veins.Driver.Generic
  end)

module Storage : Ask.Storage.S = struct
  let upload ~id:_ ~filename:_ ~size:_ ~mime:_ ~base64:_ = Lwt.return_unit
  let delete _ = Lwt.return_unit
end

module Handlers = Ask_integrator.Make (Ask.Make (Db) (Storage))

let reader : [ `Read ] Veins.Role.t = Veins.Role.v "reader"
let writer : [ `Read | `Write ] Veins.Role.t = Veins.Role.v "writer"
let label = Veins.Label.create "x"
let handler = Ask_integrator.Id.Handler.create ()
let member = Ask_integrator.Id.Member.create ()
let questionnaire = Ask.Id.Questionnaire.create ()

let (_ : Ask_integrator.Handler.t option Lwt.t) =
  Handlers.find (Db.label_ctx ~role:reader label) handler
;;

let (_ : (Ask_integrator.Handler.t, Ask_integrator.Error.t) result Lwt.t) =
  Handlers.link (Db.label_ctx ~role:writer label) handler ~label:"a" questionnaire
;;
