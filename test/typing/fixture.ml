(* Shared definitions for the cases in cases/, compiled by check.sh rather than
   by dune. Compiling it first shows that the library's interfaces are found, so
   a case can only fail for the reason it names. The uses at the end must
   compile: they are the correct counterparts of the cases. *)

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

module Ask_service = Ask.Make (Db) (Storage)

let reader : [ `Read ] Veins.Role.t = Veins.Role.v "reader"
let writer : [ `Read | `Write ] Veins.Role.t = Veins.Role.v "writer"
let label = Veins.Label.create "x"
let questionnaire = Ask.Id.Questionnaire.create ()
let template = Ask.Id.Template.create ()

let (_ : (unit, Ask.Error.t) result Lwt.t) =
  Ask_service.Questionnaires.answer
    (Db.label_ctx ~role:writer label)
    ~required:`Listed
    questionnaire
    []
;;

let (_ : (unit, Ask.Error.t) result Lwt.t) =
  Db.transaction_ctx ~role:writer label (fun ctx ->
    Ask_service.Questionnaires.answer_texts ctx ~required:`Listed questionnaire [])
;;

let (_ : Ask.Service.report Lwt.t) =
  Ask_service.Maintenance.sweep (Db.label_ctx ~role:writer label) ()
;;

let (_ : Ask.Questionnaire.t option Lwt.t) =
  Ask_service.Questionnaires.find (Db.label_ctx ~role:reader label) questionnaire
;;

let (_ : (Ask.Id.Questionnaire.t, Ask.Error.t) result Lwt.t) =
  Ask_service.Questionnaires.instantiate (Db.label_ctx ~role:writer label) template
;;
