(* The public modules are aliases, so the types a host names through [Ask] are
   the ones [Ask.Make] uses. Most of this file is checked by compiling it: the
   operations are never run, since there is no database here. *)

module Db = Veins.Pools.Make (struct
    let database () =
      Veins.Database.create
        (Veins.Label.create "api_types")
        (Veins.Url.create "mariadb://localhost/api_types")
    ;;

    let database_pool_size = 1
    let expected_databases = 1

    module Driver = Veins.Driver.Generic
  end)

module Storage : Ask.Storage.S = struct
  let upload ~id:_ ~filename:_ ~size:_ ~mime:_ ~base64:_ = Lwt.return_unit
  let delete _ = Lwt.return_unit
end

module Service = Ask.Make (Db) (Storage)
module Other_service = Ask.Make (Db) (Storage)

(* [Ask.S] can be named by a host, and [Make] keeps the pools it was given. *)
module _ : Ask.S with module Db = Db = Service

let writer : [ `Read | `Write ] Veins.Role.t = Veins.Role.v "writer"
let label = Veins.Label.create "api_types"

(* A template id made through [Ask.Id] is the one [instantiate] takes. *)
let instantiate () : (Ask.Id.Questionnaire.t, Ask.Error.t) result Lwt.t =
  Service.Questionnaires.instantiate
    (Service.Db.label_ctx ~role:writer label)
    (Ask.Id.Template.create ())
;;

(* The context of the pools the host passes in is the context [Make] takes. *)
let answer_texts () : (unit, Ask.Error.t) result Lwt.t =
  Service.Questionnaires.answer_texts
    (Db.label_ctx ~role:writer label)
    ~required:`Listed
    (Ask.Id.Questionnaire.create ())
    [ Ask.Id.Question.create (), Some "text" ]
;;

(* Records of the service are the same type in every application of [Make]. *)
let same_file_owner (owner : Service.Questionnaires.file_owner)
  : Other_service.Questionnaires.file_owner
  =
  owner
;;

let same_report (report : Service.Maintenance.report) : Ask.Service.report = report

let file_owner () =
  let file : Ask.Answer.file =
    { storage_id = Ask.Id.Storage.create ()
    ; filename = "cv.pdf"
    ; size = Some 3
    ; mime = Some "application/pdf"
    }
  in
  let owner : Service.Questionnaires.file_owner =
    { questionnaire = Ask.Id.Questionnaire.create ()
    ; question = Ask.Id.Question.create ()
    ; file
    }
  in
  Alcotest.(check bool)
    "equal across applications"
    true
    (Ask.Service.equal_file_owner owner (same_file_owner owner))
;;

let report () =
  let report : Service.Maintenance.report = { claimed = 1; deleted = 2; failed = 0 } in
  Alcotest.(check string)
    "printed"
    "{ Service.claimed = 1; deleted = 2; failed = 0 }"
    (Service.Maintenance.show_report (same_report report))
;;

let compiled () =
  (* Building the functions, without running them, needs no database. *)
  let (_ : unit -> _) = instantiate in
  let (_ : unit -> _) = answer_texts in
  ()
;;

let () =
  Alcotest.run
    "api_types"
    [ ( "types"
      , [ Alcotest.test_case "template_id_accepted_by_instantiate" `Quick compiled
        ; Alcotest.test_case "file_owner_shared" `Quick file_owner
        ; Alcotest.test_case "report_shared" `Quick report
        ] )
    ]
;;
