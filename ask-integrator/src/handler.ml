type link =
  { label : string
  ; questionnaire : Ask.Id.Questionnaire.t
  ; template : Ask.Id.Template.t
  ; linked : Ptime.t
  }
[@@deriving eq, show]

type t =
  { id : Id.Handler.t
  ; member : Id.Member.t
  ; member_label : string
  ; links : link list
  ; created : Ptime.t
  ; updated : Ptime.t
  }
[@@deriving eq, show]

(* Sorted here rather than in SQL: the dialects order text by different
   collations, and the same handler must read the same on both. *)
let create ~id ~member ~member_label ~created ~updated links =
  let links = List.sort (fun a b -> String.compare a.label b.label) links in
  { id; member; member_label; links; created; updated }
;;

let questionnaire label handler =
  let label = Ask.Sanitize.label label in
  List.find_map
    (fun link -> if String.equal link.label label then Some link.questionnaire else None)
    handler.links
;;

let has_questionnaire questionnaire handler =
  List.exists
    (fun link -> Ask.Id.Questionnaire.equal link.questionnaire questionnaire)
    handler.links
;;
