module Link = struct
  type t =
    { label : string
    ; questionnaire : Ask.Id.Questionnaire.t
    ; template : Ask.Id.Template.t
    ; linked : Ptime.t
    }
  [@@deriving eq, show]
end

type t =
  { id : Id.Handler.t
  ; member : Id.Member.t
  ; member_label : string
  ; links : Link.t list
  ; created : Ptime.t
  ; updated : Ptime.t
  }
[@@deriving eq, show]

(* Sorted here, not in SQL: the dialects collate text differently, and a
   handler must read the same on both. *)
let create ~id ~member ~member_label ~created ~updated links =
  let links =
    List.sort (fun (a : Link.t) (b : Link.t) -> String.compare a.label b.label) links
  in
  { id; member; member_label; links; created; updated }
;;

let questionnaire label handler =
  let label = Ask.Sanitize.label label in
  List.find_map
    (fun (link : Link.t) ->
       if String.equal link.label label then Some link.questionnaire else None)
    handler.links
;;

let has_questionnaire questionnaire handler =
  List.exists
    (fun (link : Link.t) -> Ask.Id.Questionnaire.equal link.questionnaire questionnaire)
    handler.links
;;
