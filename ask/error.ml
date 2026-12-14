module Definition = struct
  type t =
    | Empty of string
    | Too_long of
        { field : string
        ; max : int
        }
    | Invalid_encoding of string
    | Invalid_regex of
        { regex : string
        ; reason : string
        }
    | No_options
    | Option_contains_comma of string
    | Option_not_trimmed of string
    | Duplicate_option of string
    | No_mime_types
    | Invalid_mime_type of string
    | Unsupported_mime_type of string
    | Invalid_max_file_size of int
    | Invalid_order of int
  [@@deriving eq, show]
end

module Answer = struct
  type t =
    | Required
    | Invalid_value
    | Invalid_encoding
    | Too_long of { max : int }
    | Not_an_option
    | Not_yes_no
    | Invalid_year
    | Invalid_date
    | Unknown_country
    | Wrong_kind
    | Unknown_question
    | Duplicate_answer
    | Empty_file
    | Invalid_base64
    | File_too_large of { max_bytes : int }
    | Mime_not_allowed of
        { detected : string option
        ; allowed : string list
        }
    | Broken_definition
  [@@deriving eq, show]

  let message = function
    | Required -> "Required"
    | Invalid_value
    | Invalid_encoding
    | Unknown_country
    | Wrong_kind
    | Unknown_question
    | Mime_not_allowed _
    | Broken_definition -> "Invalid value provided"
    (* ask 0.2's typo, kept so the texts stay byte-identical. *)
    | Not_an_option -> "Please select on of the options"
    | Not_yes_no -> "Please answer with 'Yes' or 'No'"
    | Invalid_year -> "Please enter a year in the format 1999"
    | Invalid_date -> "Please enter a date in the format 1990-11-25"
    | File_too_large { max_bytes } ->
      Printf.sprintf
        "Asset file size too big (max. %d MB)"
        (max_bytes / Limits.bytes_per_mb)
    | Too_long { max } -> Printf.sprintf "Too long (max. %d characters)" max
    | Empty_file -> "The file is empty"
    | Invalid_base64 -> "The file could not be read"
    | Duplicate_answer -> "Answered twice"
  ;;
end

type t =
  | Template_not_found of Id.Template.t
  | Template_exists of Id.Template.t
  | Template_label_taken of string
  | Invalid_template of Definition.t list
  | Question_exists of Id.Question.t
  | Question_not_in_template of
      { template : Id.Template.t
      ; question : Id.Question.t
      }
  | Question_order_taken of
      { template : Id.Template.t
      ; order : int
      }
  | Invalid_question of
      { question : Id.Question.t
      ; errors : Definition.t list
      }
  | Questionnaire_exists of Id.Questionnaire.t
  | Questionnaire_not_found of Id.Questionnaire.t
  | Invalid_answers of (Id.Question.t * Answer.t) list
  | Conflict
[@@deriving eq, show]
