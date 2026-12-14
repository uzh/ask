let template_label = 255
let template_description = 1024
let question_text = 512
let question_label = 255
let regex = 255
let options_joined = 1024
let answer_text = 5000
let filename = 255

(* QLU's year regex, ^(1|2)\d{3}$, accepts 1000..2999; ask keeps that range. *)
let year_min = 1000
let year_max = 2999
let max_file_size_mb = 1024
let bytes_per_mb = 1_000_000
