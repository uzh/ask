let get var =
  match Sys.getenv_opt var with
  | Some value when not (String.equal (String.trim value) "") -> Some value
  | Some _ | None -> None
;;

let databases_required () =
  match get "ASK_REQUIRE_DATABASES" with
  | None | Some ("0" | "false") -> false
  | Some _ -> true
;;

let url env =
  let var = env ^ "_URL" in
  match get var with
  | Some url -> url
  | None when databases_required () ->
    Format.eprintf "%s is not set, but ASK_REQUIRE_DATABASES is.@." var;
    exit 1
  | None ->
    Format.printf "%s is not set: skipping the integration tests.@." var;
    exit 0
;;

let role_url env role =
  let var = Format.asprintf "%s_%s_URL" env role in
  match get var with
  | Some url -> Some url
  | None when databases_required () ->
    Format.eprintf "%s is not set, but ASK_REQUIRE_DATABASES is.@." var;
    exit 1
  | None -> None
;;

let setup_logs () =
  Logs.set_reporter (Logs_fmt.reporter ~dst:Format.err_formatter ());
  Logs.set_level (Some Logs.Warning)
;;
