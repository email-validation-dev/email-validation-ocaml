(* The API's vocabulary: closed lists the SDK knows today. Values are plain strings, so a value the SDK does not know
   yet (a new reason or provider) is kept exactly as the API sent it. *)

let sdk_version = "1.0.1"
let default_base_url = "https://api.email-validation.org"
let eu_base_url = "https://api-eu.email-validation.org"
let sandbox_domain = "sandbox.email-validation.org"
let default_webhook_tolerance = 300

(* Statuses *)
let status_valid = "valid"
let status_invalid = "invalid"
let status_catch_all = "catch_all"
let status_unknown = "unknown"
let status_disposable = "disposable"
let statuses = [ status_valid; status_invalid; status_catch_all; status_unknown; status_disposable ]

(* Actions *)
let action_send = "send"
let action_send_with_caution = "send_with_caution"
let action_remove = "remove"
let action_retry_later = "retry_later"
let actions = [ action_send; action_send_with_caution; action_remove; action_retry_later ]

(* Reasons by status, each with its fixed action. *)
let reason_table =
  [
    ("valid", [ ("accepted", "send"); ("alias", "send"); ("normalized", "send");
                ("low_engagement", "send_with_caution"); ("high_engagement", "send"); ("trusted_catch_all", "send");
                ("ai_agent", "send_with_caution");
                ("role_account", "send_with_caution"); ("abuse_linked", "remove"); ("suppressed", "remove");
                ("trap_pattern", "remove"); ("spamtrap", "remove"); ("complainer", "remove") ]);
    ("invalid", [ ("no_mailbox", "remove"); ("no_inbound_mail", "remove"); ("invalid_syntax", "remove");
                  ("likely_typo", "remove"); ("no_dns", "remove"); ("mailbox_full", "remove");
                  ("unroutable", "remove"); ("unspecified", "remove") ]);
    ("catch_all", [ ("catch_all", "send_with_caution"); ("role_catch_all", "send_with_caution");
                    ("forwarding_domain", "send_with_caution") ]);
    ("unknown", [ ("server_unavailable", "retry_later"); ("temporary_error", "retry_later");
                  ("greylisted", "retry_later"); ("anti_spam_block", "retry_later"); ("timeout", "retry_later");
                  ("internal_error", "retry_later") ]);
    ("disposable", [ ("disposable", "remove") ]);
  ]

let reasons_by_status = List.map (fun (status, rs) -> (status, List.map fst rs)) reason_table

(* every reason, those of unknown last *)
let reasons =
  let unknown, others = List.partition (fun (status, _) -> status = "unknown") reasons_by_status in
  List.concat_map snd (others @ unknown)

(* [Some (status, action)] for a known reason. *)
let reason_info reason =
  List.find_map
    (fun (status, rs) -> Option.map (fun action -> (status, action)) (List.assoc_opt reason rs))
    reason_table

let smtp_providers =
  [ "google"; "microsoft"; "yahoo"; "apple"; "zoho"; "proton"; "fastmail"; "gmx"; "yandex"; "mailru"; "amazon";
    "mimecast"; "proofpoint"; "barracuda"; "other" ]

let bulk_job_statuses =
  [ "analyzing"; "ready"; "queued"; "running"; "cancelling"; "finalizing"; "completed"; "failed"; "cancelled";
    "expired" ]

let terminal_bulk_job_statuses = [ "completed"; "failed"; "cancelled"; "expired" ]

(* Bulk job error codes with the job status they come with ("failed", or "ready" when a start was refused). *)
let bulk_job_error_codes =
  [ ("invalid_csv", "failed"); ("too_many_rows", "failed"); ("empty_file", "failed");
    ("email_column_not_found", "failed"); ("upload_missing", "failed"); ("pipeline_mismatch", "failed");
    ("missing_results", "failed"); ("internal_error", "failed"); ("insufficient_credits", "ready");
    ("upstream_capacity", "ready"); ("account_suspended", "ready"); ("billing_hold", "ready"); ("invalid_key", "ready");
    ("forbidden_scope", "ready"); ("key_daily_cap", "ready"); ("upload_expired", "ready") ]

(* API error codes with their HTTP status and whether the SDK retries them by itself. *)
let error_code_table =
  [ ("invalid_request", 400, false); ("unauthorized", 401, false); ("insufficient_credits", 402, false);
    ("forbidden", 403, false); ("forbidden_origin", 403, false); ("not_found", 404, false); ("conflict", 409, false);
    ("length_required", 411, false); ("payload_too_large", 413, false); ("rate_limited", 429, true);
    ("abuse_throttled", 429, true); ("key_daily_cap", 429, false); ("internal_error", 500, false);
    ("service_unavailable", 503, true); ("upstream_capacity", 503, true) ]

let error_codes = List.map (fun (c, _, _) -> c) error_code_table
let client_error_codes = [ "connection_error"; "timeout"; "unexpected_response"; "aborted" ]
let webhook_events = [ "bulk.completed"; "bulk.failed"; "credits.low"; "credits.expiring"; "webhook.test" ]
let bulk_results_filters = "all" :: statuses
let bulk_results_columns = [ "original"; "email_only" ]
let is_status s = List.mem s statuses
let is_reason s = List.mem s reasons
let is_terminal_bulk_job_status s = List.mem s terminal_bulk_job_statuses
let sandbox_address reason = reason ^ "@" ^ sandbox_domain
