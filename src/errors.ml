(* One error family for every failure of an SDK call. Branch on [kind] or [code], never on [message]. *)

type kind =
  | Email_validation_error  (** a 2xx answer that is not JSON; the base of every kind *)
  | Invalid_request_error  (** 400, 411, 413, any other 4xx, a malformed job id, a range answered without 206 *)
  | Authentication_error  (** 401 *)
  | Insufficient_credits_error  (** 402: nothing charged *)
  | Permission_denied_error  (** 403 *)
  | Not_found_error  (** 404 *)
  | Conflict_error  (** 409 *)
  | Rate_limit_error  (** 429 *)
  | Service_unavailable_error  (** 503 *)
  | Server_error  (** 500, any other status of 500 or more, any other non-2xx status (a 3xx) *)
  | Connection_error  (** no answer: network failure, attempt timeout, the bulk wait deadline *)

type error = {
  kind : kind;
  status : int;  (** HTTP status; 0 when no answer arrived or the SDK refused the call before sending *)
  code : string;  (** an API error code, or connection_error, timeout, unexpected_response *)
  message : string;  (** for people: may change *)
  request_id : string option;
  retry_after : int option;  (** whole seconds from Retry-After *)
}

exception Error of error

(* A webhook delivery failed a check (not part of the family above). *)
exception Webhook_verification_error of string

let kind_name = function
  | Email_validation_error -> "EmailValidationError"
  | Invalid_request_error -> "InvalidRequestError"
  | Authentication_error -> "AuthenticationError"
  | Insufficient_credits_error -> "InsufficientCreditsError"
  | Permission_denied_error -> "PermissionDeniedError"
  | Not_found_error -> "NotFoundError"
  | Conflict_error -> "ConflictError"
  | Rate_limit_error -> "RateLimitError"
  | Service_unavailable_error -> "ServiceUnavailableError"
  | Server_error -> "ServerError"
  | Connection_error -> "ConnectionError"

(* Kind, status, code and request id; never the key, a body or an address. *)
let to_string e =
  Printf.sprintf "%s (status %d, code %s, request_id %s): %s" (kind_name e.kind) e.status e.code
    (Option.value e.request_id ~default:"none")
    e.message

let () =
  Printexc.register_printer (function
    | Error e -> Some ("Email_validation.Error: " ^ to_string e)
    | Webhook_verification_error m -> Some ("Email_validation.Webhook_verification_error: " ^ m)
    | _ -> None)

let kind_of_status status =
  match status with
  | 400 | 411 | 413 -> Invalid_request_error
  | 401 -> Authentication_error
  | 402 -> Insufficient_credits_error
  | 403 -> Permission_denied_error
  | 404 -> Not_found_error
  | 409 -> Conflict_error
  | 429 -> Rate_limit_error
  | 503 -> Service_unavailable_error
  | s when s >= 400 && s < 500 -> Invalid_request_error
  | _ -> Server_error

let make ?request_id ?retry_after kind status code message = { kind; status; code; message; request_id; retry_after }
let fail ?request_id ?retry_after kind status code message =
  raise (Error (make ?request_id ?retry_after kind status code message))

let msg_not_json = "The API answered with something other than JSON."
let msg_connection = "The API could not be reached."
let msg_timeout = "The request timed out."
let msg_bad_job_id = "Not a bulk job id (expected job_ followed by 22 letters and digits)."

let msg_range_refused =
  "This download cannot be fetched in parts: use filter \"all\" (or valid, invalid or unknown alone with \
   escape_formulas false) and columns \"original\" with a range."

let msg_partial_mismatch = "The partial download does not match the result file."
let connection_error () = Error (make Connection_error 0 "connection_error" msg_connection)
let timeout_error () = Error (make Connection_error 0 "timeout" msg_timeout)
