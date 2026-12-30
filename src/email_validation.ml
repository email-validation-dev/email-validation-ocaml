(* The official OCaml client for the email-validation.org API.

   {[
     let client = Email_validation.create (Sys.getenv "EV_API_KEY") in
     let r = Email_validation.validate client "accepted@sandbox.email-validation.org" in
     print_endline r.status
   ]} *)

module Json = Json
module Vocabulary = Vocabulary
module Models = Models
module Errors = Errors
module Transport = Transport
module Curl_transport = Curl_transport
module Bulk = Bulk
module Webhooks = Webhooks
module Crypto = Crypto
include Vocabulary
include Models

type kind = Errors.kind =
  | Email_validation_error
  | Invalid_request_error
  | Authentication_error
  | Insufficient_credits_error
  | Permission_denied_error
  | Not_found_error
  | Conflict_error
  | Rate_limit_error
  | Service_unavailable_error
  | Server_error
  | Connection_error

type error = Errors.error = {
  kind : kind;
  status : int;
  code : string;
  message : string;
  request_id : string option;
  retry_after : int option;
}

exception Error = Errors.Error
exception Webhook_verification_error = Errors.Webhook_verification_error

let error_to_string = Errors.to_string
let kind_name = Errors.kind_name

type t = Client.t

let create = Client.create
let with_timeout = Client.with_timeout
let to_string = Client.to_string
let user_agent = Client.user_agent
let parse_retry_after = Client.parse_retry_after
let validate = Client.validate
let credits = Client.credits
let usage = Client.usage
let status = Client.status

type headers = Webhooks.headers =
  | Pairs of (string * string) list
  | Lists of (string * string list) list
  | Table of (string, string) Hashtbl.t

let verify_webhook = Webhooks.verify_webhook
let sign_webhook = Webhooks.sign_webhook
