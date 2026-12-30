(* Webhook verification and signing (the Standard Webhooks scheme: HMAC-SHA256 over "<id>.<timestamp>.<body>"). *)

open Errors

(* The request headers, in whichever form your server gives them. Names match in any case; all values of a name are
   joined with one space. *)
type headers =
  | Pairs of (string * string) list  (** name/value pairs, a name may repeat *)
  | Lists of (string * string list) list  (** name to all its values *)
  | Table of (string, string) Hashtbl.t  (** [Hashtbl.add] keeps every value of a name *)

let msg_missing_headers = "Missing webhook headers."
let msg_bad_timestamp = "Invalid webhook timestamp."
let msg_tolerance = "Webhook timestamp is outside the allowed tolerance."
let msg_missing_secret = "Missing webhook secret."
let msg_bad_secret = "The webhook secret is not valid (expected whsec_ followed by base64)."
let msg_not_json = "The webhook body is not JSON."
let msg_no_match = "No webhook signature matched."
let refuse m = raise (Webhook_verification_error m)

let pairs = function
  | Pairs l -> l
  | Lists l -> List.concat_map (fun (k, vs) -> List.map (fun v -> (k, v)) vs) l
  | Table t -> Hashtbl.fold (fun k v acc -> (k, v) :: acc) t [] |> List.rev

let lookup headers name =
  let values =
    List.filter_map
      (fun (k, v) -> if String.lowercase_ascii k = name then Some v else None)
      (pairs headers)
  in
  match String.concat " " values with "" -> None | v -> Some v

let decode_secret secret =
  if secret = "" then refuse msg_missing_secret;
  let raw =
    if String.length secret >= 6 && String.sub secret 0 6 = "whsec_" then String.sub secret 6 (String.length secret - 6)
    else secret
  in
  match Crypto.base64_decode raw with Some k when k <> "" -> k | _ -> refuse msg_bad_secret

(* "v1,<base64>" for the given message: for local tests of your endpoint. *)
let sign_webhook ~msg_id ~timestamp ~secret payload =
  let key = decode_secret secret in
  "v1," ^ Crypto.base64_encode (Crypto.hmac_sha256 ~key (Printf.sprintf "%s.%d.%s" msg_id timestamp payload))

(* Checks a delivery and returns its event. [payload] is the raw request body; [now] is seconds since the epoch. *)
let verify_webhook ?(tolerance = Vocabulary.default_webhook_tolerance) ?now ~secret ~headers payload =
  let id = lookup headers "webhook-id" in
  let ts = lookup headers "webhook-timestamp" in
  let sig_header = lookup headers "webhook-signature" in
  match (id, ts, sig_header) with
  | Some id, Some ts, Some signatures ->
      let n = String.length ts in
      if n < 1 || n > 12 || not (String.for_all (fun c -> c >= '0' && c <= '9') ts) then refuse msg_bad_timestamp;
      let now = match now with Some t -> t | None -> int_of_float (Unix.gettimeofday ()) in
      if abs (now - int_of_string ts) > tolerance then refuse msg_tolerance;
      let key = decode_secret secret in
      let expected = Crypto.hmac_sha256 ~key (id ^ "." ^ ts ^ "." ^ payload) in
      let matches entry =
        let entry =
          if String.length entry > 0 && entry.[String.length entry - 1] = ',' then
            String.sub entry 0 (String.length entry - 1)
          else entry
        in
        match String.index_opt entry ',' with
        | Some i when String.sub entry 0 i = "v1" -> (
            match Crypto.base64_decode (String.sub entry (i + 1) (String.length entry - i - 1)) with
            | Some got -> Crypto.constant_time_equal got expected
            | None -> false)
        | _ -> false
      in
      let entries = List.filter (( <> ) "") (String.split_on_char ' ' signatures) in
      (* every entry is checked, so the time taken does not depend on which one matched *)
      if List.fold_left (fun acc e -> matches e || acc) false entries then
        match Json.parse_opt payload with
        | Some (Json.Object _ as j) -> Models.webhook_event_of_json j
        | _ -> refuse msg_not_json
      else refuse msg_no_match
  | _ -> refuse msg_missing_headers
