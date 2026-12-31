(* The client: configuration, the retry loop and the account operations. *)

open Errors

type t = {
  api_key : Secret.t;
  base_url : string;
  timeout : float;
  max_retries : int;
  max_retry_wait : float;
  transport : Transport.t;
  sleep : float -> unit;
  clock : unit -> float;  (** wall clock, seconds since the epoch: Retry-After dates and webhook checks *)
  monotonic : unit -> float;  (** for the bulk wait deadline *)
  random : unit -> float;
}

let user_agent = Printf.sprintf "email-validation-ocaml/%s (ocaml %s)" Vocabulary.sdk_version Sys.ocaml_version

(* The key and the base URL hidden or shown as is: never the key. *)
let to_string c =
  Printf.sprintf "Email_validation.client { base_url = %S; timeout = %gs; max_retries = %d; max_retry_wait = %gs; \
                  api_key = <hidden> }"
    c.base_url c.timeout c.max_retries c.max_retry_wait

(* ---- argument checks ---- *)

let contains s sub =
  let n = String.length s and m = String.length sub in
  let rec go i = i + m <= n && (String.sub s i m = sub || go (i + 1)) in
  m > 0 && go 0

let check_key key =
  if key = "" then invalid_arg "api_key is required";
  let visible c = c >= '!' && c <= '~' in
  String.iter
    (fun c -> if not (visible c) then invalid_arg "api_key must hold visible ASCII characters only, without whitespace")
    key

let starts_with ~prefix s = String.length s >= String.length prefix && String.sub s 0 (String.length prefix) = prefix

let percent_decode s =
  let n = String.length s in
  let b = Buffer.create n in
  let hex c =
    match c with
    | '0' .. '9' -> Some (Char.code c - 48)
    | 'a' .. 'f' -> Some (Char.code c - 87)
    | 'A' .. 'F' -> Some (Char.code c - 55)
    | _ -> None
  in
  (* [None] for a '%' not followed by two hex digits *)
  let rec go i =
    if i >= n then Some (Buffer.contents b)
    else if s.[i] = '%' then
      match if i + 2 < n then (hex s.[i + 1], hex s.[i + 2]) else (None, None) with
      | Some h, Some l ->
          Buffer.add_char b (Char.chr ((h * 16) + l));
          go (i + 3)
      | _ -> None
    else begin
      Buffer.add_char b s.[i];
      go (i + 1)
    end
  in
  go 0

let names_a_host url =
  match String.index_opt url ':' with
  | None -> false
  | Some i ->
      let rest = String.sub url (i + 3) (String.length url - i - 3) in
      let rec stop k = if k < String.length rest && not (String.contains "/\\?#" rest.[k]) then stop (k + 1) else k in
      let stop = stop 0 in
      let authority = String.sub rest 0 stop in
      let authority =
        match String.rindex_opt authority '@' with
        | Some j -> String.sub authority (j + 1) (String.length authority - j - 1)
        | None -> authority
      in
      let host =
        if starts_with ~prefix:"[" authority then
          match String.index_opt authority ']' with Some j -> Some (String.sub authority 1 (j - 1)) | None -> None
        else
          Some (match String.index_opt authority ':' with Some j -> String.sub authority 0 j | None -> authority)
      in
      match Option.bind host percent_decode with
      | None -> false
      | Some h ->
          String.exists (fun c -> c <> '.' && c <> ':') h
          && not (String.exists (fun c -> Char.code c <= 0x20 || Char.code c = 0x7F) h)

let loopback_http url =
  let rest = String.sub url 7 (String.length url - 7) in
  List.exists
    (fun host ->
      starts_with ~prefix:host rest
      &&
      let tail = String.sub rest (String.length host) (String.length rest - String.length host) in
      let tail =
        if starts_with ~prefix:":" tail then begin
          let digits = ref 1 in
          while !digits < String.length tail && tail.[!digits] >= '0' && tail.[!digits] <= '9' do
            incr digits
          done;
          if !digits = 1 then "x" else String.sub tail !digits (String.length tail - !digits)
        end
        else tail
      in
      tail = "" || starts_with ~prefix:"/" tail)
    [ "localhost"; "127.0.0.1"; "[::1]" ]

let check_base_url url =
  let ok =
    (not (String.exists (fun c -> Char.code c < 0x20 || Char.code c = 0x7F) url))
    &&
    (starts_with ~prefix:"https://" url || (starts_with ~prefix:"http://" url && loopback_http url)) && names_a_host url
  in
  if not ok then
    invalid_arg
      "base_url must be https:// (http:// only to localhost, 127.0.0.1 or [::1]) and name a host";
  let n = ref (String.length url) in
  while !n > 0 && url.[!n - 1] = '/' do
    decr n
  done;
  String.sub url 0 !n

let check_duration what d =
  if Float.is_nan d || d <= 0. || Float.abs d = Float.infinity then
    invalid_arg (what ^ " must be a finite number of seconds above 0")

(* the backoff's jitter *)
let rng = Random.State.make_self_init ()

let create ?(base_url = Vocabulary.default_base_url) ?(timeout = 30.) ?(max_retries = 2) ?(max_retry_wait = 10.)
    ?transport ?(sleep = Unix.sleepf) ?(clock = Unix.gettimeofday) ?monotonic
    ?(random = fun () -> Random.State.float rng 1.) api_key =
  check_key api_key;
  let base_url = check_base_url base_url in
  check_duration "timeout" timeout;
  if Float.is_nan max_retry_wait then invalid_arg "max_retry_wait must be a number";
  let transport = match transport with Some t -> t | None -> Curl_transport.create () in
  {
    api_key = Secret.make api_key;
    base_url;
    timeout;
    max_retries = max 0 max_retries;
    max_retry_wait = Float.max 0. max_retry_wait;
    transport;
    sleep;
    clock;
    monotonic = Option.value monotonic ~default:clock;
    random;
  }

(* A client for one call (or a few) with another per-attempt timeout; it shares everything else. *)
let with_timeout c timeout =
  check_duration "request_timeout" timeout;
  { c with timeout }

(* ---- Retry-After ---- *)

let months = [ "Jan"; "Feb"; "Mar"; "Apr"; "May"; "Jun"; "Jul"; "Aug"; "Sep"; "Oct"; "Nov"; "Dec" ]
let days_short = [ "Mon"; "Tue"; "Wed"; "Thu"; "Fri"; "Sat"; "Sun" ]
let days_long = [ "Monday"; "Tuesday"; "Wednesday"; "Thursday"; "Friday"; "Saturday"; "Sunday" ]

let index_of x l =
  let rec go i = function [] -> None | y :: r -> if x = y then Some i else go (i + 1) r in
  go 0 l

let all_digits s = s <> "" && String.for_all (fun c -> c >= '0' && c <= '9') s

(* Days since 1970-01-01 of a civil date (proleptic Gregorian). *)
let days_from_civil y m d =
  let y = if m <= 2 then y - 1 else y in
  let era = (if y >= 0 then y else y - 399) / 400 in
  let yoe = y - (era * 400) in
  let mp = (m + 9) mod 12 in
  let doy = ((153 * mp) + 2) / 5 + d - 1 in
  let doe = (yoe * 365) + (yoe / 4) - (yoe / 100) + doy in
  (era * 146097) + doe - 719468

let epoch_of ~year ~month ~day ~time =
  match String.split_on_char ':' time with
  | [ h; mi; s ] when List.for_all (fun x -> String.length x = 2 && all_digits x) [ h; mi; s ] ->
      let h = int_of_string h and mi = int_of_string mi and s = int_of_string s in
      let leap = (year mod 4 = 0 && year mod 100 <> 0) || year mod 400 = 0 in
      let mdays = [| 31; (if leap then 29 else 28); 31; 30; 31; 30; 31; 31; 30; 31; 30; 31 |] in
      if month < 1 || month > 12 || day < 1 || day > mdays.(month - 1) || h > 23 || mi > 59 || s > 60 then None
      else Some (float_of_int ((days_from_civil year month day * 86400) + (h * 3600) + (mi * 60) + s))
  | _ -> None

let zone_ok = function [] | [ "GMT" ] | [ "UTC" ] -> true | _ -> false

(* IMF-fixdate, RFC 850 and asctime (RFC 9110); a date without a zone counts as UTC. *)
let parse_http_date v =
  let words = List.filter (( <> ) "") (String.split_on_char ' ' v) in
  let num s = if all_digits s && String.length s <= 4 then Some (int_of_string s) else None in
  match words with
  | wd :: d :: mon :: y :: time :: zone
    when String.length wd = 4 && wd.[3] = ',' && List.mem (String.sub wd 0 3) days_short && zone_ok zone -> (
      match (num d, index_of mon months, num y) with
      | Some day, Some m, Some year when String.length d = 2 && String.length y = 4 ->
          epoch_of ~year ~month:(m + 1) ~day ~time
      | _ -> None)
  | wd :: dmy :: time :: zone
    when String.length wd > 1 && wd.[String.length wd - 1] = ','
         && List.mem (String.sub wd 0 (String.length wd - 1)) days_long
         && zone_ok zone -> (
      match String.split_on_char '-' dmy with
      | [ d; mon; y ] when String.length d = 2 && String.length y = 2 -> (
          match (num d, index_of mon months, num y) with
          | Some day, Some m, Some yy ->
              (* two-digit years: 70 to 99 are 19xx, the rest 20xx *)
              let year = if yy < 70 then 2000 + yy else 1900 + yy in
              epoch_of ~year ~month:(m + 1) ~day ~time
          | _ -> None)
      | _ -> None)
  | [ wd; mon; d; time; y ] when List.mem wd days_short -> (
      match (index_of mon months, num d, num y) with
      | Some m, Some day, Some year when String.length y = 4 && String.length d <= 2 ->
          epoch_of ~year ~month:(m + 1) ~day ~time
      | _ -> None)
  | _ -> None

let parse_retry_after ~now (v : string) : int option =
  let t = String.trim v in
  if t = "" then None
  else if all_digits t then
    (* saturates: a value too large is longer than any max_retry_wait *)
    Some (match int_of_string_opt t with Some n -> n | None -> max_int)
  else
    match parse_http_date t with
    | Some date -> Some (max 0 (int_of_float (Float.ceil (date -. now))))
    | None -> None

(* ---- errors from answers ---- *)

(* Whether a text holds 12 characters of the key in a row, a shorter key as a whole, or an address (@, or the %40 a URL
   has for it): a proxy in front of the API can repeat the request, and an error's text ends in logs. *)
let quotes_request c text =
  let key = Secret.reveal c.api_key in
  let run = min 12 (String.length key) in
  let rec go i = i + run <= String.length key && (contains text (String.sub key i run) || go (i + 1)) in
  String.contains text '@' || contains text "%40" || go 0

(* A message or request id that quotes the key or an address is left out. *)
let error_of_answer c ~status ~headers ~body =
  let header_request_id = Transport.header "x-request-id" headers in
  let retry_after = Option.bind (Transport.header "retry-after" headers) (parse_retry_after ~now:(c.clock ())) in
  let kind = kind_of_status status in
  let envelope = Option.map (Json.member "error") (Json.parse_opt body) in
  let code, message =
    match envelope with
    | Some (Json.Object _ as e) -> (
        match Json.member "code" e with
        | Json.String code when List.mem code Vocabulary.error_codes ->
            (code, match Json.member "message" e with Json.String m when not (quotes_request c m) -> m | _ -> code)
        | _ -> ("unexpected_response", Printf.sprintf "Unexpected HTTP %d from the API." status))
    | _ -> ("unexpected_response", Printf.sprintf "Unexpected HTTP %d from the API." status)
  in
  let request_id =
    match envelope with
    | Some e -> (
        match Json.member "request_id" e with
        | Json.String r when not (quotes_request c r) -> Some r
        | _ -> header_request_id)
    | None -> header_request_id
  in
  make ?request_id ?retry_after kind status code message

(* ---- the retry loop ---- *)

let backoff c attempt =
  let base = Float.min 8. (0.5 *. (2. ** float_of_int attempt)) in
  (base /. 2.) +. (c.random () *. base /. 2.)

let pct_encode s =
  let b = Buffer.create (String.length s) in
  String.iter
    (fun ch ->
      match ch with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '-' | '_' | '.' | '~' -> Buffer.add_char b ch
      | ch -> Buffer.add_string b (Printf.sprintf "%%%02X" (Char.code ch)))
    s;
  Buffer.contents b

let url c path query =
  let q = List.map (fun (k, v) -> pct_encode k ^ "=" ^ pct_encode v) query in
  c.base_url ^ path ^ if q = [] then "" else "?" ^ String.concat "&" q

(* The SDK's own bounds on a body, whatever the transport: a read that overruns is a timeout. *)
let guarded_read c ~transfer ~deadline (body : Transport.body) n =
  let start = c.monotonic () in
  let chunk = body.read n in
  let now = c.monotonic () in
  (* a JSON read is late when it waited past the attempt's deadline (bytes already there are always taken) *)
  let late = if transfer then now -. start > c.timeout +. 1. else now > deadline +. 1. && now -. start > 0.25 in
  if late then begin
    body.close ();
    raise (Transport.Transport_error Transport.Timeout)
  end;
  chunk

let read_all c ~transfer ~deadline ?(limit = max_int) (body : Transport.body) =
  let b = Buffer.create 4096 in
  let rec go () =
    if Buffer.length b < limit then
      match guarded_read c ~transfer ~deadline body 65536 with
      | "" -> ()
      | chunk ->
          Buffer.add_string b chunk;
          go ()
  in
  Fun.protect ~finally:body.close go;
  Buffer.contents b

let drain_allowance = function
  | None -> 0.
  | Some b -> Float.of_int (min (String.length b) (4 * 1024 * 1024)) /. (128. *. 1024.)

type 'a outcome = Done of 'a | No_answer of Transport.failure

(* The media type of a results file, and the Accept that asks for one. *)
let csv = "text/csv"

(* Refuses a 2xx that is not CSV, unread: a proxy's web page must never be taken for the results file. *)
let only_csv (response : Transport.response) =
  let value = Option.value ~default:"" (Transport.header "content-type" response.headers) in
  let media_type = String.lowercase_ascii (String.trim (List.hd (String.split_on_char ';' value))) in
  if media_type <> csv then begin
    response.body.close ();
    let said =
      match media_type with
      | "" -> "no content type"
      | "text/html" | "text/plain" | "application/json" -> media_type
      | _ -> "another type" (* a stranger's text is not quoted *)
    in
    fail ?request_id:(Transport.header "x-request-id" response.headers) Email_validation_error response.status
      "unexpected_response"
      (Printf.sprintf "The API answered with something other than CSV (HTTP %d, %s)." response.status said)
  end

(* Sends one call with the retry rules. [on_success] runs on a 2xx answer inside the attempt: a transport failure it
   raises (a JSON body that broke off) follows the rules of a call that got no answer. *)
let perform c ~meth ~path ?(query = []) ?(accept = "application/json") ?(extra_headers = []) ?body ?content_type
    ?idempotency_key ?(transfer = false) ?(accept_status = fun _ -> false)
    (on_success : deadline:float -> Transport.response -> 'a) : 'a =
  let headers =
    [ ("Authorization", "Bearer " ^ Secret.reveal c.api_key); ("Accept", accept); ("User-Agent", user_agent) ]
    @ (match (body, content_type) with Some _, Some ct -> [ ("Content-Type", ct) ] | _ -> [])
    @ extra_headers
    @ match idempotency_key with Some k -> [ ("Idempotency-Key", k) ] | None -> []
  in
  (* a list sent with its key: sending it again makes no second job *)
  let keyed = Option.is_some idempotency_key in
  let allowance = drain_allowance body in
  let request = { Transport.meth; url = url c path query; headers; body; timeout = c.timeout; allowance; transfer } in
  let rec attempt n =
    let deadline = c.monotonic () +. c.timeout +. allowance in
    let result =
      match c.transport request with
      | exception Transport.Transport_error f -> No_answer f
      (* a caller's transport that lets an OS error through still fails inside the error family *)
      | exception Unix.Unix_error _ -> No_answer Transport.Connection
      | answer ->
          (* a header that quotes the key or an address is dropped: it goes into errors *)
          let own = List.filter (fun (_, value) -> not (quotes_request c value)) answer.Transport.headers in
          let response = { answer with Transport.headers = own } in
          if response.status >= 200 && response.status < 300 && accept = csv then only_csv response;
          if (response.status >= 200 && response.status < 300) || accept_status response.status then
            match on_success ~deadline response with
            | v -> Done v
            | exception Transport.Transport_error f -> No_answer f
          else begin
            match read_all c ~transfer ~deadline ~limit:(1024 * 1024) response.body with
            | exception Transport.Transport_error f -> No_answer f
            | text ->
                let e = error_of_answer c ~status:response.status ~headers:response.headers ~body:text in
                (* a 409 with Retry-After: the first upload with this key is still being stored *)
                let arriving = keyed && e.status = 409 && Option.is_some e.retry_after in
                (* a 429 or 503 of a proxy or gateway does not say whether the API got the request: like no answer *)
                let ours =
                  e.code <> "unexpected_response"
                  && match e.request_id with Some id -> String.starts_with ~prefix:"req_" id | None -> false
                in
                let busy = (e.status = 429 || e.status = 503) && e.code <> "key_daily_cap" in
                let retryable = arriving || (busy && (ours || meth = "GET" || keyed)) in
                let wait = match e.retry_after with Some s -> float_of_int s | None -> backoff c n in
                if retryable && n < c.max_retries && wait <= c.max_retry_wait then begin
                  c.sleep wait;
                  Done (attempt (n + 1))
                end
                else raise (Error e)
          end
    in
    match result with
    | Done v -> v
    | No_answer f ->
        if (meth = "GET" || keyed) && n < c.max_retries then begin
          c.sleep (backoff c n);
          attempt (n + 1)
        end
        else raise (match f with Transport.Timeout -> timeout_error () | Transport.Connection -> connection_error ())
  in
  attempt 0

let json_call c ~meth ~path ?query ?idempotency_key ?body decode =
  let body_text, content_type =
    match body with Some j -> (Some (Json.to_string j), Some "application/json") | None -> (None, None)
  in
  perform c ~meth ~path ?query ?idempotency_key ?body:body_text ?content_type (fun ~deadline response ->
      let text = read_all c ~transfer:false ~deadline response.body in
      match Json.parse_opt text with
      | None -> fail ?request_id:(Transport.header "x-request-id" response.headers) Email_validation_error
                  response.status "unexpected_response" msg_not_json
      | Some j -> (
          try decode j
          with Models.Shape _ ->
            fail ?request_id:(Transport.header "x-request-id" response.headers) Email_validation_error
              response.status "unexpected_response" "The API answered with JSON of an unexpected shape."))

(* ---- account operations ---- *)

let validate ?ip_address ?timeout ?fresh c email =
  let opt k f v = Option.map (fun v -> (k, f v)) v in
  let body =
    Json.Object
      (("email", Json.String email)
      :: List.filter_map Fun.id
           [
             opt "ip_address" (fun s -> Json.String s) ip_address;
             opt "timeout" (fun i -> Json.Int i) timeout;
             opt "fresh" (fun b -> Json.Bool b) fresh;
           ])
  in
  json_call c ~meth:"POST" ~path:"/v1/validate" ~body Models.validation_result_of_json

let credits c = json_call c ~meth:"GET" ~path:"/v1/credits" Models.credits_of_json

let usage ?from ?to_ ?group_by c =
  let query =
    List.filter_map
      (fun (k, v) -> Option.map (fun v -> (k, v)) v)
      [ ("from", from); ("to", to_); ("group_by", group_by) ]
  in
  json_call c ~meth:"GET" ~path:"/v1/usage" ~query Models.usage_of_json

let status c = json_call c ~meth:"GET" ~path:"/v1/status" Models.service_status_of_json
