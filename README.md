# email-validation.org OCaml SDK

The official OCaml client for the [email-validation.org](https://email-validation.org) API: validate addresses, read
credits, usage and service status, run bulk jobs and verify webhooks. It needs OCaml 5.1 or later (tested on OCaml
5.5.2 with dune 3.25.0) and uses only the libraries that come with the compiler (`unix` and `threads`): its own JSON
reader and writer, and its own SHA-256 for webhook signatures. The built-in transport runs the `curl` command-line
tool, which macOS and most Linux systems ship (TLS, proxies and certificates are curl's); you can plug in any other
HTTP stack instead.

The SDK is for macOS and Linux. On Windows, use WSL.

Documentation: https://email-validation.org/docs/sdks/ocaml/

## Install

Get the release beside your program, where dune builds the two together:

```sh
git clone --depth 1 --branch v1.0.2 https://github.com/email-validation-dev/email-validation-ocaml.git
```

Then depend on the library in your `dune` file:

```dune
(executable (name app) (libraries email_validation))
```

opam can install the library from the same address instead (not tried with opam itself yet):

```sh
opam pin add email_validation "git+https://github.com/email-validation-dev/email-validation-ocaml.git#v1.0.2"
```

## Quick start

```ocaml
let () =
  let client = Email_validation.create (Sys.getenv "EV_API_KEY") in
  let r = Email_validation.validate client "accepted@sandbox.email-validation.org" in
  Printf.printf "%s %s %s\n" r.status r.reason r.action
```

Every result has one of five statuses: `valid`, `invalid`, `catch_all`, `unknown` and `disposable`, with a `reason`
and the `action` to take (`send`, `send_with_caution`, `remove`, `retry_later`).

## Client options

```ocaml
let () =
  let client =
    Email_validation.create ~base_url:Email_validation.eu_base_url ~timeout:20. ~max_retries:3 ~max_retry_wait:5.
      (Sys.getenv "EV_API_KEY")
  in
  let quick = Email_validation.with_timeout client 8. in
  Printf.printf "%d\n" (Email_validation.credits quick).balance
```

- `api_key` (the last argument): required, visible ASCII characters only (no whitespace).
- `~base_url`: default `https://api.email-validation.org`; `eu_base_url` (`https://api-eu.email-validation.org`) for
  EU data residency (validated and stored in the EU). Must be `https://` (plain `http://` only to `localhost`,
  `127.0.0.1` or `[::1]`).
- `~timeout`: seconds per attempt, default 30. For JSON calls (validate, credits, usage, status, a job's state, start,
  cancel, an upload of a list) it bounds the whole attempt. For transfers (a file upload, results, the results
  stream, `download`) it is an idle timeout: the longest time without a byte sent or received.
- `with_timeout client d`: a client for one call (or a few) with another `timeout`, sharing everything else (the
  `request_timeout` of the other SDKs).
- `~max_retries` (default 2) and `~max_retry_wait` (default 10 s): see
  [Retries, timeouts and cancellation](#retries-timeouts-and-cancellation).
- `~transport`: replaces the built-in HTTP client (see [Bring your own HTTP client](#bring-your-own-http-client)).

A wrong argument (a missing key, an `http://` URL to another host, a zero timeout) raises `Invalid_argument` before
any request. Build the client once and share it between threads: it is immutable.

## Validate an address

```ocaml
let () =
  let client = Email_validation.create (Sys.getenv "EV_API_KEY") in
  let r =
    Email_validation.validate ~ip_address:"203.0.113.7" ~timeout:10 ~fresh:true client
      "accepted@sandbox.email-validation.org"
  in
  (* disposable: a throwaway address, its check finished or not *)
  if r.action = Email_validation.action_remove || r.disposable = Some true then
    print_endline ("refuse this address: " ^ r.reason);
  Option.iter (fun s -> print_endline ("did you mean " ^ s)) r.did_you_mean;
  Printf.printf "%d credit(s), request %s\n" r.credits_used r.request_id
```

For a sign-up form, follow the
[sign-up guide's rules](https://email-validation.org/docs/guides/signup-form-validation/#decide). They also
refuse a throwaway address whose check did not finish: its action is `retry_later`, but `disposable` is true.

`~timeout` here is the time in seconds the service may spend (5 to 15, default 10); keep the client's `timeout` a few
seconds above it. Values the SDK does not know yet (a new reason or provider) are kept as the API sent them.
Sandbox addresses `<reason>@sandbox.email-validation.org` (`sandbox_address "greylisted"`) are free and answer that
reason.

## Credits, usage and status

```ocaml
let () =
  let client = Email_validation.create (Sys.getenv "EV_API_KEY") in
  Printf.printf "%d\n" (Email_validation.credits client).balance;
  (match (Email_validation.usage ~from:"2026-11-01" ~to_:"2026-11-20" client).items with
  | Email_validation.Days days -> List.iter (fun (d : Email_validation.usage_day) -> print_endline d.date) days
  | _ -> ());
  (match (Email_validation.usage ~group_by:"key" client).items with
  | Email_validation.Keys keys -> List.iter (fun (k : Email_validation.usage_by_key) -> print_endline k.key_id) keys
  | _ -> ());
  print_endline (Email_validation.status client).overall
```

## Bulk jobs

```ocaml
let () =
  let module Bulk = Email_validation.Bulk in
  let client = Email_validation.create (Sys.getenv "EV_API_KEY") in
  let job = Bulk.create client (Bulk.Emails [ "accepted@sandbox.email-validation.org"; "catch_all@sandbox.email-validation.org" ]) in
  let job = Bulk.wait ~on_progress:(fun j -> Printf.printf "%s %d\n" j.job_status j.processed) client job.id in
  match (job.job_status, job.error_code) with
  | "completed", _ ->
      (* all rows, to a file, resumed after an interruption: mail only the rows whose ev_action is "send" *)
      let bytes = Bulk.download client job.id "results.csv" in
      Printf.printf "%d bytes in results.csv\n" bytes
  | status, code ->
      (* failed, cancelled or expired; or still ready: it could not start, e.g. insufficient_credits
         (buy credits, then start that job) *)
      failwith (Printf.sprintf "job %s: %s (%s)" job.id status (Option.value ~default:"-" code))
```

Each example creates one job: copy one of them, not several (every `create` is a new job, and a job that starts uses
credits). From file content:

```ocaml
let () =
  let module Bulk = Email_validation.Bulk in
  let client = Email_validation.create (Sys.getenv "EV_API_KEY") in
  let job = Bulk.create ~content_type:"text/plain" client (Bulk.Text "accepted@sandbox.email-validation.org\n") in
  print_endline job.id
```

From a channel:

```ocaml
let () =
  let module Bulk = Email_validation.Bulk in
  let client = Email_validation.create (Sys.getenv "EV_API_KEY") in
  let job = In_channel.with_open_bin "list.txt" (fun ic -> Bulk.create ~content_type:"text/plain" client (Bulk.Channel ic)) in
  print_endline job.id
```

This is your own list: the job starts by itself and spends credits, at most one for each address.

From a file on disk, created with `~start:false` and reviewed before it starts, then the calls on a job:

```ocaml
let () =
  let module Bulk = Email_validation.Bulk in
  let client = Email_validation.create (Sys.getenv "EV_API_KEY") in
  let job = ref (Bulk.create ~column:(Bulk.Name "email") ~start:false client (Bulk.Path "list.csv")) in
  (* ~start:false: the job is analyzed first, and a start before it is ready answers 409. Poll until it is ready. *)
  let deadline = Unix.gettimeofday () +. 600. in
  while (!job).job_status = "analyzing" && Unix.gettimeofday () < deadline do
    Unix.sleepf 5.;
    job := Bulk.get client (!job).id
  done;
  (* still analyzing at the deadline, or failed *)
  if (!job).job_status <> "ready" then failwith ("not ready: " ^ (!job).job_status);
  Printf.printf "%s: %d addresses to check\n" (!job).id (Option.value ~default:0 (!job).unique_emails)
```

Stop here and look at the number: nothing has started, and nothing is charged yet. Starting a list of your own spends
credits, at most one for each address counted. To start it, use the id printed above:

```ocaml
let () =
  let module Bulk = Email_validation.Bulk in
  let client = Email_validation.create (Sys.getenv "EV_API_KEY") in
  let id = "job_3Fv8QpL2xM7nC1rT9kW4yB" in (* the id printed above *)
  let _ = Bulk.start client id in
  let job = Bulk.wait ~on_progress:(fun j -> Printf.printf "%s %d\n" j.job_status j.processed) client id in
  if job.job_status = "completed" then begin
    let whole = Bulk.results ~filter:(Bulk.Statuses [ "valid"; "catch_all" ]) client job.id in
    let part = Bulk.results ~filter:Bulk.All ~range:"bytes=0-1048575" client job.id in
    let stream = Bulk.results_stream client job.id in
    let rec copy () = match stream.read () with "" -> stream.close () | chunk -> print_string chunk; copy () in
    copy ();
    Printf.printf "%d %d\n" (String.length whole) (String.length part);
    Printf.printf "%d bytes in results.csv\n" (Bulk.download client job.id "results.csv")
  end
```

- For a job created with `~start:false`, call `start` once the job is `ready` (not while it is still `analyzing`: that
  answers `409`), then `wait`; `wait` polls every 5 s (at least 1 s,
  `~interval`), returns when the job ends or waits in `ready` with an `error_code`, and raises `Connection_error`
  (`timeout`) past its `~timeout`.
- `Text` is the file's content, never a path: use `Path` for a file.
- `results` gives the bytes unchanged; with `~range` the answer must be a part, and a shape the API cannot serve in
  parts (several statuses, `catch_all` or `disposable` alone, `email_only`, one status with formula escaping) raises
  `Invalid_request_error`.
- `download` streams into `results.csv.<job id>.<shape>.part` beside the destination and moves it onto the
  destination when complete (replacing what was there, keeping its permission bits; a symbolic link is followed and
  its target replaced; a directory, FIFO or device is refused with `Sys_error`). With `~resume` (default true) a part
  left by an interrupted call is continued, never the file at the destination. If it fails with "The partial download
  does not match the result file.", call again with `~resume:false`. Nothing is written through a link at the partial
  file's name: a symbolic link or other non-file there is a `Sys_error` before any request, and only your own partial
  file with one name is continued (any other is replaced). A new partial file is readable only by its owner (`0600`),
  and so is a new file at the destination; one replaced during the download is a `Sys_error`. OCaml's `Unix` opens
  no file with `O_NOFOLLOW`, so a partial file is continued by name right after a check of that name: a link put
  there in that instant can make the open reach a file it points to, which is then refused before anything is
  written. Download into a folder only you can write to. Run one download per destination at a time; leftover
  `*.part` files beside it can be deleted.

## Handle errors

Every API failure raises `Email_validation.Error` with a `kind`: `Invalid_request_error` (400, 411, 413, other 4xx, a
malformed job id), `Authentication_error` (401), `Insufficient_credits_error` (402), `Permission_denied_error` (403),
`Not_found_error` (404), `Conflict_error` (409), `Rate_limit_error` (429), `Service_unavailable_error` (503),
`Server_error` (500, other statuses, a 3xx) and `Connection_error` (no answer). `Email_validation_error` means a 2xx
that is not JSON. Each error carries `status` (0 when no answer arrived), `code` (the API's code, or
`connection_error`, `timeout`, `unexpected_response`), `message` (for people: never branch on it), `request_id` and
`retry_after`.

```ocaml
let () =
  let client = Email_validation.create (Sys.getenv "EV_API_KEY") in
  match Email_validation.validate client "accepted@sandbox.email-validation.org" with
  | r -> print_endline r.status
  | exception Email_validation.Error { kind = Email_validation.Rate_limit_error; retry_after; _ } ->
      Printf.printf "retry in %d s\n" (Option.value retry_after ~default:1)
  | exception Email_validation.Error ({ code = "insufficient_credits"; _ }) -> print_endline "buy credits"
  | exception Email_validation.Error e -> print_endline (Email_validation.error_to_string e)
```

`error_to_string` (and `Printexc.to_string`) show the kind, status, code and request id.

## Retries, timeouts and cancellation

- The API's `429` and `503` answers are never charged, so they are retried for every call, waiting `Retry-After`
  (seconds or an HTTP date) or a backoff (0.25 to 0.5 s, then 0.5 to 1 s, doubling up to 4 to 8 s), up to `max_retries`
  times and only while the wait is at most `max_retry_wait`. `key_daily_cap` is not retried (the key's cap resets the
  next day).
- A `429` or `503` of something in between (a proxy, a gateway) does not say whether the API got the request: after it
  only a read, and a list with its `Idempotency-Key`, are sent again. A check sent twice could be charged twice.
  Starting a list again yourself is safe: a list that has begun is returned as it is and charged once, so do not cancel
  it because of such an answer.
- Results are taken only from an answer that says `text/csv`. A web page in its place (a company proxy, the sign-in page
  of a hotel network) is an error that names the status and the type, and an older results file stays as it was. If you
  put an HTTP client of your own into the SDK, it has to pass the answer's `Content-Type` on: without it, results are
  refused.
- Network failures and timeouts are retried only for `GET` requests and `Bulk.create`. A validation, start or cancel
  that got no answer is never sent again: it may already have been charged or applied. Nothing else is retried.
- `Bulk.create` sends an `Idempotency-Key`, the same on every attempt of one call, so a list whose answer was lost is
  sent again and still makes one job, charged once. That key is random and ends with the call. **If your program may
  run twice** (a cron job, a queue, a restart), pass your own `~idempotency_key`, the same for the same list, such as
  the SHA-256 of the file: within 24 hours the API answers with the first job, also when that one failed or was
  canceled. The API does not compare the content: another list of the same size under the same key gets the first job.
  The same key with another size, type or option is a conflict (`409`). A conflict with a `Retry-After` means the
  first upload is still being stored: look for its job before you send the list without that key.
- A `Bulk.create` that still ends in a `Connection_error` (`timeout` or `connection_error`) may still have created the
  job (with `start` true it runs and is charged). Call it again with the same key of your own; without one, look first
  under **Bulk lists** in the dashboard (`/app/bulk/`, where an API job is an "Untitled list" with its upload time). A
  webhook cannot tell you: an API job sends `bulk.completed` / `bulk.failed` only to the endpoint passed as
  `~webhook_endpoint_id`, and only when it ends.
- Timeouts: see `~timeout` and `with_timeout` in [Client options](#client-options).
- Cancellation: not available in this language (the calls are synchronous); bound a call with `with_timeout`.

## Verify webhooks

```ocaml
let () =
  let secret = "whsec_MfKQ9r8GKYqrTwjUPD8ILPZIo2LaLaSw" in
  let raw_body = {|{"type":"webhook.test","timestamp":"2026-11-20T00:00:00.000Z","data":{}}|} in
  let signature = Email_validation.sign_webhook ~msg_id:"msg_1" ~timestamp:1795132800 ~secret raw_body in
  let headers =
    Email_validation.Pairs
      [ ("webhook-id", "msg_1"); ("webhook-timestamp", "1795132800"); ("webhook-signature", signature) ]
  in
  match Email_validation.verify_webhook ~tolerance:300 ~now:1795132800 ~secret ~headers raw_body with
  | event -> print_endline (Option.value event.event_type ~default:"?")
  | exception Email_validation.Webhook_verification_error m -> print_endline ("refused: " ^ m)
```

Pass the raw request body (never a re-encoded one) and the request headers: `Pairs` (name/value pairs, names may
repeat), `Lists` (a name with all its values) or `Table` (a `Hashtbl`); names in any case, repeated values joined.
The timestamp must be within `~tolerance` seconds of now (default 300). Deduplicate on the `webhook-id` header
(retries reuse it), answer `2xx` quickly, and answer `400` to a failed check. `webhook.test` events come from "Send
test" in the dashboard. `Email_validation.Models.bulk_event_data event` gives the typed data of a bulk event.

## Constants

```ocaml
let () =
  let open Email_validation in
  Printf.printf "%s %d %s %d\n" (String.concat "," statuses) (List.length reasons) (String.concat "," actions)
    (List.length smtp_providers);
  ignore (reasons_by_status, reason_info "greylisted", bulk_job_statuses, terminal_bulk_job_statuses);
  ignore (bulk_job_error_codes, error_codes, client_error_codes, webhook_events);
  Printf.printf "%b %b %s\n" (is_status "valid") (is_reason "no_mailbox") (sandbox_address "accepted");
  Printf.printf "%s %s %s %d %s\n" default_base_url eu_base_url sandbox_domain default_webhook_tolerance sdk_version
```

## Bring your own HTTP client

A transport is a function `Email_validation.Transport.request -> Email_validation.Transport.response` that sends one
attempt and returns once the answer's head has arrived; the body is pulled with `read n` (returning `""` at its end)
and released with `close`. Raise `Transport_error Timeout` or `Transport_error Connection` when no answer arrived.

```ocaml
let () =
  let module T = Email_validation.Transport in
  let my_transport (request : T.request) : T.response =
    (* send request.meth to request.url with request.headers and request.body (when Some), honouring
       request.timeout (and request.allowance on an upload); then: *)
    ignore request;
    { T.status = 200; headers = [ ("Content-Type", "application/json") ];
      body = T.string_body {|{"balance":0,"debt":0,"pending":0,"lots":[]}|} }
  in
  let client = Email_validation.create ~transport:my_transport ~timeout:10. (Sys.getenv "EV_API_KEY") in
  Printf.printf "%d\n" (Email_validation.credits client).balance
```

Your stack must not retry by itself (turn off any retrying middleware), must send every non-`GET` request on a fresh
connection that is never reused, must close a connection whose answer it did not read to the end, must not follow
redirects, and must keep its waits within the bounds it is given. When `request.transfer` is true, `timeout` is an
idle bound with no total limit: turn off any client-wide total timeout, or it cuts a slow but moving upload or
download (an upload cut after the server has it may still create the job). The SDK still turns a read that overruns its bound
into a `timeout`. The built-in transport (`Email_validation.Curl_transport.create ()`) runs one `curl` per attempt
(so no connection is ever reused and nothing is resent behind the SDK's back), reads no `.curlrc`, never follows a
redirect, and hands curl the key and the body through pipes, never on its command line. If curl is killed while the
SDK hands it an upload, the system raises SIGPIPE: on macOS, a program that runs other threads should ignore SIGPIPE
(`Sys.set_signal Sys.sigpipe Sys.Signal_ignore`), as network programs usually do.

## Privacy

The API key travels only in the `Authorization` header: never in a URL, a log line, an error or the printed form of
the client or a request (`Email_validation.to_string` and `Transport.request_to_string` hide it, and the key's type
is abstract). The SDK writes nothing to stdout or stderr and has no telemetry.

## Licence

MIT, see `LICENSE`.
