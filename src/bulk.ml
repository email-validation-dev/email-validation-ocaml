(* Bulk jobs: create, get, start, cancel, wait, results (whole, stream, range) and download with resume. *)

open Errors

type input =
  | Emails of string list  (** sent as JSON *)
  | Text of string  (** file content (never a path) *)
  | Bytes of bytes  (** file content *)
  | Path of string  (** a file on disk, read once *)
  | Channel of in_channel  (** read to its end once, then sent from memory *)

type column = Index of int | Name of string

(* Which rows of the results: every row, or a non-empty list of statuses. *)
type filter = All | Statuses of string list

let filter_status s = Statuses [ s ]

let is_job_id id =
  String.length id = 26
  && String.sub id 0 4 = "job_"
  && String.for_all
       (fun c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z'))
       (String.sub id 4 22)

let check_job_id id = if not (is_job_id id) then fail Invalid_request_error 0 "invalid_request" msg_bad_job_id

let check_filter = function
  | All -> ()
  | Statuses [] -> invalid_arg "filter: give at least one status (or All)"
  | Statuses l ->
      List.iter (fun s -> if not (Vocabulary.is_status s) then invalid_arg ("filter: not a status: " ^ s)) l

let filter_param = function All -> "all" | Statuses l -> String.concat "," l
let bool_param b = if b then "true" else "false"

let check_range r =
  if r = "" || String.exists (fun c -> Char.code c < 0x20 || Char.code c = 0x7F) r then
    invalid_arg "range must be a byte range such as bytes=0-1048575"

let read_channel ic =
  let b = Buffer.create 65536 in
  let chunk = Bytes.create 65536 in
  let rec go () =
    match input ic chunk 0 65536 with
    | 0 -> ()
    | n ->
        Buffer.add_subbytes b chunk 0 n;
        go ()
  in
  go ();
  Buffer.contents b

(* The caller's Idempotency-Key, checked, or a new random one for this call. *)
let list_key = function
  | Some k ->
      if k = "" || String.length k > 255 || String.exists (fun ch -> ch < '!' || ch > '~') k then
        invalid_arg "idempotency_key must be 1 to 255 visible ASCII characters without spaces";
      k
  | None -> (
      match In_channel.with_open_bin "/dev/urandom" (fun ic -> really_input_string ic 16) with
      | bytes ->
          String.to_seq bytes
          |> Seq.map (fun ch -> Printf.sprintf "%02x" (Char.code ch))
          |> List.of_seq |> String.concat ""
      | exception (Sys_error _ | End_of_file) ->
          invalid_arg "no secure random source for the Idempotency-Key: pass your own idempotency_key")

(* [idempotency_key] (1 to 255 visible ASCII characters, no personal data) is your own key for this list, the same each
   time you send the same list, such as the SHA-256 of the file: within 24 hours the API answers with the first job and
   charges nothing again. Without it each call sends a new random key, which protects only that call's own retries. *)
let create ?(content_type = "text/csv") ?column ?has_header ?start ?webhook_endpoint_id ?idempotency_key
    (c : Client.t) (input : input) : Models.bulk_job =
  if content_type <> "text/csv" && content_type <> "text/plain" then
    invalid_arg "content_type must be text/csv or text/plain";
  let query =
    List.filter_map Fun.id
      [
        Option.map (function Index i -> ("column", string_of_int i) | Name n -> ("column", n)) column;
        Option.map (fun b -> ("has_header", bool_param b)) has_header;
        Option.map (fun b -> ("start", bool_param b)) start;
        Option.map (fun w -> ("webhook_endpoint_id", w)) webhook_endpoint_id;
      ]
  in
  let idempotency_key = list_key idempotency_key in
  match input with
  | Emails emails ->
      Client.json_call c ~meth:"POST" ~path:"/v1/bulk" ~query ~idempotency_key
        ~body:(Json.Object [ ("emails", Json.Array (List.map (fun e -> Json.String e) emails)) ])
        Models.bulk_job_of_json
  | Text _ | Bytes _ | Path _ | Channel _ ->
      let body =
        match input with
        | Text s -> s
        | Bytes b -> Bytes.unsafe_to_string (Bytes.copy b)
        | Path p -> In_channel.with_open_bin p In_channel.input_all
        | Channel ic -> read_channel ic
        | Emails _ -> assert false
      in
      Client.perform c ~meth:"POST" ~path:"/v1/bulk" ~query ~idempotency_key ~body ~content_type ~transfer:true
        (fun ~deadline response ->
          let text = Client.read_all c ~transfer:true ~deadline response.body in
          match Json.parse_opt text with
          | None ->
              fail ?request_id:(Transport.header "x-request-id" response.headers) Email_validation_error
                response.status "unexpected_response" msg_not_json
          | Some j -> (
              try Models.bulk_job_of_json j
              with Models.Shape _ ->
                fail Email_validation_error response.status "unexpected_response"
                  "The API answered with JSON of an unexpected shape."))

let job_call meth suffix (c : Client.t) id =
  check_job_id id;
  Client.json_call c ~meth ~path:("/v1/bulk/" ^ id ^ suffix) Models.bulk_job_of_json

let get c id = job_call "GET" "" c id
let start c id = job_call "POST" "/start" c id
let cancel c id = job_call "DELETE" "" c id

(* Polls [get] every [interval] seconds (at least 1, default 5) until the job ends or waits in ready with an error
   code. Past [timeout] it raises [Connection_error] [timeout]. Call [start] first for a job created with
   [~start:false]. *)
let wait ?(interval = 5.) ?timeout ?on_progress (c : Client.t) id =
  check_job_id id;
  let interval = if Float.is_nan interval then 5. else Float.max 1. interval in
  let deadline =
    Option.map (fun t -> c.monotonic () +. if Float.is_nan t then 0. else Float.max 0. t) timeout
  in
  let rec loop () =
    let job = get c id in
    Option.iter (fun f -> f job) on_progress;
    if Vocabulary.is_terminal_bulk_job_status job.job_status then job
    else if job.job_status = "ready" && Option.value job.error_code ~default:"" <> "" then job
    else
      match deadline with
      | Some d when c.monotonic () +. interval > d ->
          (* the status only when it is one of ours: the answer could quote the key *)
          let known = List.mem job.job_status Vocabulary.bulk_job_statuses in
          let state = if known then job.job_status else "in an unknown state" in
          fail Connection_error 0 "timeout" (Printf.sprintf "Bulk job %s is still %s." id state)
      | _ ->
          c.sleep interval;
          loop ()
  in
  loop ()

let results_query ?(filter = All) ?columns ?escape_formulas ~explicit_filter () =
  check_filter filter;
  List.filter_map Fun.id
    [
      (if explicit_filter then Some ("filter", filter_param filter) else None);
      Option.map (fun v -> ("columns", v)) columns;
      Option.map (fun b -> ("escape_formulas", bool_param b)) escape_formulas;
    ]

(* A 2xx transfer whose body breaks off is never sent again: its bytes may already be with the caller. *)
let no_retry f =
  try f () with
  | Transport.Transport_error Transport.Timeout -> raise (timeout_error ())
  | Transport.Transport_error Transport.Connection -> raise (connection_error ())

let refuse_range (response : Transport.response) =
  response.body.close ();
  fail ?request_id:(Transport.header "x-request-id" response.headers) Invalid_request_error response.status
    "invalid_request" msg_range_refused

let open_results ?filter ?columns ?escape_formulas ?range (c : Client.t) id k =
  check_job_id id;
  Option.iter check_range range;
  let query = results_query ?filter ?columns ?escape_formulas ~explicit_filter:(filter <> None) () in
  let extra_headers = match range with Some r -> [ ("Range", r) ] | None -> [] in
  Client.perform c ~meth:"GET" ~path:("/v1/bulk/" ^ id ^ "/results") ~query ~accept:"text/csv" ~extra_headers
    ~transfer:true (fun ~deadline response ->
      if range <> None && response.status <> 206 then refuse_range response;
      no_retry (fun () -> k ~deadline response))

(* The CSV bytes unchanged. With [range] the answer must be a part (206); a shape the API cannot serve in parts
   raises [Invalid_request_error] without reading the body. *)
let results ?filter ?columns ?escape_formulas ?range c id =
  open_results ?filter ?columns ?escape_formulas ?range c id (fun ~deadline response ->
      Client.read_all c ~transfer:true ~deadline response.body)

type stream = {
  read : unit -> string;  (** the next bytes; "" at the end; each read waits at most the client's timeout *)
  close : unit -> unit;
}

let results_stream ?filter ?columns ?escape_formulas ?range (c : Client.t) id =
  open_results ?filter ?columns ?escape_formulas ?range c id (fun ~deadline:_ response ->
      let body = response.body in
      let read () =
        try Client.guarded_read c ~transfer:true ~deadline:0. body 65536 with
        | Transport.Transport_error f ->
            body.close ();
            raise (match f with Transport.Timeout -> timeout_error () | Transport.Connection -> connection_error ())
      in
      { read; close = body.close })

(* ---- download ---- *)

let shape_key filter columns escape_formulas =
  let f = match filter with All -> "all" | Statuses l -> String.concat "+" l in
  let cols = match columns with None | Some "original" -> "original" | Some _ -> "email_only" in
  let esc = match escape_formulas with None | Some true -> "escaped" | Some false -> "raw" in
  Printf.sprintf "%s-%s-%s" f cols esc

(* Of the single statuses the API serves only valid, invalid and unknown in parts: catch_all and disposable share one
   stored file, so either alone is answered with the whole file, built on the fly. *)
let resumable filter columns escape_formulas =
  (match columns with None | Some "original" -> true | Some _ -> false)
  &&
  match filter with
  | All -> true
  | Statuses [ ("valid" | "invalid" | "unknown") ] -> escape_formulas = Some false
  | Statuses _ -> false

let file_error path what = raise (Sys_error (path ^ ": " ^ what))

(* The destination: a symbolic link resolved fully; it must be a regular file when it exists. *)
let settle_destination path =
  let dest =
    match Unix.lstat path with
    | { Unix.st_kind = Unix.S_LNK; _ } -> (
        try Unix.realpath path with Unix.Unix_error _ -> file_error path "the symbolic link does not resolve")
    | _ -> path
    | exception Unix.Unix_error (Unix.ENOENT, _, _) -> path
  in
  match Unix.stat dest with
  | { Unix.st_kind = Unix.S_REG; _ } -> dest
  | _ -> file_error path "not a regular file"
  | exception Unix.Unix_error (Unix.ENOENT, _, _) -> dest
  | exception Unix.Unix_error (e, _, _) -> file_error path (Unix.error_message e)

let file_size p = match Unix.stat p with s -> Some s.Unix.st_size | exception Unix.Unix_error _ -> None

let parse_content_range v =
  (* exactly "bytes <start>-<last>/<total>", ASCII digits *)
  let digits s = s <> "" && String.length s <= 18 && String.for_all (fun c -> c >= '0' && c <= '9') s in
  match String.split_on_char ' ' v with
  | [ "bytes"; spec ] -> (
      match String.split_on_char '/' spec with
      | [ range; total ] when digits total -> (
          match String.split_on_char '-' range with
          | [ a; b ] when digits a && digits b -> Some (int_of_string a, int_of_string b, int_of_string total)
          | _ -> None)
      | _ -> None)
  | _ -> None

let mismatch status = fail Email_validation_error status "unexpected_response" msg_partial_mismatch

let write_body (c : Client.t) ~deadline (body : Transport.body) fd =
  Fun.protect ~finally:body.close (fun () ->
      let rec go () =
        match Client.guarded_read c ~transfer:true ~deadline body 65536 with
        | "" -> ()
        | chunk ->
            let rec put off =
              if off < String.length chunk then
                put (off + Unix.write_substring fd chunk off (String.length chunk - off))
            in
            put 0;
            go ()
      in
      go ())

(* ---- the partial file: never opened through a link ----

   [download]'s own partial file, "<path>.<job id>.<shape>.part", is checked with lstat before any request: a symbolic
   link, directory, FIFO or anything else but a regular file at its name is refused (and left there), and nothing it
   points to is written. Only a partial file this user owns with one name (one hard link) is continued; any other
   regular file there is replaced (its name removed: a link itself, never what it points to). A new partial file is
   created by the call alone ([O_CREAT; O_EXCL], which never follows a link) with mode 0600; one left by an older
   version is set to 0600 through its open descriptor ([fchmod]). Every step checks it is still that same file (device
   and inode, one name, length): its name just before it is opened to continue, the open file before any byte is
   written, after the body and before the move, and its name once more just before the move.

   OCaml's [Unix] has no [O_NOFOLLOW], so a continued partial file is opened by name right after a check of that name,
   without [O_CREAT] and with [O_NONBLOCK] and [O_NOCTTY]: a link put at the name in that instant can make the open
   reach an existing file it points to, but nothing is created, written or changed there, since the open file is
   checked first. On Windows a partial file is continued without the owner check, no device or inode is compared and
   permissions are not set. *)

let msg_part_not_regular = "The partial download file is not a regular file: remove it."
let msg_part_replaced = "The partial download file was replaced during the download."

type part_file = { fd : Unix.file_descr; id : (int * int) option; mutable closed : bool }

(* Whether a partial file found before the request (its lstat) may be continued: a regular file with one name, owned
   by [euid] (not checked on Windows). *)
let part_continuable (st : Unix.stats) euid =
  st.st_kind = Unix.S_REG && st.st_nlink = 1 && (Sys.win32 || st.st_uid = euid)

let identity (st : Unix.stats) = if Sys.win32 then None else Some (st.st_dev, st.st_ino)
let same_id id (st : Unix.stats) = st.st_kind = Unix.S_REG && st.st_nlink = 1 && identity st = id
let same_part p st = same_id p.id st

(* The partial file's own lstat before any request (None when there is none); anything but a regular file at its
   name is refused. *)
let find_part part =
  match Unix.lstat part with
  | { Unix.st_kind = Unix.S_REG; _ } as st -> Some st
  | _ -> raise (Sys_error msg_part_not_regular)
  | exception Unix.Unix_error (Unix.ENOENT, _, _) -> None
  | exception Unix.Unix_error (e, _, _) -> file_error part (Unix.error_message e)

let close_part p =
  if not p.closed then begin
    p.closed <- true;
    try Unix.close p.fd with Unix.Unix_error _ -> ()
  end

let fail_part p message =
  close_part p;
  raise (Sys_error message)

let fstat_part p = try Unix.fstat p.fd with Unix.Unix_error _ -> fail_part p msg_part_replaced

(* The open file's permission bits set to [perm] through its descriptor, never by name (not on Windows). *)
let tighten p (st : Unix.stats) perm =
  if (not Sys.win32) && st.st_perm <> perm then
    try Unix.fchmod p.fd perm with Unix.Unix_error (e, _, _) -> fail_part p (Unix.error_message e)

(* The partial file [found] before the request, opened to continue it: only the very file checked (same device and
   inode, one name, same length), set to 0600. *)
let continue_part part (found : Unix.stats) =
  let id = identity found in
  (match Unix.lstat part with
  | st when same_id id st && st.st_size = found.st_size -> ()
  | _ -> raise (Sys_error msg_part_replaced)
  | exception Unix.Unix_error _ -> raise (Sys_error msg_part_replaced));
  let fd =
    try Unix.openfile part [ Unix.O_WRONLY; Unix.O_APPEND; Unix.O_NONBLOCK; Unix.O_NOCTTY; Unix.O_CLOEXEC ] 0
    with Unix.Unix_error _ -> raise (Sys_error msg_part_replaced)
  in
  let p = { fd; id; closed = false } in
  let st = fstat_part p in
  if not (same_part p st && st.st_size = found.st_size) then fail_part p msg_part_replaced;
  (* a partial file left by an older version: readable by its owner only from now on *)
  tighten p st 0o600;
  p

(* A new partial file of this call's own, readable by its owner only: whatever sits at its name is removed first (a
   link itself, never what it points to), and the exclusive create fails rather than open a name that came back. *)
let create_part part =
  (try Unix.unlink part with
  | Unix.Unix_error (Unix.ENOENT, _, _) -> ()
  | Unix.Unix_error (e, _, _) -> file_error part (Unix.error_message e));
  let fd =
    try Unix.openfile part [ Unix.O_WRONLY; Unix.O_CREAT; Unix.O_EXCL; Unix.O_CLOEXEC ] 0o600
    with Unix.Unix_error (e, _, _) -> file_error part (Unix.error_message e)
  in
  let p = { fd; id = None; closed = false } in
  let st = fstat_part p in
  if not (st.st_kind = Unix.S_REG && st.st_nlink = 1 && st.st_size = 0) then fail_part p msg_part_replaced;
  let p = { p with id = identity st } in
  tighten p st 0o600;
  p

(* The open file's length (still the same file). *)
let part_size p =
  let st = fstat_part p in
  if not (same_part p st) then fail_part p msg_part_replaced;
  st.st_size

(* After the body: still the file this call wrote or checked, [length] bytes long. It gets the permission bits of a
   regular file at [dest] (never a setuid, setgid or sticky bit; a new file there stays 0600), is closed, checked by
   name once more and moved onto [dest]. *)
let finish_part p part dest length =
  let st = fstat_part p in
  if not (same_part p st && st.st_size = length) then fail_part p msg_part_replaced;
  (match Unix.stat dest with
  | { Unix.st_kind = Unix.S_REG; st_perm; _ } -> tighten p st (st_perm land 0o777)
  | _ -> ()
  | exception Unix.Unix_error _ -> ());
  p.closed <- true;
  (try Unix.close p.fd with Unix.Unix_error (e, _, _) -> file_error part (Unix.error_message e));
  (match Unix.lstat part with
  | st when same_part p st && st.st_size = length -> ()
  | _ -> raise (Sys_error msg_part_replaced)
  | exception Unix.Unix_error _ -> raise (Sys_error msg_part_replaced));
  try Unix.rename part dest with Unix.Unix_error (e, _, _) -> file_error dest (Unix.error_message e)

(* Streams the results into "<path>.<job id>.<shape>.part" beside the destination, then moves it onto the
   destination (replacing it, keeping its permission bits). With [resume] (default true) a part left by an
   interrupted call is continued; the file at [path] itself is never read or appended to. Returns the length. A
   symbolic link or other non-file at the partial file's name raises [Sys_error] before any request; only this user's
   own partial file with one name is continued (any other is replaced). A new partial file is readable only by its
   owner (0600), and so is a new file at [path]. *)
let download ?filter ?columns ?escape_formulas ?(resume = true) (c : Client.t) id path =
  check_job_id id;
  let explicit_filter = filter <> None in
  let filter = Option.value filter ~default:All in
  check_filter filter;
  let dest = settle_destination path in
  let part = Printf.sprintf "%s.%s.%s.part" dest id (shape_key filter columns escape_formulas) in
  let can_resume = resumable filter columns escape_formulas in
  (* before any request: a link or other non-file at the partial file's name is refused (and left there) *)
  let found =
    match find_part part with
    | Some st when resume && can_resume && st.st_size > 0 && part_continuable st (Unix.geteuid ()) -> Some st
    | _ -> None
  in
  let size = match found with Some st -> st.st_size | None -> 0 in
  let query = results_query ~filter ?columns ?escape_formulas ~explicit_filter () in
  let get ?range k =
    let extra_headers = match range with Some r -> [ ("Range", r) ] | None -> [] in
    Client.perform c ~meth:"GET" ~path:("/v1/bulk/" ^ id ^ "/results") ~query ~accept:"text/csv" ~extra_headers
      ~transfer:true ~accept_status:(fun s -> range <> None && s = 416) k
  in
  let file = ref None in
  (* the partial file [opening] gives, kept to be closed whatever happens; the body is closed if it fails *)
  let opened (body : Transport.body) opening =
    Option.iter close_part !file;
    match opening () with
    | p ->
        file := Some p;
        p
    | exception e ->
        body.close ();
        raise e
  in
  let fresh ~deadline (response : Transport.response) =
    let p = opened response.body (fun () -> create_part part) in
    no_retry (fun () -> write_body c ~deadline response.body p.fd)
  in
  let run () =
    match found with
    | Some found ->
        get ~range:(Printf.sprintf "bytes=%d-" size) (fun ~deadline response ->
            let content_range = Transport.header "content-range" response.headers in
            if response.status = 416 then begin
              if content_range = Some (Printf.sprintf "bytes */%d" size) then begin
                (* already complete: still the very file checked *)
                ignore (opened response.body (fun () -> continue_part part found));
                response.body.close ()
              end
              else begin
                let text = try Client.read_all c ~transfer:true ~deadline ~limit:65536 response.body with _ -> "" in
                (try Sys.remove part with Sys_error _ -> ());
                raise (Error (Client.error_of_answer c ~status:416 ~headers:response.headers ~body:text))
              end
            end
            else if response.status = 206 then begin
              match Option.bind content_range parse_content_range with
              | Some (first, last, total) when first = size && last >= first && total > last ->
                  (* the very file checked before the request (never a link put there meanwhile) *)
                  let p = opened response.body (fun () -> continue_part part found) in
                  no_retry (fun () -> write_body c ~deadline response.body p.fd);
                  if part_size p <> total then mismatch 206
              | _ ->
                  response.body.close ();
                  mismatch 206
            end
            else fresh ~deadline response)
    | None -> get fresh
  in
  (try
     run ();
     match !file with
     | Some p -> finish_part p part dest (part_size p)
     | None -> raise (Sys_error msg_part_replaced)
   with e ->
     Option.iter close_part !file;
     if not can_resume then (try Sys.remove part with Sys_error _ -> ());
     raise e);
  Option.value (file_size dest) ~default:0
