(* The built-in transport: one run of the curl command-line tool per attempt.

   - The key, the headers and the URL reach curl on its standard input as a config file (never on its command line,
     which other users of the machine can list); a body reaches it through a pipe it reads before connecting, so the
     request leaves with a Content-Length and nothing touches the disk.
   - "-q" first: no .curlrc is read, so nothing turns on redirects, retries or other settings. Redirects are never
     followed (no --location); curl never retries by itself (no --retry); each attempt is its own process, so no
     connection is ever reused and nothing is resent behind the SDK's back.
   - TLS is curl's: the system's certificate store, with the host name checked. Proxy variables
     (https_proxy, no_proxy) apply as for any curl run.
   - Every failure of the machinery (descriptors, the process) is a [Transport_error], never a raw [Unix_error]. *)

let quote v =
  let b = Buffer.create (String.length v + 2) in
  Buffer.add_char b '"';
  String.iter
    (fun c ->
      match c with
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | c when Char.code c < 0x20 || Char.code c = 0x7F -> invalid_arg "a header or URL holds a control character"
      | c -> Buffer.add_char b c)
    v;
  Buffer.add_char b '"';
  Buffer.contents b

(* Spawning is serialized so that only this attempt's child inherits its body pipe. *)
let spawn_lock = Mutex.create ()

let rec waitpid_no_eintr pid =
  match Unix.waitpid [] pid with
  | _, status -> status
  | exception Unix.Unix_error (Unix.EINTR, _, _) -> waitpid_no_eintr pid

let rec write_all fd s off len =
  if len > 0 then
    match Unix.write_substring fd s off len with
    | n -> write_all fd s (off + n) (len - n)
    | exception Unix.Unix_error (Unix.EINTR, _, _) -> write_all fd s off len

(* Writes to curl's pipes in the order it reads them, closing each. A curl that stopped reading gives EPIPE; the
   SIGPIPE that comes with it is held while this thread writes and then discarded (macOS sends it to the whole
   process: a program with other threads there should ignore SIGPIPE, as network programs usually do). *)
let feed writes =
  let blocked = Thread.sigmask Unix.SIG_BLOCK [ Sys.sigpipe ] in
  Fun.protect
    ~finally:(fun () ->
      (try if List.mem Sys.sigpipe (Unix.sigpending ()) then ignore (Thread.wait_signal [ Sys.sigpipe ])
       with Unix.Unix_error _ -> ());
      ignore (Thread.sigmask Unix.SIG_SETMASK blocked))
    (fun () ->
      List.fold_left
        (fun ok (fd, data) ->
          let ok =
            ok
            &&
            try
              write_all fd data 0 (String.length data);
              true
            with Unix.Unix_error _ -> false
          in
          (try Unix.close fd with Unix.Unix_error _ -> ());
          ok)
        true writes)

(* curl's exit status 28 is a timeout (connect or transfer); anything else without an answer, or a status this
   process cannot learn (SIGCHLD ignored: the system reaped the child), is a connection failure. *)
let failure_of_status = function Some (Unix.WEXITED 28) -> Transport.Timeout | _ -> Transport.Connection

type proc = { pid : int; out : Unix.file_descr; mutable reaped : bool; mutable status : Unix.process_status option }

(* Never raises: [None] when the exit status cannot be known. *)
let reap p =
  if not p.reaped then begin
    p.reaped <- true;
    (try Unix.close p.out with Unix.Unix_error _ -> ());
    p.status <- (try Some (waitpid_no_eintr p.pid) with Unix.Unix_error _ -> None)
  end;
  p.status

let kill p =
  if not p.reaped then begin
    (try Unix.kill p.pid Sys.sigkill with Unix.Unix_error _ -> ());
    ignore (reap p)
  end

let fail_with p failure =
  kill p;
  raise (Transport.Transport_error failure)

(* Waits up to [bound] seconds ([None]: no bound) for curl's output, read from a socket with a receive timeout (no
   select, so any descriptor number works); [None] when it stayed silent. *)
let rec read_some p bound buf =
  let start = Unix.gettimeofday () in
  (* a bound already passed still takes the bytes that are there. macOS refuses socket options (EINVAL) once curl
     has exited and closed its end, with its output still unread here: the read below then never blocks (it takes
     those bytes, or sees the end), so no bound is needed *)
  (try Unix.setsockopt_float p.out Unix.SO_RCVTIMEO (match bound with Some b -> Float.max 0.001 b | None -> 0.)
   with Unix.Unix_error (Unix.EINVAL, _, _) -> ());
  match Unix.read p.out buf 0 (Bytes.length buf) with
  | n -> Some n
  | exception Unix.Unix_error ((Unix.EAGAIN | Unix.EWOULDBLOCK), _, _) -> None
  | exception Unix.Unix_error (Unix.EINTR, _, _) ->
      read_some p (Option.map (fun b -> b -. (Unix.gettimeofday () -. start)) bound) buf

let parse_head head =
  match String.split_on_char '\n' head with
  | [] -> None
  | status_line :: lines -> (
      let status_line = String.trim status_line in
      match String.split_on_char ' ' status_line with
      | proto :: code :: _ when String.length proto > 5 && String.sub proto 0 5 = "HTTP/" -> (
          match int_of_string_opt code with
          | Some status when String.length code = 3 ->
              let headers =
                List.filter_map
                  (fun line ->
                    let line = String.trim line in
                    match String.index_opt line ':' with
                    | Some i when i > 0 ->
                        Some (String.sub line 0 i, String.trim (String.sub line (i + 1) (String.length line - i - 1)))
                    | _ -> None)
                  lines
              in
              Some (status, headers)
          | _ -> None)
      | _ -> None)

let find_sub s sub from =
  let n = String.length s and m = String.length sub in
  let rec go i = if i + m > n then None else if String.sub s i m = sub then Some i else go (i + 1) in
  go from

let close_quietly fd = try Unix.close fd with Unix.Unix_error _ -> ()

let config (req : Transport.request) =
  let cfg = Buffer.create 512 in
  let line k v = Buffer.add_string cfg (Printf.sprintf "%s = %s\n" k v) in
  line "url" (quote req.url);
  line "request" (quote req.meth);
  List.iter (fun (k, v) -> line "header" (quote (k ^ ": " ^ v))) req.headers;
  line "header" (quote "Expect:");
  (* a POST or DELETE without a body still says so *)
  if req.body = None && req.meth <> "GET" then line "header" (quote "Content-Length: 0");
  List.iter (fun flag -> Buffer.add_string cfg (flag ^ "\n")) [ "silent"; "include"; "globoff"; "no-buffer" ];
  Buffer.add_string cfg "suppress-connect-headers\n";
  line "proto" (quote "=http,https");
  line "connect-timeout" (Printf.sprintf "%.3f" req.timeout);
  (* a transfer is bounded by idleness only (curl counts whole seconds; the SDK's read bound keeps [timeout] exact
     after the head), a JSON call as a whole. One second more for curl: it measures the speed about once a
     second and judges by its last measurement. "Nothing yet" can so still count when bytes have begun to flow, and a
     transfer that moves was cut up to a second early *)
  if req.transfer then begin
    line "speed-limit" "1";
    line "speed-time" (string_of_int (int_of_float (Float.ceil (req.timeout +. req.allowance)) + 1))
  end
  else line "max-time" (Printf.sprintf "%.3f" (req.timeout +. req.allowance));
  Buffer.contents cfg

(* Starts curl; [None] when it cannot be started. Every descriptor of this side is handed back or closed. *)
let spawn program (req : Transport.request) =
  (* first: a header or URL it refuses must leave no process and no descriptor behind *)
  let cfg = config req in
  let opened = ref [] in
  let track (a, b) =
    opened := a :: b :: !opened;
    (a, b)
  in
  try
    let cfg_r, cfg_w = track (Unix.pipe ~cloexec:true ()) in
    let out_r, out_w = track (Unix.socketpair ~cloexec:true Unix.PF_UNIX Unix.SOCK_STREAM 0) in
    let body_pipe = Option.map (fun b -> (track (Unix.pipe ~cloexec:true ()), b)) req.body in
    let devnull = Unix.openfile "/dev/null" [ Unix.O_RDWR; Unix.O_CLOEXEC ] 0 in
    opened := devnull :: !opened;
    let argv =
      match body_pipe with
      | None -> [| program; "-q"; "-K"; "-" |]
      | Some ((body_r, _), _) ->
          (* a file descriptor is its number on every Unix *)
          let fd : int = Obj.magic body_r in
          (* the body first: curl reads it whole before it reads anything else, so it cannot stop half-way *)
          [| program; "-q"; "--data-binary"; Printf.sprintf "@/dev/fd/%d" fd; "-K"; "-" |]
    in
    let pid =
      Mutex.protect spawn_lock (fun () ->
          Option.iter (fun ((body_r, _), _) -> Unix.clear_close_on_exec body_r) body_pipe;
          Fun.protect
            ~finally:(fun () -> Option.iter (fun ((body_r, _), _) -> Unix.set_close_on_exec body_r) body_pipe)
            (fun () -> try Some (Unix.create_process program argv cfg_r out_w devnull) with Unix.Unix_error _ -> None))
    in
    List.iter close_quietly [ cfg_r; out_w; devnull ];
    Option.iter (fun ((body_r, _), _) -> close_quietly body_r) body_pipe;
    match pid with
    | None ->
        List.iter close_quietly [ cfg_w; out_r ];
        Option.iter (fun ((_, body_w), _) -> close_quietly body_w) body_pipe;
        None
    | Some pid ->
        (* in the order curl reads them *)
        let writes = Option.fold ~none:[] ~some:(fun ((_, w), b) -> [ (w, b) ]) body_pipe @ [ (cfg_w, cfg) ] in
        Some ({ pid; out = out_r; reaped = false; status = None }, writes)
  with Unix.Unix_error _ ->
    List.iter close_quietly !opened;
    None

(** The built-in transport. [program] is the curl to run (default ["curl"], found on [PATH]). *)
let create ?(program = "curl") () : Transport.t =
 fun (req : Transport.request) ->
  match spawn program req with
  | None -> raise (Transport.Transport_error Transport.Connection)
  | Some (p, writes) -> (
      try
        if not (feed writes) then
          (* curl stopped before reading its input: see how it ended *)
          raise (Transport.Transport_error (failure_of_status (reap p)));
        let started = Unix.gettimeofday () in
        (* the head: a transfer has no total bound (curl's idle check covers the upload, its drain and the wait for
           the answer); for a JSON call curl's own bound applies, and this one only stops a curl hanging past it *)
        let head_deadline = if req.transfer then None else Some (started +. req.timeout +. req.allowance +. 5.) in
        let buf = Bytes.create 65536 in
        let acc = Buffer.create 1024 in
        let rec read_head () =
          let text = Buffer.contents acc in
          match find_sub text "\r\n\r\n" 0 with
          | Some i -> (
              let head = String.sub text 0 i and rest = String.sub text (i + 4) (String.length text - i - 4) in
              match parse_head head with
              | Some (status, _) when status >= 100 && status < 200 ->
                  Buffer.clear acc;
                  Buffer.add_string acc rest;
                  read_head ()
              | Some (status, headers) -> (status, headers, rest)
              | None -> fail_with p Transport.Connection)
          | None -> (
              match read_some p (Option.map (fun d -> d -. Unix.gettimeofday ()) head_deadline) buf with
              | None -> fail_with p Transport.Timeout
              | Some 0 -> raise (Transport.Transport_error (failure_of_status (reap p)))
              | Some n ->
                  Buffer.add_subbytes acc buf 0 n;
                  read_head ())
        in
        let status, headers, rest = read_head () in
        let content_length =
          match Transport.header "transfer-encoding" headers with
          | Some _ -> None
          | None -> Option.bind (Transport.header "content-length" headers) int_of_string_opt
        in
        let received = ref (String.length rest) in
        let pending = ref rest in
        let finished = ref false in
        let deadline = started +. req.timeout +. req.allowance in
        (* the end of curl's output: a clean exit (or one whose status cannot be known) after the announced length
           is the end of the body; anything else a broken answer *)
        let at_eof () =
          let complete = match content_length with Some n -> n = !received | None -> true in
          match reap p with
          | (Some (Unix.WEXITED 0) | None) when complete -> ()
          | Some (Unix.WEXITED 0) | None -> raise (Transport.Transport_error Transport.Connection)
          | s -> raise (Transport.Transport_error (failure_of_status s))
        in
        let read n =
          if !pending <> "" then begin
            let len = min n (String.length !pending) in
            let chunk = String.sub !pending 0 len in
            pending := String.sub !pending len (String.length !pending - len);
            chunk
          end
          else if !finished then ""
          else
            let bound = if req.transfer then req.timeout else deadline -. Unix.gettimeofday () +. 1. in
            let buf = Bytes.create (max 1 (min n 65536)) in
            match read_some p (Some bound) buf with
            | None -> fail_with p Transport.Timeout
            | Some 0 ->
                finished := true;
                at_eof ();
                ""
            | Some k ->
                received := !received + k;
                Bytes.sub_string buf 0 k
            | exception Unix.Unix_error _ -> fail_with p Transport.Connection
        in
        let close () =
          finished := true;
          kill p
        in
        { Transport.status; headers; body = { read; close } }
      with Unix.Unix_error _ -> fail_with p Transport.Connection)
