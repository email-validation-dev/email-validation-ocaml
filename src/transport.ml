(* The transport seam: one attempt in, the answer's head and a pull-based body out. Replace the built-in transport
   (Curl_transport) with your own for a proxy, another HTTP stack or tests. *)

type failure =
  | Timeout  (** no byte for the attempt's bound *)
  | Connection  (** the connection failed, or the answer broke off *)

exception Transport_error of failure

type body = {
  read : int -> string;  (** up to n bytes; "" at the end; raises [Transport_error] *)
  close : unit -> unit;  (** releases the connection; safe to call twice, also before the end *)
}

type request = {
  meth : string;
  url : string;
  headers : (string * string) list;  (** carry the key: never print them *)
  body : string option;  (** sent with a Content-Length, never chunked *)
  timeout : float;  (** seconds: the whole attempt for a JSON call, the idle bound for a transfer *)
  allowance : float;  (** extra seconds for an upload's drain: on blocked writes and on the wait for the head *)
  transfer : bool;  (** [timeout] is an idle timeout (file uploads, results) *)
}

type response = { status : int; headers : (string * string) list; body : body }
type t = request -> response

(* Method and URL only: the headers carry the key and the body the checked addresses. *)
let request_to_string r =
  Printf.sprintf "%s %s (%d headers and %s hidden)" r.meth r.url (List.length r.headers)
    (match r.body with Some b -> Printf.sprintf "a %d-byte body" (String.length b) | None -> "no body")

let header name headers =
  let name = String.lowercase_ascii name in
  match List.filter (fun (k, _) -> String.lowercase_ascii k = name) headers with
  | [] -> None
  | vs -> Some (String.concat ", " (List.map snd vs))

(* A body over a string (tests and caller transports). *)
let string_body s =
  let pos = ref 0 in
  let read n =
    let len = min n (String.length s - !pos) in
    let chunk = String.sub s !pos len in
    pos := !pos + len;
    chunk
  in
  { read; close = (fun () -> pos := String.length s) }
