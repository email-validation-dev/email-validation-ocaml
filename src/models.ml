(* The API's models, in the API's field order. [to_json] gives back the API's names, with [null] fields kept.
   Vocabulary fields are strings: a value the SDK does not know yet is kept as the API sent it. *)

exception Shape of string

let shape what = raise (Shape what)
let field j k = match j with Json.Object m -> List.assoc_opt k m | _ -> shape "object"

let str j k =
  match field j k with Some (Json.String s) -> s | _ -> shape k

let str_opt j k =
  match field j k with Some (Json.String s) -> Some s | None | Some Json.Null -> None | _ -> shape k

let int_ j k =
  match field j k with Some (Json.Int i) -> i | _ -> shape k

let int_opt j k =
  match field j k with Some (Json.Int i) -> Some i | None | Some Json.Null -> None | _ -> shape k

let bool_opt j k =
  match field j k with Some (Json.Bool b) -> Some b | None | Some Json.Null -> None | _ -> shape k

let list_of f j k =
  match field j k with Some (Json.Array items) -> List.map f items | _ -> shape k

let of_str_opt = function Some s -> Json.String s | None -> Json.Null
let of_int_opt = function Some i -> Json.Int i | None -> Json.Null
let of_bool_opt = function Some b -> Json.Bool b | None -> Json.Null

type validation_result = {
  email : string;
  status : string;
  reason : string;
  action : string;
  account : string option;
  domain : string option;
  did_you_mean : string option;
  free_email : bool option;
  role_account : bool option;
  disposable : bool option;
  catch_all_domain : bool option;
  mx_found : bool option;
  mx_record : string option;
  smtp_provider : string option;
  domain_age_days : int option;
  processed_at : string;
  credits_used : int;
  request_id : string;
}

let validation_result_of_json j =
  {
    email = str j "email";
    status = str j "status";
    reason = str j "reason";
    action = str j "action";
    account = str_opt j "account";
    domain = str_opt j "domain";
    did_you_mean = str_opt j "did_you_mean";
    free_email = bool_opt j "free_email";
    role_account = bool_opt j "role_account";
    disposable = bool_opt j "disposable";
    catch_all_domain = bool_opt j "catch_all_domain";
    mx_found = bool_opt j "mx_found";
    mx_record = str_opt j "mx_record";
    smtp_provider = str_opt j "smtp_provider";
    domain_age_days = int_opt j "domain_age_days";
    processed_at = str j "processed_at";
    credits_used = int_ j "credits_used";
    request_id = str j "request_id";
  }

let validation_result_to_json r =
  Json.Object
    [
      ("email", Json.String r.email);
      ("status", Json.String r.status);
      ("reason", Json.String r.reason);
      ("action", Json.String r.action);
      ("account", of_str_opt r.account);
      ("domain", of_str_opt r.domain);
      ("did_you_mean", of_str_opt r.did_you_mean);
      ("free_email", of_bool_opt r.free_email);
      ("role_account", of_bool_opt r.role_account);
      ("disposable", of_bool_opt r.disposable);
      ("catch_all_domain", of_bool_opt r.catch_all_domain);
      ("mx_found", of_bool_opt r.mx_found);
      ("mx_record", of_str_opt r.mx_record);
      ("smtp_provider", of_str_opt r.smtp_provider);
      ("domain_age_days", of_int_opt r.domain_age_days);
      ("processed_at", Json.String r.processed_at);
      ("credits_used", Json.Int r.credits_used);
      ("request_id", Json.String r.request_id);
    ]

type credit_lot = { remaining : int; expires_at : string }
type credits = { balance : int; debt : int; pending : int; lots : credit_lot list }

let credits_of_json j =
  {
    balance = int_ j "balance";
    debt = int_ j "debt";
    pending = int_ j "pending";
    lots = list_of (fun l -> { remaining = int_ l "remaining"; expires_at = str l "expires_at" }) j "lots";
  }

let credits_to_json c =
  Json.Object
    [
      ("balance", Json.Int c.balance);
      ("debt", Json.Int c.debt);
      ("pending", Json.Int c.pending);
      ( "lots",
        Json.Array
          (List.map
             (fun l -> Json.Object [ ("remaining", Json.Int l.remaining); ("expires_at", Json.String l.expires_at) ])
             c.lots) );
    ]

(* Counts by status, keys in the order received (a status the SDK does not know yet is kept). *)
type status_counts = (string * int) list

let counts_of_json j k =
  match field j k with
  | Some (Json.Object m) -> List.map (fun (s, v) -> match v with Json.Int i -> (s, i) | _ -> shape k) m
  | _ -> shape k

let counts_to_json (c : status_counts) = Json.Object (List.map (fun (s, i) -> (s, Json.Int i)) c)

type usage_day = { date : string; day_credits_used : int; by_status : status_counts }
type usage_by_key = { key_id : string; name : string option; last4 : string option; key_credits_used : int }

type usage_items =
  | Days of usage_day list
  | Keys of usage_by_key list
  | Other_items of Json.t  (** a [group_by] the SDK does not know yet *)

type usage = {
  from : string;
  to_ : string;
  group_by : string;
  total_credits_used : int;
  total_by_status : status_counts;
  items : usage_items;
}

let usage_of_json j =
  let group_by = str j "group_by" in
  let totals = Option.value (field j "totals") ~default:Json.Null in
  let items =
    match group_by with
    | "day" ->
        Days
          (list_of
             (fun d ->
               {
                 date = str d "date";
                 day_credits_used = int_ d "credits_used";
                 by_status = counts_of_json d "by_status";
               })
             j "items")
    | "key" ->
        Keys
          (list_of
             (fun k ->
               {
                 key_id = str k "key_id";
                 name = str_opt k "name";
                 last4 = str_opt k "last4";
                 key_credits_used = int_ k "credits_used";
               })
             j "items")
    | _ -> Other_items (Option.value (field j "items") ~default:Json.Null)
  in
  {
    from = str j "from";
    to_ = str j "to";
    group_by;
    total_credits_used = int_ totals "credits_used";
    total_by_status = counts_of_json totals "by_status";
    items;
  }

let usage_to_json u =
  let items =
    match u.items with
    | Days ds ->
        Json.Array
          (List.map
             (fun d ->
               Json.Object
                 [
                   ("date", Json.String d.date);
                   ("credits_used", Json.Int d.day_credits_used);
                   ("by_status", counts_to_json d.by_status);
                 ])
             ds)
    | Keys ks ->
        Json.Array
          (List.map
             (fun k ->
               Json.Object
                 [
                   ("key_id", Json.String k.key_id);
                   ("name", of_str_opt k.name);
                   ("last4", of_str_opt k.last4);
                   ("credits_used", Json.Int k.key_credits_used);
                 ])
             ks)
    | Other_items j -> j
  in
  Json.Object
    [
      ("from", Json.String u.from);
      ("to", Json.String u.to_);
      ("group_by", Json.String u.group_by);
      ( "totals",
        Json.Object [ ("credits_used", Json.Int u.total_credits_used); ("by_status", counts_to_json u.total_by_status) ]
      );
      ("items", items);
    ]

type bulk_job = {
  id : string;
  job_status : string;
  filename : string option;
  total_rows : int option;
  unique_emails : int option;
  duplicates : int option;
  syntax_invalid : int option;
  local_answered : int option;
  processed : int;
  credits_reserved : int;
  credits_charged : int;
  counts : status_counts;
  error_code : string option;
  webhook_endpoint_id : string option;
  created_at : string;
  started_at : string option;
  finished_at : string option;
  job_expires_at : string;
}

let bulk_job_of_json j =
  {
    id = str j "id";
    job_status = str j "status";
    filename = str_opt j "filename";
    total_rows = int_opt j "total_rows";
    unique_emails = int_opt j "unique_emails";
    duplicates = int_opt j "duplicates";
    syntax_invalid = int_opt j "syntax_invalid";
    local_answered = int_opt j "local_answered";
    processed = int_ j "processed";
    credits_reserved = int_ j "credits_reserved";
    credits_charged = int_ j "credits_charged";
    counts = counts_of_json j "counts";
    error_code = str_opt j "error_code";
    webhook_endpoint_id = str_opt j "webhook_endpoint_id";
    created_at = str j "created_at";
    started_at = str_opt j "started_at";
    finished_at = str_opt j "finished_at";
    job_expires_at = str j "expires_at";
  }

let bulk_job_to_json b =
  Json.Object
    [
      ("id", Json.String b.id);
      ("status", Json.String b.job_status);
      ("filename", of_str_opt b.filename);
      ("total_rows", of_int_opt b.total_rows);
      ("unique_emails", of_int_opt b.unique_emails);
      ("duplicates", of_int_opt b.duplicates);
      ("syntax_invalid", of_int_opt b.syntax_invalid);
      ("local_answered", of_int_opt b.local_answered);
      ("processed", Json.Int b.processed);
      ("credits_reserved", Json.Int b.credits_reserved);
      ("credits_charged", Json.Int b.credits_charged);
      ("counts", counts_to_json b.counts);
      ("error_code", of_str_opt b.error_code);
      ("webhook_endpoint_id", of_str_opt b.webhook_endpoint_id);
      ("created_at", Json.String b.created_at);
      ("started_at", of_str_opt b.started_at);
      ("finished_at", of_str_opt b.finished_at);
      ("expires_at", Json.String b.job_expires_at);
    ]

type service_status = { overall : string; components : (string * string) list; updated_at : string }

let service_status_of_json j =
  {
    overall = str j "status";
    components =
      (match field j "components" with
      | Some (Json.Object m) -> List.map (fun (k, v) -> match v with Json.String s -> (k, s) | _ -> shape k) m
      | _ -> shape "components");
    updated_at = str j "updated_at";
  }

let service_status_to_json s =
  Json.Object
    [
      ("status", Json.String s.overall);
      ("components", Json.Object (List.map (fun (k, v) -> (k, Json.String v)) s.components));
      ("updated_at", Json.String s.updated_at);
    ]

(* A webhook delivery: any JSON object (a type the SDK does not know yet is still an event). *)
type webhook_event = { event_type : string option; timestamp : string option; data : Json.t; raw : Json.t }

let webhook_event_of_json j =
  let s k = match Json.member k j with Json.String v -> Some v | _ -> None in
  { event_type = s "type"; timestamp = s "timestamp"; data = Json.member "data" j; raw = j }

(* The data of a bulk.completed or bulk.failed event. *)
type bulk_event_data = {
  job_id : string;
  bulk_status : string;
  event_total_rows : int option;
  event_unique_emails : int option;
  event_processed : int;
  event_credits_charged : int;
  event_counts : status_counts;
  event_error_code : string option;
}

let bulk_event_data e =
  match e.event_type with
  | Some ("bulk.completed" | "bulk.failed") -> (
      let d = e.data in
      try
        Some
          {
            job_id = str d "job_id";
            bulk_status = str d "status";
            event_total_rows = int_opt d "total_rows";
            event_unique_emails = int_opt d "unique_emails";
            event_processed = int_ d "processed";
            event_credits_charged = int_ d "credits_charged";
            event_counts = counts_of_json d "counts";
            event_error_code = str_opt d "error_code";
          }
      with Shape _ -> None)
  | _ -> None
