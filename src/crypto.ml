(* SHA-256 (FIPS 180-4), HMAC-SHA256 (RFC 2104), strict base64 (RFC 4648 section 4) and a constant-time compare: the
   standard library has none of them, and webhook signatures need all four. *)

let k =
  [|
    0x428a2f98; 0x71374491; 0xb5c0fbcf; 0xe9b5dba5; 0x3956c25b; 0x59f111f1; 0x923f82a4; 0xab1c5ed5; 0xd807aa98;
    0x12835b01; 0x243185be; 0x550c7dc3; 0x72be5d74; 0x80deb1fe; 0x9bdc06a7; 0xc19bf174; 0xe49b69c1; 0xefbe4786;
    0x0fc19dc6; 0x240ca1cc; 0x2de92c6f; 0x4a7484aa; 0x5cb0a9dc; 0x76f988da; 0x983e5152; 0xa831c66d; 0xb00327c8;
    0xbf597fc7; 0xc6e00bf3; 0xd5a79147; 0x06ca6351; 0x14292967; 0x27b70a85; 0x2e1b2138; 0x4d2c6dfc; 0x53380d13;
    0x650a7354; 0x766a0abb; 0x81c2c92e; 0x92722c85; 0xa2bfe8a1; 0xa81a664b; 0xc24b8b70; 0xc76c51a3; 0xd192e819;
    0xd6990624; 0xf40e3585; 0x106aa070; 0x19a4c116; 0x1e376c08; 0x2748774c; 0x34b0bcb5; 0x391c0cb3; 0x4ed8aa4a;
    0x5b9cca4f; 0x682e6ff3; 0x748f82ee; 0x78a5636f; 0x84c87814; 0x8cc70208; 0x90befffa; 0xa4506ceb; 0xbef9a3f7;
    0xc67178f2;
  |]

let mask = 0xFFFFFFFF
let rotr x n = ((x lsr n) lor (x lsl (32 - n))) land mask

let sha256 (msg : string) : string =
  let h = [| 0x6a09e667; 0xbb67ae85; 0x3c6ef372; 0xa54ff53a; 0x510e527f; 0x9b05688c; 0x1f83d9ab; 0x5be0cd19 |] in
  let len = String.length msg in
  let padded_len = ((len + 9 + 63) / 64) * 64 in
  let data = Bytes.make padded_len '\000' in
  Bytes.blit_string msg 0 data 0 len;
  Bytes.set data len '\x80';
  let bits = len * 8 in
  for i = 0 to 7 do
    Bytes.set data (padded_len - 1 - i) (Char.chr ((bits lsr (8 * i)) land 0xFF))
  done;
  let w = Array.make 64 0 in
  for block = 0 to (padded_len / 64) - 1 do
    let off = block * 64 in
    for t = 0 to 15 do
      let b i = Char.code (Bytes.get data (off + (4 * t) + i)) in
      w.(t) <- (b 0 lsl 24) lor (b 1 lsl 16) lor (b 2 lsl 8) lor b 3
    done;
    for t = 16 to 63 do
      let s0 = rotr w.(t - 15) 7 lxor rotr w.(t - 15) 18 lxor (w.(t - 15) lsr 3) in
      let s1 = rotr w.(t - 2) 17 lxor rotr w.(t - 2) 19 lxor (w.(t - 2) lsr 10) in
      w.(t) <- (w.(t - 16) + s0 + w.(t - 7) + s1) land mask
    done;
    let a = ref h.(0) and b = ref h.(1) and c = ref h.(2) and d = ref h.(3) in
    let e = ref h.(4) and f = ref h.(5) and g = ref h.(6) and hh = ref h.(7) in
    for t = 0 to 63 do
      let s1 = rotr !e 6 lxor rotr !e 11 lxor rotr !e 25 in
      let ch = !e land !f lxor (lnot !e land mask land !g) in
      let t1 = (!hh + s1 + ch + k.(t) + w.(t)) land mask in
      let s0 = rotr !a 2 lxor rotr !a 13 lxor rotr !a 22 in
      let maj = !a land !b lxor (!a land !c) lxor (!b land !c) in
      let t2 = (s0 + maj) land mask in
      hh := !g;
      g := !f;
      f := !e;
      e := (!d + t1) land mask;
      d := !c;
      c := !b;
      b := !a;
      a := (t1 + t2) land mask
    done;
    h.(0) <- (h.(0) + !a) land mask;
    h.(1) <- (h.(1) + !b) land mask;
    h.(2) <- (h.(2) + !c) land mask;
    h.(3) <- (h.(3) + !d) land mask;
    h.(4) <- (h.(4) + !e) land mask;
    h.(5) <- (h.(5) + !f) land mask;
    h.(6) <- (h.(6) + !g) land mask;
    h.(7) <- (h.(7) + !hh) land mask
  done;
  String.init 32 (fun i -> Char.chr ((h.(i / 4) lsr (24 - (8 * (i mod 4)))) land 0xFF))

let hmac_sha256 ~(key : string) (msg : string) : string =
  let key = if String.length key > 64 then sha256 key else key in
  let key = key ^ String.make (64 - String.length key) '\000' in
  let xor_with c = String.map (fun k -> Char.chr (Char.code k lxor c)) key in
  sha256 (xor_with 0x5c ^ sha256 (xor_with 0x36 ^ msg))

(* Equal lengths are compared without an early exit; the length itself is not secret here (always 32 bytes). *)
let constant_time_equal (a : string) (b : string) : bool =
  if String.length a <> String.length b then false
  else begin
    let acc = ref 0 in
    String.iteri (fun i c -> acc := !acc lor (Char.code c lxor Char.code b.[i])) a;
    !acc = 0
  end

let alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

let base64_encode (s : string) : string =
  let b = Buffer.create (((String.length s + 2) / 3) * 4) in
  let n = String.length s in
  let i = ref 0 in
  while !i < n do
    let byte j = if !i + j < n then Char.code s.[!i + j] else 0 in
    let v = (byte 0 lsl 16) lor (byte 1 lsl 8) lor byte 2 in
    Buffer.add_char b alphabet.[(v lsr 18) land 63];
    Buffer.add_char b alphabet.[(v lsr 12) land 63];
    Buffer.add_char b (if !i + 1 < n then alphabet.[(v lsr 6) land 63] else '=');
    Buffer.add_char b (if !i + 2 < n then alphabet.[v land 63] else '=');
    i := !i + 3
  done;
  Buffer.contents b

(* Strict: only the alphabet, '=' padding to a multiple of 4 (at most two), no whitespace. *)
let base64_decode (s : string) : string option =
  let n = String.length s in
  let value c =
    match c with
    | 'A' .. 'Z' -> Char.code c - 65
    | 'a' .. 'z' -> Char.code c - 71
    | '0' .. '9' -> Char.code c + 4
    | '+' -> 62
    | '/' -> 63
    | _ -> -1
  in
  if n mod 4 <> 0 then None
  else
    let pad = if n >= 1 && s.[n - 1] = '=' then if n >= 2 && s.[n - 2] = '=' then 2 else 1 else 0 in
    let ok = ref true in
    String.iteri (fun i c -> if i < n - pad && value c < 0 then ok := false) s;
    if not !ok then None
    else begin
      let b = Buffer.create (n / 4 * 3) in
      let i = ref 0 in
      while !ok && !i < n do
        let v j = if !i + j < n - pad then value s.[!i + j] else 0 in
        let x = (v 0 lsl 18) lor (v 1 lsl 12) lor (v 2 lsl 6) lor v 3 in
        let last = !i + 4 = n in
        let keep = if last then 3 - pad else 3 in
        if keep >= 1 then Buffer.add_char b (Char.chr ((x lsr 16) land 0xFF));
        if keep >= 2 then Buffer.add_char b (Char.chr ((x lsr 8) land 0xFF));
        if keep >= 3 then Buffer.add_char b (Char.chr (x land 0xFF));
        i := !i + 4
      done;
      if !ok then Some (Buffer.contents b) else None
    end
