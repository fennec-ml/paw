(* The body of a request of HTTP/1, as it stands behind its head. *)

type framing = Nothing | Length of int | Chunks

let bad why = raise (Body.Refused (400, why))

(* A proxy before this server that sees the end of a body at another place takes the rest of it for the next request, or the other way
   round (request smuggling). So what could be read in two ways is refused. *)
let framing ~version headers =
  match (Headers.get_all headers "transfer-encoding", Headers.get_all headers "content-length") with
  | [], [] -> Nothing
  | [], [ v ] when v <> "" && String.for_all (function '0' .. '9' -> true | _ -> false) v -> (
    match int_of_string_opt v with
    | Some 0 -> Nothing
    | Some n -> Length n
    | None -> raise (Body.Refused (413, "a body with more bytes than there are numbers")))
  | [], [ _ ] -> bad "invalid content-length"
  | [], _ -> bad "more than one content-length"
  | [ v ], [] when Headers.ci_equal v "chunked" && version <> "HTTP/1.0" -> Chunks
  | [ _ ], [] when version <> "HTTP/1.0" -> raise (Body.Refused (501, "unknown transfer-encoding"))
  | _, [] -> bad "unknown transfer-encoding"
  | _, _ -> bad "content-length with transfer-encoding"

(* So much of a body has to come within the timeout, whatever its size: half a kilobyte in a second, which the worst of connections
   does. Who sends a byte now and then holds nobody's place for long. *)
let pace = 16 * 1024

type t = {
  buffer : Eio.Buf_read.t;
  flow : Body.source option; (* what the buffer is filled from *)
  patience : Patience.t;
  at_most : int;
  in_chunks : bool;
  mutable left : int; (* of all, or of this chunk *)
  mutable read : int;
  mutable ended : bool;
  mutable waited : float; (* since the last [pace] of it *)
  mutable came : int; (* and so much came meanwhile *)
  mutable go_ahead : (unit -> unit) option; (* the client wants to be told that it may send *)
}

let make ?flow ~patience ~at_most ~go_ahead buffer framing =
  let left, in_chunks = match framing with Nothing -> (0, false) | Length n -> (n, false) | Chunks -> (0, true) in
  { buffer; flow; patience; at_most; in_chunks; left; read = 0; ended = framing = Nothing; waited = 0.; came = 0; go_ahead }

(* [read] says how many bytes came. What is there already never gets here, so it arms no timer. *)
let wait_for t read =
  Option.iter (fun tell -> t.go_ahead <- None; tell ()) t.go_ahead;
  let before = t.patience.now () in
  let n =
    match Patience.wait t.patience read with
    | n -> n
    | exception End_of_file -> bad "it ended in the middle of the body"
    | exception Eio.Time.Timeout -> raise (Body.Refused (408, "the body does not go on"))
  in
  t.waited <- t.waited +. t.patience.now () -. before;
  t.came <- t.came + n;
  if t.came >= pace then begin t.came <- 0; t.waited <- 0. end
  else if t.waited >= t.patience.seconds then raise (Body.Refused (408, "the body comes too slowly"));
  n

let rec need t n =
  let there = Eio.Buf_read.buffered_bytes t.buffer in
  if there < n then begin
    ignore (wait_for t (fun () -> Eio.Buf_read.ensure t.buffer (there + 1); Eio.Buf_read.buffered_bytes t.buffer - there));
    need t n
  end

(* Each chunk is "<hex-size>[;ext]\r\n<bytes>\r\n", and one of size 0 ends it, then optional trailers up to an empty line. What stands
   behind a size is passed over, but a line ends with CR LF and has no control characters: whoever sees its end elsewhere takes other
   bytes for the next request. *)
let longest_line = 8 * 1024

let line t =
  let rec ends i =
    need t (i + 1);
    match Cstruct.get_char (Eio.Buf_read.peek t.buffer) i with
    | '\r' ->
      need t (i + 2);
      if Cstruct.get_char (Eio.Buf_read.peek t.buffer) (i + 1) <> '\n' then bad "a line of a chunk that does not end where it should";
      i
    | c when (c >= ' ' || c = '\t') && c <> '\127' && i < longest_line -> ends (i + 1)
    | _ -> bad "a line of a chunk that does not end where it should"
  in
  let n = ends 0 in
  let text = Eio.Buf_read.take n t.buffer in
  Eio.Buf_read.consume t.buffer 2;
  text

let size text =
  let is_hex = function '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true | _ -> false in
  let n = String.length text in
  let rec digits i = if i < n && is_hex text.[i] then digits (i + 1) else i in
  let digits = digits 0 in
  let more = String.sub text digits (n - digits) in
  if digits = 0 || not (more = "" || String.starts_with ~prefix:";" (String.trim more)) then bad "bad chunk size";
  if digits > 15 then raise (Body.Refused (413, "a chunk with more bytes than there are numbers"));
  int_of_string ("0x" ^ String.sub text 0 digits)

let rec trailers t ~at_most =
  match line t with
  | "" -> ()
  | text -> if String.length text > at_most then bad "too much behind the last chunk" else trailers t ~at_most:(at_most - String.length text)

let too_much t = raise (Body.Refused (413, Printf.sprintf "a body has at most %d bytes here" t.at_most))

(* One that says how long it is, is refused before anything of it is read. *)
let check t = if t.left > t.at_most then too_much t

(* So many bytes of it as there are, one at least. What is not in the buffer goes to its place at once. *)
let rec read t into =
  if t.ended then raise End_of_file
  else if t.left = 0 then begin
    (match size (line t) with
     | 0 -> trailers t ~at_most:longest_line; t.ended <- true
     | n -> if n > t.at_most - t.read then too_much t; t.left <- n);
    read t into
  end
  else begin
    let room = Cstruct.sub into 0 (min t.left (Cstruct.length into)) in
    let from_buffer () =
      let n = min (Eio.Buf_read.buffered_bytes t.buffer) (Cstruct.length room) in
      Cstruct.blit (Eio.Buf_read.peek t.buffer) 0 room 0 n;
      Eio.Buf_read.consume t.buffer n;
      n
    in
    let n =
      match t.flow with
      | Some flow when Eio.Buf_read.buffered_bytes t.buffer = 0 && Cstruct.length room >= 4096 -> wait_for t (fun () -> Eio.Flow.single_read flow room)
      | _ -> need t 1; from_buffer ()
    in
    t.left <- t.left - n;
    t.read <- t.read + n;
    if t.left = 0 then if not t.in_chunks then t.ended <- true else if line t <> "" then bad "a chunk that is longer than its size";
    n
  end

let source t = check t; Body.from (read t)

let whole t =
  check t;
  if t.ended then ""
  else if (not t.in_chunks) && t.left <= Eio.Buf_read.buffered_bytes t.buffer then begin
    t.ended <- true;
    Eio.Buf_read.take t.left t.buffer
  end
  else begin
    let text = Buffer.create (min 65536 (max 1024 t.left)) and piece = Cstruct.create (if t.in_chunks then 16384 else min t.left 65536) in
    let rec go () =
      match read t piece with
      | n -> Buffer.add_string text (Cstruct.to_string piece ~len:n); go ()
      | exception End_of_file -> Buffer.contents text
    in
    go ()
  end

let ended t = t.ended

(* a client that still waits for a word whether it may send has sent nothing *)
let is_nearly_over t = t.ended || ((not t.in_chunks) && t.left <= 4 * pace && t.go_ahead = None)

let pass_over t =
  if not t.ended then
    let nowhere = Cstruct.create 4096 in
    try while true do ignore (read t nowhere) done with End_of_file -> ()
