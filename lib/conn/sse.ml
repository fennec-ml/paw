(* Events as text/event-stream has them. When nothing happens for a while, a comment goes out: only by sending something does the server
   learn that a browser has gone, and whoever stands in between closes a connection on which nothing is said, nginx after a minute. *)

type event = Data of { data : string; event : string option; id : string option; retry : int option } | Comment of string

let data ?event ?id ?retry data = Data { data; event; id; retry }
let comment text = Comment text

(* To a browser a line ends at \n, at \r\n and at \r alone: whatever a user has written stays in the field it was put into. *)
let is_break c = c = '\n' || c = '\r'

(* the text as lines of this field *)
let put_lines b field text =
  let n = String.length text in
  let rec line from i =
    if i < n && not (is_break text.[i]) then line from (i + 1)
    else begin
      Buffer.add_string b field;
      Buffer.add_substring b text from (i - from);
      Buffer.add_char b '\n';
      if i < n then let next = if text.[i] = '\r' && i + 1 < n && text.[i + 1] = '\n' then i + 2 else i + 1 in line next next
    end
  in
  line 0 0

(* a name or an id has one line; an id with a NUL is one that browsers pass over *)
let one_line text = String.map (fun c -> if is_break c || c = '\000' then ' ' else c) text

(* the empty line at the end is what sends an event off *)
let to_wire = function
  | Comment text ->
    let b = Buffer.create (String.length text + 8) in
    put_lines b ": " text;
    Buffer.add_char b '\n';
    Buffer.contents b
  | Data { data; event; id; retry } ->
    let b = Buffer.create (String.length data + 16) in
    Option.iter (fun e -> Buffer.add_string b "event: "; Buffer.add_string b (one_line e); Buffer.add_char b '\n') event;
    Option.iter (fun i -> Buffer.add_string b "id: "; Buffer.add_string b (one_line i); Buffer.add_char b '\n') id;
    Option.iter (fun r -> Buffer.add_string b "retry: "; Buffer.add_string b (string_of_int r); Buffer.add_char b '\n') retry;
    put_lines b "data: " data;
    Buffer.add_char b '\n';
    Buffer.contents b

let stream ?(quiet = 15.) (c : Conn.t) (f : push:(event -> unit) -> unit) : Conn.t =
  let c = Conn.set_header c "cache-control" "no-cache" in
  (* nginx collects what it passes on, unless it is told not to *)
  let c = Conn.set_header c "x-accel-buffering" "no" in
  Conn.send_chunked c ~content_type:"text/event-stream" (fun emit ->
      let said = ref false in
      let push ev = said := true; emit (to_wire ev) in
      let rec keep_up () =
        said := false;
        Eio_unix.sleep quiet;
        if not !said then emit (to_wire (Comment ""));
        keep_up ()
      in
      Eio.Fiber.first (fun () -> f ~push) keep_up)
