(* What one side of a connection knows of the other, of all streams together and of each, and how answers are sent within that.

   {!Http2_incoming} takes the frames that come, and {!Http2} sees to the course of it all. The three share this state, so this file has no
   interface that would hide it. *)

(* So many requests at a time. Those that the client has given up count until their handlers have ended, or it could ask and give up
   without end (CVE-2023-44487). *)
let most_streams = 128

(* What a stream may send before somebody has read it, and all of them together. *)
let stream_window = 1024 * 1024
let window = 4 * 1024 * 1024
let usual_window = 65535
let largest_window = 0x7fffffff

(* of bodies that are read as a whole *)
let most_held = 32 * 1024 * 1024
let most_headers = 64 * 1024

(* so many bytes may wait for the socket until those who write wait, too *)
let burst = 256 * 1024

(* of a body so much has to come in each timeout, as with HTTP/1 *)
let pace = 16 * 1024

exception Ends of int * string (* the connection *)
exception Given_up (* a stream, by the client *)

let wrong why = raise (Ends (Frame.protocol_error, why))

type body = {
  at_most : int;
  is_streamed : bool;
  length : int option;
  text : Buffer.t; (* of one that is read as a whole *)
  pieces : string Queue.t; (* of one that is read as it comes *)
  mutable next : Cstruct.t; (* what is left of the one that is being read *)
  came : Bell.t;
  mutable go_ahead : bool; (* the client waits to be told so *)
  mutable got : int;
  mutable ended : bool;
  mutable failed : exn option;
  mutable since : float; (* when the last [pace] of it was complete *)
  mutable then_ : int;
}

type stream = {
  id : int;
  req : Http.request;
  mutable can_send : int;
  mutable may_come : int;
  mutable owed : int; (* of [may_come], what was read and the client was not told yet *)
  room : Bell.t; (* it can send more *)
  body : body option;
  mutable has_ended : bool; (* all was sent *)
  mutable is_over : bool; (* the client was told that it is reset, or has said so *)
  mutable is_answered : bool; (* it has a fiber *)
  mutable stop : unit -> unit;
}

type t = {
  dispatch : Dispatch.t;
  sw : Eio.Switch.t;
  scheme : string;
  remote_ip : string option;
  r : Eio.Buf_read.t;
  w : Eio.Buf_write.t;
  streams : (int, stream) Hashtbl.t;
  theirs : Hpack.table;
  ours : Hpack.table;
  block : Buffer.t;
  written : Bell.t;
  mutable is_written : bool; (* something, and it was not sent *)
  mutable can_send : int;
  mutable may_come : int;
  mutable owed : int;
  mutable their_window : int; (* that a new stream has *)
  mutable room : int; (* that the client says its table has, and the least it has said since the last block *)
  mutable least_room : int;
  mutable last : int;
  mutable open_ : int;
  mutable held : int;
  mutable quiet_since : float; (* no stream is open *)
  mutable nonsense : int;
  mutable nonsense_since : float;
  mutable is_leaving : bool;
  mutable is_fresh : bool;
  mutable is_closed : bool;
  finished : Bell.t;
}

let now t = t.dispatch.patience.now ()
let sent t = if not t.is_written then begin t.is_written <- true; Bell.ring t.written end

let settle t = if t.is_fresh then begin t.is_fresh <- false; Drain.depart t.dispatch.drain end

(* Some frames cost us more than who sends them, and nobody needs many: a thousand of them in ten seconds end the connection. *)
let nonsense t =
  t.nonsense <- t.nonsense + 1;
  if t.nonsense > 1000 then begin
    let now = now t in
    if now -. t.nonsense_since < 10. then raise (Ends (Frame.enhance_your_calm, "too much that is no request"));
    t.nonsense <- 0;
    t.nonsense_since <- now
  end

(* the end of a stream *)

(* What was read may be sent again. The client hears of it now and then. *)
let give_back t n =
  t.owed <- t.owed + n;
  if t.owed >= window / 4 && not t.is_closed then begin
    Frame.put_number t.w ~kind:Frame.window_update ~stream:0 t.owed;
    t.may_come <- t.may_come + t.owed;
    t.owed <- 0;
    sent t
  end

let release t s =
  t.open_ <- t.open_ - 1;
  let let_go body =
    t.held <- t.held - Buffer.length body.text;
    (* what nobody has read *)
    give_back t (Queue.fold (fun sum piece -> sum + String.length piece) (Cstruct.length body.next) body.pieces);
    Queue.clear body.pieces
  in
  Option.iter let_go s.body;
  if t.open_ = 0 then begin t.quiet_since <- now t; Bell.ring t.finished end

let forget t s = s.is_over <- true; Hashtbl.remove t.streams s.id; if not s.is_answered then release t s
let is_whole s = match s.body with Some body -> body.ended | None -> true

let reset t s code =
  if not s.is_over then begin
    Frame.put_number t.w ~kind:Frame.rst_stream ~stream:s.id code;
    sent t;
    forget t s;
    s.stop ()
  end

(* to send *)

let head t s ~status ~headers ~ends =
  Buffer.clear t.block;
  Hpack.put_room t.ours t.block t.least_room;
  Hpack.put_room t.ours t.block t.room;
  t.least_room <- t.room;
  Hpack.put t.ours t.block ":status" (string_of_int status);
  let put (name, value) =
    let name = String.lowercase_ascii (Response_writer.harmless_name name) in
    if not (Http2_request.is_of_the_connection name || name = "") then Hpack.put t.ours t.block name (Response_writer.harmless value)
  in
  List.iter put headers;
  Frame.put_block t.w ~stream:s.id ~ends t.block;
  if ends then s.has_ended <- true;
  sent t

(* The client says how much it takes, of each stream and of all. One that takes nothing at all for as long as two timeouts is gone. *)
let await_room t (s : stream) =
  let wait () = Bell.await s.room in
  try Patience.wait t.dispatch.patience wait with Eio.Time.Timeout -> ( try Patience.wait t.dispatch.patience wait with Eio.Time.Timeout -> reset t s Frame.cancel; raise Given_up)

let send t (s : stream) length ~ends put =
  let rec go from =
    let left = length - from in
    let n = min (min left Frame.longest) (min t.can_send s.can_send) in
    if left > 0 && n <= 0 then begin await_room t s; go from end
    else begin
      t.can_send <- t.can_send - n;
      s.can_send <- s.can_send - n;
      let is_last = ends && n = left in
      Frame.put_head t.w ~kind:Frame.data ~flags:(if is_last then Frame.end_stream else 0) ~stream:s.id n;
      put from n;
      if is_last then s.has_ended <- true;
      sent t;
      if Eio.Buf_write.pending_bytes t.w > burst then Eio.Buf_write.flush t.w;
      if n < left then go (from + n)
    end
  in
  go 0

let send_text t s text ~ends = send t s (String.length text) ~ends (fun from n -> Eio.Buf_write.string t.w text ~off:from ~len:n)

let whole t s (resp : Http.response) =
  let ends = resp.body = "" in
  head t s ~status:resp.status ~headers:resp.headers ~ends;
  if not ends then send_text t s resp.body ~ends:true

let stream t s =
  let bytes piece = send t s (Cstruct.length piece) ~ends:false (fun from n -> Eio.Buf_write.cstruct t.w (Cstruct.sub piece from n)) in
  let head ~status ~headers ~in_pieces:_ = head t s ~status ~headers ~ends:false in
  Answer_stream.send { head; bytes; piece = send_text t s ~ends:false; last = ignore } ~fs:t.dispatch.fs
