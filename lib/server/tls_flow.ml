(* See the interface. *)

module Engine = Paw_tls.Engine

type t = {
  peer : Peer.t;
  mutable state : Engine.state;
  mutable text : string; (* what has come and is not read, from [at] on *)
  mutable at : int;
  mutable has_ended : bool; (* the client sends no more *)
  mutable is_sending : bool;
  waiting : string Queue.t; (* to be sent behind what is being sent *)
}

let is_empty t = t.at = String.length t.text

(* What records are written into before they are sent: four of the largest at a time. While one is being taken by the client it is lent. *)
let room = 4 * ((16 * 1024) + 29)
let at_most = 16
let free = Domain.DLS.new_key (fun () -> Stack.create ())

let lend f =
  let free = Domain.DLS.get free in
  let buffer = match Stack.pop_opt free with Some buffer -> buffer | None -> Bytes.create room in
  f buffer;
  if Stack.length free < at_most then Stack.push buffer free

(* the first [len] bytes of [buffer], and [record] *)
let rec send ?(buffer = Bytes.empty) ?(len = 0) t record =
  if t.is_sending then Queue.add (Bytes.sub_string buffer 0 len ^ record) t.waiting
  else begin
    t.is_sending <- true;
    (* when this fails nothing can follow: the client would have the beginning of a record *)
    Peer.write t.peer buffer ~len record;
    t.is_sending <- false;
    Option.iter (send t) (Queue.take_opt t.waiting)
  end

let fails = function `Alert alert -> Paw_tls.Tls_eio.Tls_alert alert | why -> Paw_tls.Tls_eio.Tls_failure why

(* only while [is_empty] *)
let read_more t =
  if t.has_ended then raise End_of_file;
  (* the state only then: somebody may write meanwhile *)
  let came = Peer.some t.peer in
  match Engine.handle_tls t.state came with
  | Ok (state, ended, `Response response, `Data data) ->
    t.state <- state;
    if ended <> None then t.has_ended <- true;
    t.text <- Option.value data ~default:"";
    t.at <- 0;
    Option.iter (send t) response
  | Error (why, `Response response) ->
    t.has_ended <- true;
    send t response;
    raise (fails why)

let serve config peer =
  let t = { peer; state = Engine.server (Tls_termination.config config); text = ""; at = 0; has_ended = false; is_sending = false; waiting = Queue.create () } in
  (* the first request may come together with the last of the agreement *)
  let early = Buffer.create 0 in
  while Engine.handshake_in_progress t.state do read_more t; Buffer.add_string early t.text done;
  t.text <- Buffer.contents early;
  t

let is_http2 t = match Engine.epoch t.state with Ok { alpn_protocol = Some "h2"; _ } -> true | _ -> false

let send_text t text =
  if text <> "" then
    match Engine.send_application_data t.state [ text ] with
    | Some (state, records) -> t.state <- state; send t records
    | None -> raise Peer.Gone

let write t buffer ~len text =
  let total = len + String.length text in
  let rec from sent out =
    if sent < total then
      match Engine.send_application_data_into t.state buffer ~len text ~from:sent out with
      | `Sealed (state, sent, len) -> t.state <- state; send ~buffer:out ~len t ""; from sent out
      | `Not_this_way when sent = 0 -> send_text t (Bytes.sub_string buffer 0 len ^ text)
      | `Not_this_way -> raise Peer.Gone
  in
  lend (from 0)

module Flow = struct
  type nonrec t = t

  let read_methods = []

  let single_read t into =
    while is_empty t do read_more t done;
    let n = min (String.length t.text - t.at) (Cstruct.length into) in
    Cstruct.blit_from_string t.text t.at into 0 n;
    t.at <- t.at + n;
    if is_empty t then begin t.text <- ""; t.at <- 0 end;
    n

  let single_write t pieces = write t Bytes.empty ~len:0 (Cstruct.copyv pieces); Cstruct.lenv pieces
  let copy t ~src = Eio.Flow.Pi.simple_copy ~single_write t ~src

  let shutdown t = function
    | `Receive -> ()
    | `Send | `All -> let state, farewell = Engine.send_close_notify t.state in t.state <- state; send t farewell
end

let as_flow : (t, [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ]) Eio.Resource.handler =
  Eio.Resource.handler (H (Eio.Resource.Close, fun t -> Eio.Resource.close (Peer.flow t.peer)) :: Eio.Resource.bindings (Eio.Flow.Pi.two_way (module Flow)))

let flow t = Eio.Resource.T (t, as_flow)
