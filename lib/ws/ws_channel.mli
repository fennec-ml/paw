(** A live websocket as an app sees it: a {!Websocket} paw hands one to its callback for each client.

    [send] a message from any fiber and any domain. It never waits, so one client that reads slowly or not at all holds up nobody
    who tells many of something. Such a client is cut off once 16 MB wait for it beyond the answers to its own messages, and a
    browser connects again.

    Whoever streams more than that to one client waits for it with [flush]:
    {[
      Websocket.make "/export" (fun ch ->
          ch.on_text <- (fun name -> Seq.iter (fun row -> ch.send row; ch.flush ()) (rows_of name); ch.close ()))
    ]} *)

(** One websocket. *)
type t = {
  send : string -> unit;  (** sends a text, or nothing if the websocket is closed *)
  send_binary : string -> unit;  (** the same for bytes that are no text *)
  flush : unit -> unit;  (** waits until the client has taken all that was sent, or the websocket is closed *)
  close : ?code:int -> ?reason:string -> unit -> unit;
      (** closes it, once the client has what was sent before. The code is 1000 without one, and 4000 to 4999 are free for the app. *)
  protocol : string option;  (** what was agreed on, of those that {!Websocket.make} was given *)
  mutable on_text : string -> unit;
      (** set it to hear of each text, one after the other. If it raises, the log has the failure and the websocket is closed. *)
  mutable on_binary : string -> unit;  (** the same for bytes. Without it a client that sends some is closed (1003). *)
  mutable on_close : unit -> unit;  (** set it to hear, once, that the websocket is closed, however that came *)
  mutable closed : (int * string) option;
      (** code and reason, from when [on_close] runs: those of the client or of [close], 1005 for a client that said none, and 1006 for
          one that is gone without a word *)
  mutable may_stay : unit -> bool;
      (** set it to be asked every thirty seconds, for as long as somebody is signed in, for example. Once it says no, the websocket is
          closed. A browser connects again, as whoever it is by then. *)
  look : unit -> unit;
      (** has [may_stay] asked at once, for whoever knows that something has changed. It waits for nothing and may be called from any fiber and any domain; the
          question is asked in a fiber of the websocket. Of many calls before that, one question comes. *)
}

(** One that is connected to nothing: what is sent goes to this function. For tests of what an app does with it.

    {[
      let told = ref [] in
      let ch = Ws_channel.make (fun text -> told := text :: !told) in
      ch.on_text <- (fun text -> ch.send ("echo: " ^ text));
      ch.on_text "hare";
      assert (!told = [ "echo: hare" ])
    ]} *)
val make : ?protocol:string -> ?send_binary:(string -> unit) -> ?flush:(unit -> unit) -> ?look:(unit -> unit) -> ?close:(?code:int -> ?reason:string -> unit -> unit) -> (string -> unit) -> t
