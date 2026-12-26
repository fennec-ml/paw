(* A live websocket as an app sees it. Only functions, so that paws and what stands on them can speak of it without a server. *)

type t = {
  send : string -> unit;
  send_binary : string -> unit;
  flush : unit -> unit;
  close : ?code:int -> ?reason:string -> unit -> unit;
  protocol : string option;
  mutable on_text : string -> unit;
  mutable on_binary : string -> unit;
  mutable on_close : unit -> unit;
  mutable closed : (int * string) option;
  mutable may_stay : unit -> bool;
  look : unit -> unit;
}

let make ?protocol ?(send_binary = ignore) ?(flush = ignore) ?(look = ignore) ?(close = fun ?code:_ ?reason:_ () -> ()) send =
  { send; send_binary; flush; close; protocol; on_text = ignore; on_binary = (fun _ -> close ~code:1003 ~reason:"only texts are read here" ()); on_close = ignore;
    closed = None; may_stay = (fun () -> true); look }
