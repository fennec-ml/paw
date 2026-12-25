(* A websocket at a path. The server does the handshake, once the paws have answered so. *)

let make ?origins ?protocols ?max_message path setup : Pipeline.t =
  Option.iter (List.iter (fun origin -> ignore (Origin.pattern origin))) origins;
  let path = Paw_path.plain path in
  let upgrade c = Conn.upgrade c ?origins ?protocols ?max_message setup in
  fun c -> if Conn.path c = path then Conn.enter c upgrade else c
