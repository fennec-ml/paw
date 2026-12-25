(** How a request of HTTP/1.1 becomes a websocket (RFC 6455 §4.2).

    {[
      match Ws_handshake.answer req with
      | Ok (compressed, headers) -> switch_protocols headers; serve ~compressed
      | Error response -> send response
    ]} *)

(** What was agreed on: see {!Ws_connection.serve}. *)
type compressed = [ `No | `Each | `Together ]

(** The headers of the answer that the protocol changes with, or another answer for who has come here with something else: 426 says that
    this is for websockets, or which version of them. *)
val answer : Http.request -> (compressed * Headers.t, Http.response) result
