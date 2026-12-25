(** How a request of HTTP/1.1 becomes a websocket (RFC 6455 §4.2).

    {[
      match Ws_handshake.answer ~host req with
      | Ok { compressed; headers; _ } -> switch_protocols headers; serve ~compressed
      | Error response -> send response
    ]} *)

(** What was agreed on: see {!Ws_connection.serve}. *)
type compressed = [ `No | `Each | `Together ]

type agreed = {
  compressed : compressed;
  protocol : string option;
  headers : Headers.t;  (** those of the answer that the protocol changes with *)
}

(** What was agreed on, or another answer for who has come here with something else: 426 says that this is for websockets, or which
    version of them, and 403 that it is not for that page.
    @param origins {!Host_pattern}s of those whose pages may come. Without it those of [host], which is that of the request.
    @param protocols those that the app speaks, the best first *)
val answer : ?origins:string list -> ?protocols:string list -> host:string -> Http.request -> (agreed, Http.response) result

(** Raises [Invalid_argument] for what is no {!Host_pattern}. *)
val check_origin : string -> unit
