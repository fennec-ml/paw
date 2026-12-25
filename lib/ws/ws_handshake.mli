(** How a request of HTTP/1.1 becomes a websocket (RFC 6455 §4.2).

    {[
      match Ws_handshake.answer ~host req with
      | Ok { headers; _ } -> print_endline (String.concat ", " (List.map fst headers))
      | Error resp -> Response_writer.whole wire resp ~keep_alive:false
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
    @param origins the hosts of those whose pages may come. Without it those of [host], which is that of the request.
    @param protocols those that the app speaks, the best first *)
val answer : ?origins:Origin.rule list -> ?protocols:string list -> host:string -> Http.request -> (agreed, Http.response) result
