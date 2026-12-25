(** Call another server over HTTP: an external API, a webhook, another service, the provider of a sign-in.

    {[
      let rate ~net =
        let answer = Client.request ~net "https://rates.example.com/v1/eur" in
        if answer.status <> 200 then failwith (Printf.sprintf "no rate today: %d" answer.status);
        float_of_string answer.body
    ]}

    With [https://] the certificate has to be one for the host, by an authority that this machine trusts; [http://] is plain, for a
    server on this machine or beside it. In a handler of {!Server} the connections stay open for the next call to the same server,
    which then takes no handshake; elsewhere {!keeping} does that.

    An answer is one with whatever status: also a 404 or a 500. What is none is a [Failure] with a sentence that names the server, and
    never what stands in the URL behind it, for that may be a secret:
    - a URL that leads nowhere, a server that cannot be reached, a certificate that is not accepted;
    - a timeout: a server that does not answer the call within [patience] (30 seconds), or stands still for so long. As long as it
      goes on there is no limit; [Eio.Time.with_timeout] around the call is one;
    - an answer that is cut off, that is longer than [at_most], or that is no HTTP. *)

(** Status, headers as they came, and the body: a text, or what is still to come. *)
type 'body answer = { status : int; headers : (string * string) list; body : 'body }

type response = string answer

(** [header_get headers name] is the first header of this name, however it is written. *)
val header_get : (string * string) list -> string -> string option

(** [request ~net url] waits for the whole answer. [net] is [Eio.Stdenv.net env].

    {[
      let answer =
        Client.request ~net ~meth:"POST" "https://hooks.example.com/new" ~headers:[ ("Content-Type", "application/json") ] ~body:{|{"id":7}|}
      in
      assert (answer.status = 204)
    ]}

    [Host], [User-Agent] and [Accept-Encoding: gzip] are sent unless [headers] has them, and what comes as gzip is unpacked, unless you
    have asked for it yourself. [Connection], [Content-Length] and [Transfer-Encoding] are always the client's own. A header with a
    line break in it is refused.

    A server may close a connection that was kept at the moment when it is used again. What does no harm twice is then asked once more:
    all but POST and PATCH, and those as well with a header [Idempotency-Key].

    @param public say [true] for a URL that a user has written, as that of a webhook: then only the internet is called, whatever name
    it has, and nothing in the network of the server or on its machine
    @param at_most so many bytes of an answer, unpacked: 8 MB
    @param redirects so many are followed, none without it: the redirect is the answer then. To another server go neither
    [Authorization] nor [Cookie], and from [https://] none leads to [http://].
    @param authenticator for the server of a test, or for one with an authority of its own *)
val request :
  net:_ Eio.Net.t ->
  ?authenticator:X509.Authenticator.t ->
  ?patience:float ->
  ?public:bool ->
  ?at_most:int ->
  ?redirects:int ->
  ?meth:string ->
  ?headers:(string * string) list ->
  ?body:string ->
  string ->
  response

(** A body that is there, or one that is sent as it is read: [length] says how long it is, if that is known. *)
type body = Text of string | Source of { length : int option; source : Body.source }

(** The same for what is too large to be held, either way: the answer is read while [use] runs, and over when it is through.

    {[
      let save ~net url path =
        Client.stream ~net ~redirects:5 url (fun answer ->
            if answer.status <> 200 then failwith "it is not there";
            Eio.Path.with_open_out ~create:(`Exclusive 0o644) path (Eio.Flow.copy answer.body))
    ]}

    @param at_most there is no limit without it *)
val stream :
  net:_ Eio.Net.t ->
  ?authenticator:X509.Authenticator.t ->
  ?patience:float ->
  ?public:bool ->
  ?at_most:int ->
  ?redirects:int ->
  ?meth:string ->
  ?headers:(string * string) list ->
  ?body:body ->
  string ->
  (Body.source answer -> 'a) ->
  'a

(** All calls in there share their connections, also those of fibers that it starts on this domain.

    {[ Client.keeping (fun () -> List.map (fun url -> (Client.request ~net url).status) urls) ]} *)
val keeping : (unit -> 'a) -> 'a

(** A websocket to another server, [wss://…] or [ws://…]. [setup] says what is done with its messages, as in {!Websocket.make}. It comes
    back when the websocket is closed, with code and reason ({!Ws_channel.t}). What a callback raises closes it, and comes out here.

    {[
      let watch ~net ~clock =
        Client.websocket ~net ~clock "wss://rates.example.com/live" (fun ws ->
            ws.on_text <- print_endline;
            ws.send {|{"watch":"EUR"}|})
    ]}

    @param protocols those that are spoken here, the best first. [ws.protocol] is the one that the server has taken.
    @param max_message the largest that is taken (16 MB)
    @param ping_every how often the server is asked whether it is there, in seconds (30) *)
val websocket :
  net:_ Eio.Net.t ->
  clock:_ Eio.Time.clock ->
  ?authenticator:X509.Authenticator.t ->
  ?patience:float ->
  ?public:bool ->
  ?headers:(string * string) list ->
  ?protocols:string list ->
  ?max_message:int ->
  ?ping_every:float ->
  string ->
  (Ws_channel.t -> unit) ->
  int * string
