(** Allows cross-origin requests, with the headers of CORS: pages of other sites may read what is here. Without it a browser keeps the answers from them.

    {[ Paw.endpoint () |> Paw.use (Cors.make ~origins:[ "https://app.example.com" ] ~credentials:true ()) |> Paw.get "/" home ]}

    It says who may {e read}. Who may change something with the cookies of a visitor is for {!Same_origin}. *)

(** @param origins whose pages: ["https://app.example.com"], ["app.example.com"] with any scheme and port, ["*.example.com"], or all without it
    @param methods what they may do besides reading
    @param headers which headers they may send
    @param expose which headers of the answer they may read, besides the usual ones
    @param credentials with the cookies of the visitor. That is not for all sites: with ["*"] it raises [Invalid_argument].
    @param max_age so many seconds a browser remembers this *)
val make :
  ?origins:string list ->
  ?methods:string list ->
  ?headers:string list ->
  ?expose:string list ->
  ?credentials:bool ->
  ?max_age:int ->
  unit ->
  Pipeline.t
