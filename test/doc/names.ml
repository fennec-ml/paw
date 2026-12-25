(* What the examples speak of without saying where it is from. *)

include Paw__

(* nothing of it is ever run *)
let none () = failwith "only for the compiler"

let env : Eio_unix.Stdenv.base = none ()
let net = env#net
let clock = env#clock
let fs = env#fs
let domain_mgr = env#domain_mgr
let sw : Eio.Switch.t = none ()
let stop : unit Eio.Promise.t = none ()
let folder : Eio.Fs.dir_ty Eio.Path.t = none ()
let r : Eio.Buf_read.t = none ()
let w : Eio.Buf_write.t = none ()
let wire : Out.t = none ()
let fd : Unix.file_descr = none ()
let buffer = Cstruct.empty
let patience : Patience.t = none ()
let timeout : Eio.Time.Timeout.t = none ()
let socket : Peer.socket = none ()
let flow : Peer.socket = none ()
let peer : Peer.t = none ()
let address : Eio.Net.Sockaddr.stream = none ()
let door : [ `Generic | `Unix ] Eio.Net.listening_socket_ty Eio.Resource.t = none ()
let server : Dial.t = none ()
let https : Https.t = none ()
let dispatch : Dispatch.t = none ()
let on_error : exn -> unit = none ()
let on_trouble : exn -> unit = none ()

(* a request and its answer *)
let users : (string, string) Hashtbl.t = Hashtbl.create 1
let fields : (string, string) Hashtbl.t = Hashtbl.create 1
let render ~dark = string_of_bool dark
let c : Conn.t = none ()
let conn = c
let req : Http.request = none ()
let resp : Http.response = none ()
let body = ""
let page = ""
let app = Paw.endpoint ()
let show : Conn.t -> Conn.t = none ()
let host = ""
let secret = ""
let keep_alive = true
let out : Answer_stream.out = none ()

(* handlers and such of an app *)
let home : Pipeline.t = none ()
let create : Pipeline.t = none ()
let transfer : Pipeline.t = none ()
let web = Paw.endpoint ()
let admin = Paw.endpoint ()
let endpoints = [ web; admin ]
let router : Endpoint.t Host_router.t = none ()
let auth : Pipeline.t = none ()
let is_ours : string -> bool = none ()
let urls : string list = []
let ids : int list = []
let url_of : int -> string = none ()
let rows_of : string -> string Seq.t = none ()
let refuse : int -> string -> unit = none ()
let next : unit -> unit = none ()
let close : unit -> unit = none ()
let not_found : unit -> unit = none ()

(* of TLS *)
let cert = ""
let key = ""
