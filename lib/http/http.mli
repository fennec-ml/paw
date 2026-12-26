(** What a client asks and what it gets, as plain data.

    {[
      let app = Paw.endpoint () |> Paw.get "/hello" (fun c -> Paw.text ("Hello, " ^ Option.value (Paw.query c "name") ~default:"you") c)
      let answer = Paw.run (Endpoint.handler app) (Http.make_request ~meth:GET ~path:"/hello" ~query_string:"name=Ada" ())
      let () = assert (answer.status = 200 && answer.body = "Hello, Ada")
    ]} *)

(** {1 A request} *)

type meth = GET | POST | PUT | DELETE | PATCH | HEAD | OPTIONS | Other of string

(** ["get"] is [Other "get"]: large and small letters are not the same here (RFC 9110). *)
val meth_of_string : string -> meth

(** As a request has it: ["GET"]. *)
val string_of_meth : meth -> string

type request = {
  meth : meth;
  path : string;
      (** the one form of its path, without the query: rules, routes, files and the log all go by this one. However a client writes it,
          [//admin/./users/%35/] is ["/admin/users/5"] here. See {!Path.plain}. *)
  raw_path : string;  (** as the client wrote it, for whoever has to check a signature over it *)
  query_string : string;  (** what follows the question mark, still encoded *)
  headers : (string * string) list;
  body : string;  (** of a request that was read as a whole; see {!Conn.body} *)
  host : string;  (** in small letters and without a port, or [""] *)
  scheme : string;  (** ["http"] or ["https"] *)
  remote_ip : string option;  (** the address it came from; see {!Conn.remote_ip} *)
  version : string;  (** ["HTTP/1.1"], ["HTTP/1.0"] or ["HTTP/2.0"] *)
}

(** One for a test, or for a server of another kind. [path] is as a client writes it. *)
val make_request :
  ?query_string:string ->
  ?headers:(string * string) list ->
  ?body:string ->
  ?host:string ->
  ?scheme:string ->
  ?remote_ip:string option ->
  ?version:string ->
  meth:meth ->
  path:string ->
  unit ->
  request

(** What the line of a request asks for: ["/path?a=1"] is [(None, "/path", "a=1")]. A proxy is asked with a whole address, and a server
    has to understand that, too: ["http://example.com/path"] is [(Some "example.com", "/path", "")]. *)
val split_target : string -> string option * string * string

(** {1 An answer} *)

type response = { status : int; headers : (string * string) list; body : string }

(** With this [content_type], unless one stands among the [headers], and with 200 unless there is another status. *)
val respond : ?status:int -> ?headers:(string * string) list -> ?content_type:string -> string -> response

(** Plain text. *)
val text : ?status:int -> ?headers:(string * string) list -> string -> response

(** HTML. *)
val html : ?status:int -> ?headers:(string * string) list -> string -> response

(** The text is JSON already. *)
val json : ?status:int -> ?headers:(string * string) list -> string -> response

(** ["Not Found"] for 404, and [""] for a status that nobody knows. *)
val reason_phrase : int -> string

(** Whether something follows the head of an answer with this status. Of a 204 and a 304 there is only the head, and a client takes
    whatever comes after it for the next answer. *)
val has_body : int -> bool

(** {1 Text in an address} *)

(** ["a%20b+c"] is ["a b c"]. What is no code stays as it is. *)
val percent_decode : string -> string

(** Everything but letters, digits and [-_.~] becomes a code. *)
val percent_encode : string -> string

(** ["a=1&b=two+words&c"] is [[ ("a", "1"); ("b", "two words"); ("c", "") ]]. *)
val parse_query : string -> (string * string) list

(** What {!parse_query} reads. *)
val encode_query : (string * string) list -> string

(** The text itself if it is one, and U+FFFD in place of bytes that are no letter: what a browser makes of them. *)
val utf_8 : string -> string

(** {1 Text in a page} *)

(** A text as it stands in HTML or XML, between tags or in the quotes of an attribute. Whatever somebody else has written goes through this,
    or they can put scripts into the page: ["<b>"] is ["&lt;b&gt;"]. *)
val escape_html : string -> string

(** A text as it stands between the quotes of JSON.

    {[ let greeting name = Printf.sprintf {|{"hello":"%s"}|} (Http.escape_json name) ]} *)
val escape_json : string -> string
