(** Cookies as they are written in headers. In a handler there are {!Conn.cookie} and {!Conn.set_cookie}.

    {[
      let id = List.assoc_opt "id" (Cookie.parse_header "id=abc; theme=dark")
      let line = Cookie.to_set_cookie ~name:"id" ~value:"abc" ~max_age:3600 ~secure:true ()
    ]} *)

(** From where the browser sends it along: only from pages of the same site, also when somebody follows a link to it, or from everywhere, which is for
    HTTPS alone. *)
type same_site = Strict | Lax | None_

(** As a header has it: ["Lax"]. *)
val same_site_to_string : same_site -> string

(** What a browser sends as [Cookie]. *)
val parse_header : string -> (string * string) list

(** The text of the header, for an answer that is put together by hand. In a handler use {!Conn.set_cookie} instead, which says what the
    parameters are. Raises [Invalid_argument] for a name or a value that would end before its end, which would let whoever has written
    it say more of the cookie. *)
val to_set_cookie :
  name:string ->
  value:string ->
  ?path:string ->
  ?domain:string ->
  ?max_age:int ->
  ?expires:float ->
  ?secure:bool ->
  ?http_only:bool ->
  ?same_site:same_site ->
  unit ->
  string
