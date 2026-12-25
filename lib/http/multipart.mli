(** Uploads: forms with files in them, [multipart/form-data] (RFC 7578). In a handler there are {!Conn.file} and {!Conn.each_part}.

    {[
      let files content_type body =
        match Multipart.boundary_of_content_type content_type with
        | Some boundary -> List.filter (fun (p : Multipart.part) -> p.filename <> None) (Multipart.parse ~boundary body)
        | None -> []
    ]} *)

(** A {!part} whose bytes are still on their way. *)
type incoming = { name : string; filename : string option; content_type : string; body : Body.source }

type part = {
  name : string;  (** of the field *)
  filename : string option;
      (** Of a file: the last name of what the client has said, so that no folder is in it; [""] if none was chosen. It is a visitor's text all the
          same, and two files can have the same one. *)
  content_type : string;  (** as the client says, and else ["text/plain"] *)
  data : string;
}

(** Whether a body with this [Content-Type] is a form in parts. *)
val is_form : string -> bool

(** What stands between the parts, as a [Content-Type] says it. It has 1 to 70 characters: the server refuses a form that says none, or a
    longer one, with 400. *)
val boundary_of_content_type : string -> string option

(** The parts of a body. This takes time for the length of the body, whatever is in it. *)
val parse : boundary:string -> string -> part list

(** {1 While it comes in} *)

(** Calls the function with one part after the other, and holds no more than 64 KB. What the function does not read of a part is passed
    over, and a part is over when the function returns. {!Conn.each_part} does this for a request. Raises {!Body.Refused} with 400 for
    what is no such form, or breaks off. *)
val each : boundary:string -> Body.source -> (incoming -> unit) -> unit
