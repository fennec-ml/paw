(** The frames of a websocket (RFC 6455 §5), for either side. What goes from the client to the server is masked, and nothing else is.

    {[
      let rec go r w =
        match Ws.read_frame r with
        | Frame { opcode = Ping; payload; _ } -> Ws.write_frame w { fin = true; rsv1 = false; opcode = Pong; payload }; go r w
        | Frame _ -> go r w
        | Wrong code -> Ws.write_frame w (Ws.close_frame code)
        | Eof -> ()
    ]} *)

type opcode = Continuation | Text | Binary | Close | Ping | Pong | Other of int

(** [rsv1] says of a message that it is compressed (RFC 7692). *)
type frame = { fin : bool; rsv1 : bool; opcode : opcode; payload : string }

type read_result =
  | Frame of frame
  | Eof
  | Wrong of int  (** what the other side is to be closed with: 1002 for what is no frame, or 1009 for one that is too large *)

(** 16 MB. *)
val max_message_size : int

(** The next frame. Nothing is waited for, or kept, of one that is too large.
    @param is_masked whether it comes from a client (default: yes)
    @param at_most {!max_message_size} without it *)
val read_frame : ?is_masked:bool -> ?at_most:int -> Eio.Buf_read.t -> read_result

(** @param mask four bytes that nobody can guess, for a client *)
val write_frame : ?mask:string -> Eio.Buf_write.t -> frame -> unit

(** What the server answers to this key of a client. *)
val accept_key : string -> string

(** {1 How it is closed} *)

(** The last frame. Of the reason goes as much as has room, which is 123 bytes. *)
val close_frame : ?reason:string -> int -> frame

(** Whether a side may close with this code. Others, such as 1006, are never said. *)
val may_be_said : int -> bool

(** Code and reason in the last frame of the other side, 1005 if it says none, or the code to close it with when that is no such frame. *)
val why_closed : string -> (int * string, int) result
