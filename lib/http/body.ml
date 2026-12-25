(* A body while it is read. *)

type source = Eio.Flow.source_ty Eio.Resource.t

exception Refused of int * string

type policy = [ `Whole of int | `Stream of int ]

let () = Printexc.register_printer (function Refused (status, why) -> Some (Printf.sprintf "%d, %s" status why) | _ -> None)

module Read = struct
  type t = Cstruct.t -> int

  let read_methods = []
  let single_read read into = read into
end

let as_source = Eio.Flow.Pi.source (module Read)
let from read : source = Eio.Resource.T (read, as_source)
let of_string text : source = (Eio.Flow.string_source text :> source)

let to_string ?(at_most = max_int) source =
  let text = Buffer.create 4096 and piece = Cstruct.create 16384 in
  let rec go () =
    match Eio.Flow.single_read source piece with
    | n ->
      if n > at_most - Buffer.length text then raise (Refused (413, Printf.sprintf "it has more than %d bytes" at_most));
      Buffer.add_string text (Cstruct.to_string piece ~len:n);
      go ()
    | exception End_of_file -> Buffer.contents text
  in
  go ()
