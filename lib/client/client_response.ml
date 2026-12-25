(* What another server answers. *)

let most_head = 64 * 1024

exception Nothing_came

type head = { status : int; headers : Headers.t; stays : bool (* the connection, so that another request can follow *) }

let line server input =
  try Eio.Buf_read.line input with Eio.Buf_read.Buffer_limit_exceeded -> Dial.fail server "sends a line of more than %d KB" (most_head / 1024)

let head server input ~is_reused =
  let fail fmt = Dial.fail server fmt in
  let before = Eio.Buf_read.consumed_bytes input in
  if is_reused then begin match Eio.Buf_read.ensure input 1 with () -> () | exception (End_of_file | Eio.Io _) -> raise Nothing_came end;
  let head_line () =
    let line = try line server input with End_of_file -> fail "has ended the connection without an answer" in
    if Eio.Buf_read.consumed_bytes input - before > most_head then fail "sends more than %d KB of headers" (most_head / 1024);
    line
  in
  let rec head () =
    let first = head_line () in
    let minor, status =
      match Scanf.sscanf_opt first "HTTP/1.%d %3d" (fun minor status -> (minor, status)) with
      | Some (minor, status) when status >= 100 -> (minor, status)
      | _ -> fail "speaks no HTTP here: it begins with %S" (String.sub first 0 (min 40 (String.length first)))
    in
    let rec fields before =
      match Client_request.split_at ":" (head_line ()) with
      | "", "" -> List.rev before
      | _, "" -> fields before
      | name, value -> fields ((String.trim name, String.trim (String.sub value 1 (String.length value - 1))) :: before)
    in
    let headers = fields [] in
    (* an answer on the way: the server has seen the call, or has a hint for the browser *)
    if status < 200 && status <> 101 then head ()
    else { status; headers; stays = minor >= 1 && not (Headers.has_token headers "connection" "close") }
  in
  head ()

type framing = Nothing | Length of int | Chunks | To_the_end

let framing server ~meth { status; headers; _ } =
  let every name = List.concat_map (fun line -> List.map String.trim (String.split_on_char ',' line)) (Headers.get_all headers name) in
  match (List.map String.lowercase_ascii (every "transfer-encoding"), List.sort_uniq compare (every "content-length")) with
  | _ when meth = "HEAD" || status < 200 || status = 204 || status = 304 -> Nothing
  | [ "chunked" ], _ -> Chunks
  | (_ :: _ as codings), _ -> Dial.fail server "sends its answer as %s, which is not understood here" (String.concat ", " codings)
  | [], [] -> To_the_end
  | [], lengths -> (
    match List.map Headers.number lengths with
    | [ Some 0 ] -> Nothing
    | [ Some many ] -> Length many
    | _ -> Dial.fail server "sends an answer without a length: %S" (String.concat ", " lengths))

type body = { source : Body.source; is_over : unit -> bool }

let body server input ~at_most framing =
  let fail fmt = Dial.fail server fmt in
  let left = ref (match framing with Length many -> many | To_the_end -> max_int | Nothing | Chunks -> 0) in
  let read = ref 0 and is_over = ref (framing = Nothing) in
  let has_room many = if many > at_most - !read then fail "has an answer of more than %d bytes, which is all that is taken here" at_most in
  (match framing with Length many -> has_room many | _ -> ());
  let cut_off () = fail "has cut off its answer, after %d%s bytes" !read (match framing with Length many -> Printf.sprintf " of %d" many | _ -> "") in
  let line () = try line server input with End_of_file -> cut_off () in
  let next_chunk () =
    let size = String.trim (fst (Client_request.split_at ";" (line ()))) in
    let is_hex = function '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true | _ -> false in
    match if size <> "" && String.for_all is_hex size then int_of_string_opt ("0x" ^ size) else None with
    | Some 0 ->
      let rec trailers most = match line () with "" -> () | _ when most = 0 -> fail "sends more than 100 lines behind its answer" | _ -> trailers (most - 1) in
      trailers 100;
      is_over := true
    | Some many when many > 0 -> has_room many; left := many
    | _ -> fail "sends a chunk without a length: %S" size
  in
  let rec single_read into =
    if framing = Chunks && !left = 0 && not !is_over then next_chunk ();
    if !is_over then raise End_of_file;
    let room = Cstruct.sub into 0 (min !left (Cstruct.length into)) in
    match
      (* a large one does not take the way through the buffer *)
      if Eio.Buf_read.buffered_bytes input = 0 && Cstruct.length room >= 4096 then Eio.Flow.single_read (Dial.flow server) room
      else begin
        Eio.Buf_read.ensure input 1;
        let some = min (Cstruct.length room) (Eio.Buf_read.buffered_bytes input) in
        Cstruct.blit (Eio.Buf_read.peek input) 0 room 0 some;
        Eio.Buf_read.consume input some;
        some
      end
    with
    | exception End_of_file -> if framing = To_the_end then begin is_over := true; single_read into end else cut_off ()
    | some ->
      has_room some;
      left := !left - some;
      read := !read + some;
      if !left = 0 then begin
        match framing with
        | Chunks -> if line () <> "" then fail "sends a chunk that is longer than it says"
        | _ -> is_over := true
      end;
      some
  in
  { source = Body.from single_read; is_over = (fun () -> !is_over) }
