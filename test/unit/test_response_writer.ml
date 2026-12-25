(* Response_writer. *)
open Response_writer

(* what goes over the wire for this stream, how it has ended, and the bytes that were counted; [meanwhile] runs before each write *)
let sent_ ?(meth = Http.GET) ?(version = "HTTP/1.1") ?(status = 200) ?(meanwhile = ignore) of_ =
  Eio_main.run @@ fun env ->
  let wire = Buffer.create 100 and sent = ref 0 in
  let module Wire = struct
    type t = unit
    let single_write () what = meanwhile (); List.iter (fun part -> Buffer.add_string wire (Cstruct.to_string part)) what; Cstruct.lenv what
    let copy () ~src:_ = ()
  end in
  let flow = Eio.Resource.T ((), Eio.Flow.Pi.sink (module Wire)) in
  let req = Http.make_request ~meth ~path:"/" ~version () and resp = { Http.status; headers = [ ("x-own", "1") ]; body = "" } in
  let ended = Eio.Buf_write.with_flow flow (fun w -> stream w flow ~fs:(Eio.Stdenv.fs env) ~req ~resp ~keep_alive:true ~sent of_) in
  (Buffer.contents wire, ended, !sent)

let body_ wire =
  let rec from i = if String.sub wire i 4 = "\r\n\r\n" then String.sub wire (i + 4) (String.length wire - i - 4) else from (i + 1) in
  from 0

let head_has_ line wire = List.mem line (String.split_on_char '\n' wire |> List.map String.trim)

let%test "neither a value nor a name of a header begins another one" =
  let header k v = let b = Buffer.create 100 in Eio_main.run (fun _ -> Eio.Buf_write.with_flow (Eio.Flow.buffer_sink b) (fun w -> put_header w k v)); Buffer.contents b in
  header "x-tag" "a\r\nset-cookie: b" = "x-tag: a  set-cookie: b\r\n"
  && header "x-a: b\r\nset-cookie" "c" = "x-a--b--set-cookie: c\r\n"

let a_file_ content use =
  let path = Filename.temp_file "paw" ".txt" in
  Out_channel.with_open_bin path (fun out -> output_string out content);
  Fun.protect ~finally:(fun () -> if Sys.file_exists path then Sys.remove path) (fun () -> use path)

let%test_unit "a file is sent as it is, with its size" =
  let large = String.init 200_000 (fun i -> Char.chr (i mod 256)) in
  a_file_ large (fun path ->
      let wire, ended, sent = sent_ (File (path, "text/csv")) in
      Hunt_unit.check "all of it" (body_ wire = large && ended = Whole && sent = 200_000);
      Hunt_unit.check "its head" (List.for_all (fun line -> head_has_ line wire) [ "HTTP/1.1 200 OK"; "content-length: 200000"; "content-type: text/csv"; "x-own: 1"; "connection: keep-alive" ]);
      let wire, ended, sent = sent_ ~meth:HEAD (File (path, "text/csv")) in
      Hunt_unit.check "to HEAD only that" (body_ wire = "" && head_has_ "content-length: 200000" wire && ended = Whole && sent = 0))

let%test_unit "a file that changes while it is sent does not run into the next answer" =
  let append path () = Out_channel.with_open_gen [ Open_append; Open_binary ] 0o600 path (fun out -> output_string out "more") in
  a_file_ "a log" (fun path ->
      let wire, ended, _ = sent_ ~meanwhile:(append path) (File (path, "text/plain")) in
      Hunt_unit.check "what was there" (body_ wire = "a log" && ended = Whole));
  a_file_ (String.make 100_000 'x') (fun path ->
      let _, ended, sent = sent_ ~meanwhile:(fun () -> Unix.truncate path 10) (File (path, "text/plain")) in
      Hunt_unit.check "the connection is closed when something is missing" (match ended with Cut (Some _) -> sent < 100_000 | _ -> false))

let%test_unit "of what cannot be sent there is not even a head" =
  let nothing what path expected = Hunt_unit.check what (match sent_ (File (path, "text/plain")) with "", Nothing why, 0 -> Option.is_some why = expected | _ -> false) in
  nothing "no such file" "/no/such/file" false;
  nothing "a directory" (Filename.get_temp_dir_name ()) false;
  a_file_ "secret" (fun path ->
      let refused path = Hunt_unit.check path (match sent_ (File (path, "text/plain")) with "", Refused _, 0 -> true | _ -> false) in
      refused (Filename.concat (Filename.dirname path) (Filename.concat "x/.." (Filename.basename path)));
      refused (path ^ "\000.png");
      Unix.chmod path 0;
      if Unix.getuid () <> 0 then nothing "one that may not be read is a failure" path true)

let%test_unit "chunks end with an empty one, and what fails in between ends without it" =
  let hello emit = emit "hello"; emit ""; emit " world" in
  let wire, ended, sent = sent_ (Chunked ("text/plain", hello)) in
  Hunt_unit.check "whole" (body_ wire = "5\r\nhello\r\n6\r\n world\r\n0\r\n\r\n" && head_has_ "transfer-encoding: chunked" wire && ended = Whole && sent = 11);
  let wire, ended, _ = sent_ (Chunked ("text/plain", fun emit -> emit "hello"; failwith "the disk is full")) in
  Hunt_unit.check "cut" (body_ wire = "5\r\nhello\r\n" && match ended with Cut (Some why) -> String.starts_with ~prefix:"Failure" why | _ -> false);
  let made = ref false in
  let wire, ended, _ = sent_ ~meth:HEAD (Chunked ("text/plain", fun _ -> made := true)) in
  Hunt_unit.check "to HEAD nothing is made" (body_ wire = "" && ended = Whole && not !made);
  let wire, ended, _ = sent_ ~version:"HTTP/1.0" (Chunked ("text/plain", hello)) in
  Hunt_unit.check "HTTP/1.0 has no chunks" (body_ wire = "hello world" && (not (head_has_ "transfer-encoding: chunked" wire)) && head_has_ "connection: close" wire && ended = Cut None);
  let wire, ended, sent = sent_ ~status:304 (Chunked ("text/plain", hello)) in
  Hunt_unit.check "of a 304 there is only the head" (wire = "HTTP/1.1 304 Not Modified\r\nx-own: 1\r\nconnection: keep-alive\r\n\r\n" && ended = Whole && sent = 0)
