(* Response_writer. *)
open Response_writer

(* what goes over the wire for this stream, how it has ended, and the bytes that were counted; [meanwhile] runs before each write *)
let answered_ ?(meth = Http.GET) ?(version = "HTTP/1.1") ?(headers = []) ?(status = 200) ?(meanwhile = ignore) of_ =
  Eio_main.run @@ fun env ->
  let wire = Buffer.create 100 and sent = ref 0 in
  let module Wire = struct
    type t = unit
    let single_write () what = meanwhile (); List.iter (fun part -> Buffer.add_string wire (Cstruct.to_string part)) what; Cstruct.lenv what
    let copy () ~src:_ = ()
  end in
  let flow = Eio.Resource.T ((), Eio.Flow.Pi.sink (module Wire)) in
  let req = Http.make_request ~meth ~path:"/" ~version ~headers () and resp = { Http.status; headers = [ ("x-own", "1") ]; body = "" } in
  let ended = (let w = Out.make (fun buffer ~len text -> Eio.Flow.write flow [ Cstruct.of_bytes buffer ~len; Cstruct.of_string text ]) in let ended = stream w flow ~fs:(Eio.Stdenv.fs env) ~req ~resp ~keep_alive:true ~sent of_ in Out.flush w; ended) in
  (Buffer.contents wire, ended, !sent)

let sent_ ?meth ?version ?status ?meanwhile of_ = let wire, (_, ended), sent = answered_ ?meth ?version ?status ?meanwhile of_ in (wire, ended, sent)

let body_ wire =
  let rec from i = if String.sub wire i 4 = "\r\n\r\n" then String.sub wire (i + 4) (String.length wire - i - 4) else from (i + 1) in
  from 0

let head_has_ line wire = List.mem line (String.split_on_char '\n' wire |> List.map String.trim)

let%test "neither a value nor a name of a header begins another one" =
  let header k v = let b = Buffer.create 100 in let w = Out.make (fun buffer ~len text -> Buffer.add_subbytes b buffer 0 len; Buffer.add_string b text) in put_headers w [ (k, v) ]; Out.flush w; Buffer.contents b in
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

let%test_unit "of a file the client gets what it needs" =
  let text = String.init 100_000 (fun i -> Char.chr (97 + (i mod 26))) in
  a_file_ text (fun path ->
      let ask ?meth ?status headers = let wire, (status, _), sent = answered_ ?meth ?status ~headers (File (path, "video/mp4")) in (status, body_ wire, sent, wire) in
      let _, _, _, wire = ask [] in
      let value name = List.find_map (fun line -> let n = String.length name + 2 in if String.starts_with ~prefix:(name ^ ": ") line then Some (String.trim (String.sub line n (String.length line - n))) else None) (String.split_on_char '\n' wire) |> Option.get in
      let etag = value "etag" and date = value "last-modified" in
      let status, body, sent, wire = ask [ ("Range", "bytes=52000-52025") ] in
      Hunt_unit.check "a part" (status = 206 && body = "abcdefghijklmnopqrstuvwxyz" && sent = 26 && head_has_ "content-range: bytes 52000-52025/100000" wire && head_has_ "content-length: 26" wire);
      let status, body, _, wire = ask ~meth:HEAD [ ("Range", "bytes=-5") ] in
      Hunt_unit.check "its head" (status = 206 && body = "" && head_has_ "content-length: 5" wire);
      let status, _, sent, wire = ask [ ("Range", "bytes=100000-") ] in
      Hunt_unit.check "no such part" (status = 416 && sent = 0 && head_has_ "content-range: bytes */100000" wire && head_has_ "HTTP/1.1 416 Range Not Satisfiable" wire);
      let nothing headers = let status, body, _, wire = ask headers in status = 304 && body = "" && head_has_ ("etag: " ^ etag) wire && not (Support.contains wire "content-length") in
      Hunt_unit.check "it has it" (nothing [ ("If-None-Match", etag) ] && nothing [ ("If-Modified-Since", date) ]);
      let _, body, _, _ = ask [ ("Range", "bytes=1-"); ("If-Range", "\"another\"") ] in
      Hunt_unit.check "a part of another is all of this" (body = text);
      let status, body, _, _ = ask ~status:404 [ ("Range", "bytes=1-2") ] in
      Hunt_unit.check "the page for what is not there is sent as it is" (status = 404 && body = text))

let%test_unit "what is made piece by piece is compressed, and each piece can be read at once" =
  let page = String.concat "" (List.init 200 (Printf.sprintf "<li>hare %d</li>")) in
  let rec chunks wire =
    let at = String.index wire '\r' in
    let n = int_of_string ("0x" ^ String.sub wire 0 at) in
    if n = 0 then [] else String.sub wire (at + 2) n :: chunks (String.sub wire (at + n + 4) (String.length wire - at - n - 4))
  in
  let ask ?(content_type = "text/html; charset=utf-8") () =
    let wire, _, _ = answered_ ~headers:[ ("Accept-Encoding", "gzip") ] (Chunked (content_type, fun emit -> emit page; emit "</ul>")) in
    (wire, chunks (body_ wire))
  in
  let wire, pieces = ask () in
  let reader = Flate.stream (Zlib.create_inflate ~window_bits:31 ()) in
  Hunt_unit.check "the first alone" (Flate.run reader (List.hd pieces) No_flush = page);
  Hunt_unit.check "all of them" (Gzip.gunzip (String.concat "" pieces) = page ^ "</ul>");
  Hunt_unit.check "it says so" (head_has_ "content-encoding: gzip" wire && head_has_ "vary: Accept-Encoding" wire);
  Hunt_unit.check "events are sent as they are" (snd (ask ~content_type:"text/event-stream" ()) = [ page; "</ul>" ]);
  Hunt_unit.check "and pictures" (snd (ask ~content_type:"image/png" ()) = [ page; "</ul>" ])
