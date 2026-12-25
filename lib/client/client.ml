(* Calls to other servers. The client of hunt is for tests only; this one is for servers, over {!Dial}. *)

type 'body answer = { status : int; headers : (string * string) list; body : 'body }
type response = string answer
type body = Client_request.body = Text of string | Source of { length : int option; source : Body.source }

let header_get = Headers.get
let keeping = Client_pool.run

let secured ?authenticator (place : Client_request.place) server = if place.secure then Dial.secure ?authenticator server else server
let reader server = Eio.Buf_read.of_flow ~max_size:Client_response.most_head (Dial.flow server)

(* A line that is open, or a new one. Outside of a server, and of {!keeping}, it lasts for this call alone. *)
let with_line ~net ?authenticator ?(patience = 30.) ?(public = false) ~anew (place : Client_request.place) use =
  match Client_pool.current () with
  | None ->
    Dial.connect ~net ~patience ~public ~host:place.host ~port:place.port @@ fun server ->
    let server = secured ?authenticator place server in
    fst (use { Client_pool.server; input = reader server; hang_up = ignore } ~is_reused:false)
  | Some pool ->
    let whom = { Client_pool.secure = place.secure; host = place.host; port = place.port; public; authenticator } in
    let use line ~is_reused =
      match Dial.explained line.Client_pool.server (fun () -> use line ~is_reused) with
      | result, stays -> if stays then Client_pool.keep pool whom line else line.hang_up (); result
      | exception e -> let trace = Printexc.get_raw_backtrace () in line.hang_up (); Printexc.raise_with_backtrace e trace
    in
    (match if anew then None else Client_pool.take pool whom with
     | Some line -> Dial.wait_for line.server patience; use line ~is_reused:true
     | None ->
       let server, hang_up = Client_pool.dial pool whom ~net ~patience () in
       let server =
         try Dial.explained server (fun () -> secured ?authenticator place server)
         with e -> let trace = Printexc.get_raw_backtrace () in hang_up (); Printexc.raise_with_backtrace e trace
       in
       use { server; input = reader server; hang_up } ~is_reused:false)

(* Whether it does no harm if the server gets it twice. *)
let may_be_said_twice ~meth ~headers = function
  | Source _ -> false
  | Text _ -> List.mem meth [ "GET"; "HEAD"; "OPTIONS"; "PUT"; "DELETE" ] || Headers.mem headers "Idempotency-Key"

let unpacked server ~at_most { status; headers; body } =
  let read = ref 0 in
  let broken why = Dial.fail server "sends its answer as gzip, which it is not: %s" why in
  let source = Gzip.unpacked ~broken body in
  let single_read into =
    let some = Eio.Flow.single_read source into in
    read := !read + some;
    if !read > at_most then Dial.fail server "has an answer of more than %d bytes, which is all that is taken here" at_most;
    some
  in
  { status; headers = Headers.delete (Headers.delete headers "Content-Encoding") "Content-Length"; body = Body.from single_read }

let exchange ~net ?authenticator ?patience ?public ~at_most ~meth ~headers ~body place use =
  let is_ours_to_unpack = not (Headers.mem headers "Accept-Encoding" || Headers.mem headers "Range") in
  let headers = if is_ours_to_unpack then headers @ [ ("Accept-Encoding", "gzip") ] else headers in
  let connection = if Client_pool.current () = None then "close" else "" in
  let asked = Client_request.head place ~meth ~headers ~connection ~body in
  let talk { Client_pool.server; input; _ } ~is_reused =
    let has_sent = ref false in
    let send () =
      (* it may answer before it has taken all, and take no more *)
      (try
         (match body with
          | Text text when String.length text < 65536 -> Eio.Flow.copy_string (asked ^ text) (Dial.flow server)
          | _ -> Eio.Flow.copy_string asked (Dial.flow server); Client_request.send_body (Dial.flow server) body);
         has_sent := true
       with Eio.Io _ when Dial.is_lost server -> ());
      Eio.Fiber.await_cancel ()
    in
    Eio.Fiber.first send @@ fun () ->
    let head = Client_response.head server input ~is_reused in
    let framing = Client_response.framing server ~meth head in
    let { Client_response.source; is_over } = Client_response.body server input ~at_most framing in
    let answer = { status = head.status; headers = head.headers; body = source } in
    let is_packed = is_ours_to_unpack && framing <> Nothing && Headers.has_token head.headers "content-encoding" "gzip" in
    let result = use (if is_packed then unpacked server ~at_most answer else answer) in
    (result, head.stays && !has_sent && is_over () && Eio.Buf_read.buffered_bytes input = 0)
  in
  let call ~anew = with_line ~net ?authenticator ?patience ?public ~anew place talk in
  (* A server closes a line that nobody uses when it likes to, also at the moment when it is used again. *)
  try call ~anew:false
  with Client_response.Nothing_came ->
    if may_be_said_twice ~meth ~headers body then call ~anew:true
    else Dial.failed ~host:place.host ~port:place.port "has ended the connection without an answer, and may have done what it was asked"

let pass_over source =
  let nowhere = Cstruct.create 4096 in
  let rec go left = if left > 0 then match Eio.Flow.single_read source nowhere with n -> go (left - n) | exception End_of_file -> () in
  go 65536

(* What is only for the one server that was called does not go on to another. *)
let for_one_server = [ "Authorization"; "Cookie"; "Proxy-Authorization"; "Host" ]

let stream ~net ?authenticator ?patience ?public ?(at_most = max_int) ?(redirects = 0) ?(meth = "GET") ?(headers = []) ?(body = Text "") url use =
  let rec go ~left place ~meth ~headers ~body =
    let leads_on { status; headers = said; _ } =
      match (status, Headers.get said "location", body) with
      | (307 | 308), Some _, Source _ -> None (* it is read already *)
      | (301 | 302 | 303 | 307 | 308), Some location, _ when redirects > 0 ->
        if left = 0 then Dial.failed ~host:place.Client_request.host ~port:place.port "leads on for more than %d times" redirects;
        let next = Client_request.place (Client_request.follow place location) in
        (* what was encrypted does not go on in plain text *)
        if place.secure && not next.secure then None
        else begin
          let is_same = next.secure = place.secure && next.host = place.host && next.port = place.port in
          let headers = if is_same then headers else List.fold_left Headers.delete headers for_one_server in
          if meth = "HEAD" || status >= 307 || (meth = "GET" && body = Text "") then Some (next, meth, headers, body)
          else Some (next, "GET", Headers.delete headers "Content-Type", Text "")
        end
      | _ -> None
    in
    match
      exchange ~net ?authenticator ?patience ?public ~at_most ~meth ~headers ~body place @@ fun answer ->
      match leads_on answer with
      | Some next -> pass_over answer.body; Either.Left next
      | None -> Right (use answer)
    with
    | Right result -> result
    | Left (place, meth, headers, body) -> go ~left:(left - 1) place ~meth ~headers ~body
  in
  go ~left:redirects (Client_request.place url) ~meth ~headers ~body

let request ~net ?authenticator ?patience ?public ?(at_most = 8 * 1024 * 1024) ?redirects ?meth ?headers ?(body = "") url =
  stream ~net ?authenticator ?patience ?public ~at_most ?redirects ?meth ?headers ~body:(Text body) url (fun answer -> { answer with body = Body.to_string answer.body })

(* ---- websockets ---- *)

(* The server begins each of its messages anew, which spares an inflater for every connection, and so does this side. *)
let extension = "permessage-deflate; server_no_context_takeover; client_no_context_takeover"

let websocket ~net ~clock ?authenticator ?patience ?public ?(headers = []) ?(protocols = []) ?max_message ?ping_every url setup =
  let place = Client_request.place url in
  let key = Base64.encode_string (Token.random 16) in
  let ours =
    [ ("Upgrade", "websocket"); ("Sec-WebSocket-Version", "13"); ("Sec-WebSocket-Key", key) ]
    @ (if !Deflate.enabled then [ ("Sec-WebSocket-Extensions", extension) ] else [])
    @ if protocols = [] then [] else [ ("Sec-WebSocket-Protocol", String.concat ", " protocols) ]
  in
  let asked = Client_request.head place ~meth:"GET" ~headers:(headers @ ours) ~connection:"Upgrade" ~body:(Text "") in
  Dial.connect ~net ?patience ?public ~host:place.host ~port:place.port @@ fun server ->
  let server = secured ?authenticator place server in
  let input = reader server in
  Eio.Flow.copy_string asked (Dial.flow server);
  let head = Client_response.head server input ~is_reused:false in
  if head.status <> 101 then Dial.fail server "takes no websocket here: it answers with %d" head.status;
  if Headers.get head.headers "sec-websocket-accept" <> Some (Ws.accept_key key) then Dial.fail server "answers another websocket than this one";
  let protocol = Headers.get head.headers "sec-websocket-protocol" in
  Option.iter (fun name -> if not (List.mem name protocols) then Dial.fail server "speaks %S, which it was not asked for" name) protocol;
  let compressed =
    match Headers.get_all head.headers "sec-websocket-extensions" with
    | [] -> `No
    | [ agreed ] when !Deflate.enabled && List.mem "server_no_context_takeover" (List.map String.trim (String.split_on_char ';' agreed)) ->
      `Each
    | others -> Dial.fail server "wants the websocket with %s, which it was not asked for" (String.concat ", " others)
  in
  (* from here on it is asked with pings whether it is there *)
  Dial.may_be_silent server;
  let raised = ref None and last = ref None in
  let failed e trace = if !raised = None then raised := Some (e, trace) in
  let serve () =
    Eio.Switch.run @@ fun sw ->
    let r = Eio.Buf_read.of_flow ~max_size:max_int (Eio.Buf_read.as_flow input) in
    Eio.Buf_write.with_flow (Dial.flow server) @@ fun w ->
    Ws_connection.serve ~sw ~clock ~came:(fun () -> Dial.came server) ?ping_every ?protocol ?max_message
      ~mask:(fun () -> Token.random 4)
      ~compressed ~failed r w
      (fun ws -> last := Some ws; setup ws)
  in
  (try serve () with Peer.Gone -> ());
  Option.iter (fun (e, trace) -> Printexc.raise_with_backtrace e trace) !raised;
  Option.value (Option.bind !last (fun ws -> ws.Ws_channel.closed)) ~default:(1006, "")
