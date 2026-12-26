(* What a protocol does with a request that is answered: the last of the paws, the sending and the log are the same for each. *)

let as_it_is dispatch ?error conn resp ~whole =
  let resp = Dispatch.finished dispatch conn resp in
  let log () = Dispatch.log dispatch conn ?error ~status:resp.Http.status ~bytes:(String.length resp.body) in
  match whole resp with () -> log () | exception e -> log (); raise e

let respond dispatch ?error conn resp ~whole =
  match Dispatch.hooked dispatch conn resp with Ok resp | Error resp -> as_it_is dispatch ?error conn resp ~whole

let send dispatch conn ~whole ~stream =
  match Conn.stream conn with
  | None -> respond dispatch conn (Dispatch.answered conn) ~whole; true
  | Some what -> (
    let req = Conn.req conn in
    match Dispatch.hooked dispatch conn (Conn.resp_skeleton conn) with
    | Error resp -> as_it_is dispatch conn resp ~whole; true
    | Ok resp -> (
      let sent = ref 0 in
      let log ?error status = Dispatch.log dispatch conn ?error ~status ~bytes:!sent in
      match stream ~req ~resp ~sent what with
      | status, Answer_stream.Whole -> log status; true
      | status, Cut error -> log ?error status; false
      | _, Nothing None -> respond dispatch conn (Dispatch.answer_to dispatch conn (No_route req)) ~whole; true
      | _, Nothing (Some (e, backtrace)) -> respond dispatch ~error:(Access.failure e backtrace) conn (Dispatch.answer_to dispatch conn (Handler_exception (e, req))) ~whole; true
      | _, Refused why -> respond dispatch ~error:why conn (Dispatch.answer_to dispatch conn (No_route req)) ~whole; true
      | exception e -> log resp.status; raise e (* the client is gone, which is how most event streams end *)))
