(* Paw — THE primitive. A [paw] touches a connection: [Conn.t -> Conn.t]. It either
   passes the conn through (declines) or answers it (sets a response, which short-circuits
   the rest). Middleware, a route, static serving, the websocket upgrade, the whole SSR app
   — ALL are paws. (Named for the desert fox: it touches connections, sometimes repeatedly.)

   This module is the connection's verb layer, in two halves:
   - the ALGEBRA — compose paws into a pipeline ({!seq}) and run a pipeline ({!run_conn} /
     {!run}); the identity is {!pass};
   - the CONSTRUCTORS — make a paw from raw matching: the route verbs ({!get}/{!post}/… and
     the general {!on}) and a [request -> response] {!fallthrough}. (Routes are not a
     separate concept — a route is just a paw guarded by method + path.)

   This is Plug's model with one refinement: an answered conn auto-skips downstream paws, so
   a pipeline reads as a clean top-to-bottom |> chain and precedence is just order. The
   higher-level batteries (logger, auth, …) live in their own modules under the [Paw]
   namespace ([Paw.Logger], [Paw.Session], …), each a [make] returning one of these paws. *)

module H = Http

(* ============================ the primitive + its algebra =================== *)

type t = Conn.t -> Conn.t

(* walk the paws, applying each only while the conn is unanswered. A top-level recursive function (not
   a [List.fold_left] with an inline closure) so running a compiled pipeline allocates no closure per
   request — only the [seq] wrapper, built once. *)
let rec run_seq c = function [] -> c | p :: rest -> if Conn.answered c then c else run_seq (p c) rest

(* compose paws left-to-right into one paw; each runs only while the conn is unanswered, so
   order is precedence and the first to answer wins *)
let seq (paws : t list) : t = fun c -> run_seq c paws

(* the identity paw (declines everything) — the unit of {!seq}; handy as a placeholder *)
let pass : t = fun c -> c

(* run a pipeline over a request, returning the final conn (the server inspects it for an
   HTTP response or a websocket upgrade) *)
let run_conn (p : t) (req : H.request) : Conn.t = p (Conn.make req)

(* run a pipeline to an HTTP response (an unanswered conn becomes a 404). Handy for pure
   tests of HTTP-answering pipelines. *)
let run (p : t) (req : H.request) : H.response =
  match Conn.resp (run_conn p req) with Some r -> r | None -> H.text ~status:404 "404 Not Found"

(* ============================ constructors ================================== *)

(* a method+path route; [h] is run when it matches. A pattern with [:name]/[*name] captures path
   params onto the conn (read with {!Conn.path_param}); a plain pattern is an exact string match.
   The matching rules live in {!Paw_pattern} (shared with the compiled {!Route_table}); the pattern's
   shape — whether it has holes, and which — is computed ONCE here at construction,
   never per request, so dispatch is a method check plus either one string compare (static) or a
   segment match (dynamic), with no re-scan of the pattern on the hot path. *)
let on (m : H.meth) (pattern : string) (h : t) : t =
  let pattern = Paw_pattern.of_string pattern in
  match Paw_pattern.path pattern with
  | Some path -> fun c -> if Route_match.meth_matches m (Conn.meth c) && Conn.path c = path then Conn.enter c h else c
  | None ->
    fun c ->
      if not (Route_match.meth_matches m (Conn.meth c)) then c
      else match Paw_pattern.read pattern (Paw_path.split (Conn.path c)) with Some ps -> Conn.enter (Conn.set_path_params c ps) h | None -> c

let get path h = on H.GET path h
let post path h = on H.POST path h
let put path h = on H.PUT path h
let delete path h = on H.DELETE path h
let patch path h = on H.PATCH path h

(* a fallthrough paw from a [request -> response option] (e.g. static files): answers when
   it yields Some, else declines *)
let fallthrough (f : H.request -> H.response option) : t =
 fun c -> match f (Conn.req c) with Some r -> Conn.enter c (fun c -> Conn.respond c r) | None -> c
