(* HEAD is satisfied by a GET route (the responder strips the body downstream) *)
let meth_matches (want : Http.meth) (got : Http.meth) : bool = got = want || (want = Http.GET && got = Http.HEAD)
