(* To wait for something that another fiber of this domain does. *)

type t = { mutable waiting : unit Eio.Promise.u list }

let make () = { waiting = [] }
let await t = let rung, ring = Eio.Promise.create () in t.waiting <- ring :: t.waiting; Eio.Promise.await rung

let ring t =
  if t.waiting <> [] then begin
    let all = List.rev t.waiting in
    t.waiting <- [];
    List.iter (fun one -> Eio.Promise.resolve one ()) all
  end
