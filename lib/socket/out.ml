(* See the interface. *)

type t = { write : Bytes.t -> len:int -> string -> unit; mutable buffer : Bytes.t; mutable len : int; alone : Eio.Semaphore.t Lazy.t }

let make write = { write; buffer = Bytes.empty; len = 0; alone = lazy (Eio.Semaphore.make 1) }
let pending t = t.len

(* Buffers that nobody needs just now, so that a thousand connections at rest have none. Those that became large are left to the GC. *)
let size = 16 * 1024
let kept = 64

let free : Bytes.t list ref Domain.DLS.key = Domain.DLS.new_key (fun () -> ref [])

let take () =
  let free = Domain.DLS.get free in
  match !free with [] -> Bytes.create size | buffer :: others -> free := others; buffer

let rest t =
  if Bytes.length t.buffer = size then begin
    let free = Domain.DLS.get free in
    if List.compare_length_with !free kept < 0 then free := t.buffer :: !free
  end;
  t.buffer <- Bytes.empty

let send t text =
  let len = t.len in
  t.len <- 0;
  if len + String.length text > 0 then t.write t.buffer ~len text

let flush t = send t ""

let exclusively t f =
  let alone = Lazy.force t.alone in
  Eio.Semaphore.acquire alone;
  Fun.protect f ~finally:(fun () -> Eio.Semaphore.release alone)

(* copying more than this takes longer than sending it on its own *)
let long = 32 * 1024

let make_room t n =
  if Bytes.length t.buffer = 0 then t.buffer <- take ();
  let needed = t.len + n in
  if needed > Bytes.length t.buffer then begin
    let larger = Bytes.create (max needed (2 * Bytes.length t.buffer)) in
    Bytes.blit t.buffer 0 larger 0 t.len;
    t.buffer <- larger
  end

let string t text =
  let n = String.length text in
  if n >= long then send t text
  else begin
    if t.len + n > Bytes.length t.buffer then make_room t n;
    Bytes.unsafe_blit_string text 0 t.buffer t.len n;
    t.len <- t.len + n
  end

let rec with_room t write =
  let until = write t.buffer t.len in
  if until >= 0 then t.len <- until else begin make_room t (-until); with_room t write end

let%test "all goes out in its order, whether it is short or long" =
  let sent = Buffer.create 1000 and expected = Buffer.create 1000 in
  let out = make (fun buffer ~len text -> Buffer.add_subbytes sent buffer 0 len; Buffer.add_string sent text) in
  let put text = string out text; Buffer.add_string expected text in
  List.iter (fun n -> put (String.init n (fun i -> Char.chr (97 + ((i + n) mod 26))))) [ 3; 0; 15_000; 5_000; 31_000; 100_000; 1; 32_768; 7 ];
  Hunt_unit.check "the last waits" (pending out = 7);
  flush out;
  rest out;
  put "again";
  flush out;
  pending out = 0 && Buffer.contents sent = Buffer.contents expected
