(* How HTTP/2 writes headers (RFC 7541): by their number in a table that both sides keep, or in letters. *)

let static =
  [|
    (":authority", ""); (":method", "GET"); (":method", "POST"); (":path", "/"); (":path", "/index.html"); (":scheme", "http"); (":scheme", "https");
    (":status", "200"); (":status", "204"); (":status", "206"); (":status", "304"); (":status", "400"); (":status", "404"); (":status", "500");
    ("accept-charset", ""); ("accept-encoding", "gzip, deflate"); ("accept-language", ""); ("accept-ranges", ""); ("accept", "");
    ("access-control-allow-origin", ""); ("age", ""); ("allow", ""); ("authorization", ""); ("cache-control", ""); ("content-disposition", "");
    ("content-encoding", ""); ("content-language", ""); ("content-length", ""); ("content-location", ""); ("content-range", ""); ("content-type", "");
    ("cookie", ""); ("date", ""); ("etag", ""); ("expect", ""); ("expires", ""); ("from", ""); ("host", ""); ("if-match", "");
    ("if-modified-since", ""); ("if-none-match", ""); ("if-range", ""); ("if-unmodified-since", ""); ("last-modified", ""); ("link", "");
    ("location", ""); ("max-forwards", ""); ("proxy-authenticate", ""); ("proxy-authorization", ""); ("range", ""); ("referer", ""); ("refresh", "");
    ("retry-after", ""); ("server", ""); ("set-cookie", ""); ("strict-transport-security", ""); ("transfer-encoding", ""); ("user-agent", "");
    ("vary", ""); ("via", ""); ("www-authenticate", "");
  |]

(* letters of different lengths *)

(* The bits that each byte takes. The codes follow from that: they are given in order, the short ones first. *)
let lengths =
  [|
    13; 23; 28; 28; 28; 28; 28; 28; 28; 24; 30; 28; 28; 30; 28; 28; 28; 28; 28; 28; 28; 28; 30; 28; 28; 28; 28; 28; 28;
    28; 28; 28; 6; 10; 10; 12; 13; 6; 8; 11; 10; 10; 8; 11; 8; 6; 6; 6; 5; 5; 5; 6; 6; 6; 6; 6; 6; 6; 7; 8; 15; 6; 12;
    10; 13; 6; 7; 7; 7; 7; 7; 7; 7; 7; 7; 7; 7; 7; 7; 7; 7; 7; 7; 7; 7; 7; 7; 7; 8; 7; 8; 13; 19; 13; 14; 6; 15; 5; 6;
    5; 6; 5; 6; 6; 6; 5; 7; 7; 6; 6; 6; 5; 6; 7; 6; 5; 5; 6; 7; 7; 7; 7; 7; 15; 11; 14; 13; 28; 20; 22; 20; 20; 22; 22;
    22; 23; 22; 23; 23; 23; 23; 23; 24; 23; 24; 24; 22; 23; 24; 23; 23; 23; 23; 21; 22; 23; 22; 23; 23; 24; 22; 21; 20;
    22; 22; 23; 23; 21; 23; 22; 22; 24; 21; 22; 23; 23; 21; 21; 22; 21; 23; 22; 23; 23; 20; 22; 22; 22; 23; 22; 22; 23;
    26; 26; 20; 19; 22; 23; 22; 25; 26; 26; 26; 27; 27; 26; 24; 25; 19; 21; 26; 27; 27; 26; 27; 24; 21; 21; 26; 26; 28;
    27; 27; 27; 20; 24; 20; 21; 22; 21; 21; 23; 22; 22; 25; 25; 24; 24; 26; 23; 26; 27; 26; 26; 27; 27; 27; 27; 27; 28;
    27; 27; 27; 27; 27; 26;
  |]

let codes =
  let codes = Array.make 256 0 and code = ref 0 in
  for length = 5 to 30 do
    code := !code lsl 1;
    Array.iteri (fun byte its -> if its = length then begin codes.(byte) <- !code; incr code end) lengths
  done;
  codes

(* Read four bits at a time. A state is a place in the tree of the codes, and says for each four bits where they lead to, which byte was
   complete on the way there, if any, and whether a text may end there: what is left of its last byte is ones, and fewer than eight. *)
let states, may_end =
  (* the tree: two numbers for each node, a node or the byte that is complete, as -1 - byte *)
  let nodes = Array.make 512 0 and size = ref 1 in
  Array.iteri
    (fun byte code ->
      let rec go node bit =
        let at = (2 * node) + ((code lsr bit) land 1) in
        if bit = 0 then nodes.(at) <- -1 - byte
        else begin
          if nodes.(at) = 0 then begin nodes.(at) <- !size; incr size end;
          go nodes.(at) (bit - 1)
        end
      in
      go 0 (lengths.(byte) - 1))
    codes;
  (* what no byte has is the end of a text, which nobody may write *)
  let wrong = 0xffffff in
  let step node four =
    let rec go node bit byte =
      if bit < 0 then (node lsl 9) lor byte
      else
        match nodes.((2 * node) + ((four lsr bit) land 1)) with
        | 0 -> wrong
        | next when next > 0 -> go next (bit - 1) byte
        | leaf -> go 0 (bit - 1) (0x100 lor (-1 - leaf))
    in
    go node 3 0
  in
  let may_end = Array.make 256 false in
  let rec ones node left = may_end.(node) <- true; if left > 0 then ones nodes.((2 * node) + 1) (left - 1) in
  ones 0 7;
  (Array.init (256 * 16) (fun i -> step (i / 16) (i mod 16)), may_end)

exception Wrong

let unpacked text ~from ~length =
  let out = Buffer.create (length * 8 / 5) in
  let rec go i node =
    if i = 2 * length then begin if not (Array.unsafe_get may_end node) then raise Wrong end
    else begin
      let byte = Char.code (String.unsafe_get text (from + (i / 2))) in
      let four = if i land 1 = 0 then byte lsr 4 else byte land 15 in
      let next = Array.unsafe_get states ((16 * node) + four) in
      if next = 0xffffff then raise Wrong;
      if next land 0x100 <> 0 then Buffer.add_char out (Char.unsafe_chr (next land 0xff));
      go (i + 1) (next lsr 9)
    end
  in
  go 0 0;
  Buffer.contents out

let packed_length text =
  let bits = ref 0 in
  String.iter (fun c -> bits := !bits + Array.unsafe_get lengths (Char.code c)) text;
  (!bits + 7) / 8

let put_packed out text =
  let bits = ref 0 and many = ref 0 in
  let byte c =
    let length = Array.unsafe_get lengths (Char.code c) in
    bits := (!bits lsl length) lor Array.unsafe_get codes (Char.code c);
    many := !many + length;
    while !many >= 8 do
      many := !many - 8;
      Buffer.add_char out (Char.unsafe_chr ((!bits lsr !many) land 0xff))
    done;
    bits := !bits land 0xff
  in
  String.iter byte text;
  if !many > 0 then Buffer.add_char out (Char.unsafe_chr (((!bits lsl (8 - !many)) lor (0xff lsr !many)) land 0xff))

(* The newest stands first, and the oldest goes when there is no more room. An entry counts for 32 bytes more than its letters, so there
   are never more than 128 of them. *)
let usual = 4096
let slots = usual / 32

type table = { entries : (string * string) array; mutable newest : int; mutable many : int; mutable size : int; mutable room : int }

let table () = { entries = Array.make slots ("", ""); newest = 0; many = 0; size = 0; room = usual }
let weight (name, value) = String.length name + String.length value + 32
let nth t i = Array.unsafe_get t.entries ((t.newest - i) land (slots - 1))

let rec shrink t room =
  if t.size > room then begin
    let at = (t.newest - t.many + 1) land (slots - 1) in
    t.size <- t.size - weight t.entries.(at);
    t.entries.(at) <- ("", "");
    t.many <- t.many - 1;
    shrink t room
  end

let add t entry =
  let weight = weight entry in
  shrink t (max 0 (t.room - weight));
  if weight <= t.room then begin
    t.newest <- (t.newest + 1) land (slots - 1);
    t.entries.(t.newest) <- entry;
    t.many <- t.many + 1;
    t.size <- t.size + weight
  end

let resize t room = t.room <- room; shrink t room

let entry t i =
  if i <= 0 then raise Wrong
  else if i <= Array.length static then Array.unsafe_get static (i - 1)
  else begin
    let i = i - Array.length static - 1 in
    if i >= t.many then raise Wrong;
    nth t i
  end

let read t ~at_most text =
  let n = String.length text and at = ref 0 in
  let byte () = if !at >= n then raise Wrong; let c = Char.code (String.unsafe_get text !at) in incr at; c in
  let number first bits =
    let full = (1 lsl bits) - 1 in
    let small = first land full in
    if small < full then small
    else begin
      let rec more sum shift =
        if shift > 21 then raise Wrong;
        let b = byte () in
        let sum = sum + ((b land 0x7f) lsl shift) in
        if b land 0x80 <> 0 then more sum (shift + 7) else sum
      in
      more full 0
    end
  in
  let letters () =
    let first = byte () in
    let length = number first 7 in
    if length > n - !at then raise Wrong;
    let from = !at in
    at := !at + length;
    if first land 0x80 <> 0 then unpacked text ~from ~length else String.sub text from length
  in
  let pair index = let name = if index = 0 then letters () else fst (entry t index) in let value = letters () in (name, value) in
  (* A few bytes can name a long entry again and again. All is read, since what follows on this connection goes by the table. *)
  let rec go headers size ~begins =
    if !at >= n then if size > at_most then None else Some (List.rev headers)
    else begin
      let first = byte () in
      let more entry = let size = size + weight entry in go (if size > at_most then [] else entry :: headers) (min size (at_most + 1)) ~begins:false in
      if first land 0x80 <> 0 then more (entry t (number first 7))
      else if first land 0x40 <> 0 then begin let pair = pair (number first 6) in add t pair; more pair end
      else if first land 0x20 <> 0 then begin
        let room = number first 5 in
        if (not begins) || room > usual then raise Wrong;
        resize t room;
        go headers size ~begins:true
      end
      else more (pair (number first 4))
    end
  in
  go [] 0 ~begins:true

type habit = Stays | Changes | Secret

(* What is another one each time would only push the others out of the table, and what is a secret stands in none, where its length
   could be guessed at. *)
let habits =
  let changes = [ "content-length"; "content-range"; "date"; "etag"; "last-modified"; "location"; "age"; "x-request-id"; "x-response-time" ] in
  let secrets = [ "set-cookie"; "cookie"; "authorization"; "proxy-authorization" ] in
  List.map (fun name -> (name, Changes)) changes @ List.map (fun name -> (name, Secret)) secrets

(* of each name that is known, where it stands first, or 0 *)
let names =
  let names = Hashtbl.create 200 in
  let habit name = Option.value (List.assoc_opt name habits) ~default:Stays in
  Array.iteri (fun i (name, _) -> if not (Hashtbl.mem names name) then Hashtbl.replace names name (i + 1, habit name)) static;
  List.iter (fun (name, habit) -> if not (Hashtbl.mem names name) then Hashtbl.replace names name (0, habit)) habits;
  names

let unknown = (0, Stays)

let put_number out ~first ~bits number =
  let full = (1 lsl bits) - 1 in
  if number < full then Buffer.add_char out (Char.unsafe_chr (first lor number))
  else begin
    Buffer.add_char out (Char.unsafe_chr (first lor full));
    let rec more n =
      if n < 128 then Buffer.add_char out (Char.unsafe_chr n)
      else begin Buffer.add_char out (Char.unsafe_chr (0x80 lor (n land 0x7f))); more (n lsr 7) end
    in
    more (number - full)
  end

let put_letters out text =
  let n = String.length text in
  let packed = packed_length text in
  if packed < n then begin put_number out ~first:0x80 ~bits:7 packed; put_packed out text end
  else begin put_number out ~first:0 ~bits:7 n; Buffer.add_string out text end

let rec in_static name value i =
  if i > Array.length static then 0
  else
    let n, v = Array.unsafe_get static (i - 1) in
    if not (String.equal n name) then 0 else if String.equal v value then i else in_static name value (i + 1)

let rec in_table t name value i =
  if i = t.many then 0
  else
    let n, v = nth t i in
    if String.equal v value && String.equal n name then Array.length static + 1 + i else in_table t name value (i + 1)

(* [name] is in small letters *)
let put t out name value =
  let first, habit = match Hashtbl.find names name with known -> known | exception Not_found -> unknown in
  let habit = if habit = Stays && String.length value > 1024 then Changes else habit in
  let index = if first = 0 then 0 else in_static name value first in
  let index = if index = 0 && habit = Stays then in_table t name value 0 else index in
  if index > 0 then put_number out ~first:0x80 ~bits:7 index
  else begin
    (match habit with
     | Stays -> put_number out ~first:0x40 ~bits:6 first; add t (name, value)
     | Changes -> put_number out ~first:0 ~bits:4 first
     | Secret -> put_number out ~first:0x10 ~bits:4 first);
    if first = 0 then put_letters out name;
    put_letters out value
  end

let put_room t out room =
  let room = min room usual in
  if room <> t.room then begin
    resize t room;
    put_number out ~first:0x20 ~bits:5 room
  end
