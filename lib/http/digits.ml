(* See the interface. *)

let decimal n =
  if n < 0 then string_of_int n
  else begin
    let rec count digits n = if n < 10 then digits else count (digits + 1) (n / 10) in
    let digits = count 1 n in
    let text = Bytes.create digits in
    let rec put i n =
      Bytes.unsafe_set text i (Char.unsafe_chr (48 + (n mod 10)));
      if i > 0 then put (i - 1) (n / 10)
    in
    put (digits - 1) n;
    Bytes.unsafe_to_string text
  end

let hex n =
  let rec count digits n = if n = 0 then digits else count (digits + 1) (n lsr 4) in
  let digits = max 1 (count 0 n) in
  let text = Bytes.create digits in
  let rec put i n =
    if i >= 0 then begin
      Bytes.unsafe_set text i (String.unsafe_get "0123456789abcdef" (n land 15));
      put (i - 1) (n lsr 4)
    end
  in
  put (digits - 1) n;
  Bytes.unsafe_to_string text

let%fixture as_the_library_has_it n = decimal n = string_of_int n && hex n = Printf.sprintf "%x" n
let%test "at the edges" = List.for_all as_the_library_has_it [ 0; 1; 9; 10; 15; 16; 99; 100; 255; 256; max_int; min_int; -1 ]
let%prop "any number" = fun (n : int) -> as_the_library_has_it n
