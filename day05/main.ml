let read_buttons filename =
  In_channel.with_open_text filename In_channel.input_all
  |> String.trim |> String.split_on_char ' '

let append n a =
  if n = 0 then a else string_of_int n ^ string_of_int a |> int_of_string

let mul n a = n * a
let div n a = n / a

let repl n a b =
  String.replace_all ~sub:(string_of_int a) ~by:(string_of_int b)
    (string_of_int n)
  |> int_of_string

let oct n = Printf.sprintf "%o" n |> int_of_string

let bksp n =
  let s = string_of_int n in
  if String.length s <= 1 then 0 else String.drop_last 1 s |> int_of_string

let () =
  assert (append 0 3 = 3);
  assert (append 3 3 = 33);
  assert (mul 0 11 = 0);
  assert (mul 123 11 = 1353);
  assert (div 118 7 = 16);
  assert (div 16 7 = 2);
  assert (repl 101 1 8 = 808);
  assert (repl 0 0 8 = 8);
  assert (oct 123 = 173);
  assert (oct 173 = 255);
  assert (bksp 26 = 2);
  assert (bksp 2 = 0);
  assert (bksp 0 = 0)

let () =
  let buttons = read_buttons "input.txt" in
  List.iter (Printf.printf "%s\n") buttons
