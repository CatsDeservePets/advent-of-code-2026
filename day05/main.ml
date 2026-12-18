let read_buttons filename =
  In_channel.with_open_text filename In_channel.input_all
  |> String.trim |> String.split_on_char ' '

let () =
  let buttons = read_buttons "input.txt" in
  List.iter (Printf.printf "%s\n") buttons
