let () =
  let lines = In_channel.with_open_text "example.txt" In_channel.input_lines in
  let numbers = List.map int_of_string lines in
  List.iter (Printf.printf "%d\n") numbers
