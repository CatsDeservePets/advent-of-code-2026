let read_map filename =
  In_channel.with_open_text filename In_channel.input_lines |> Array.of_list

let () =
  let forest = read_map "example.txt" in
  Array.iteri
    (fun row line ->
      String.iteri
        (fun col cell -> Printf.printf "(%d, %d): %c" row col cell)
        line;
      print_endline "")
    forest
