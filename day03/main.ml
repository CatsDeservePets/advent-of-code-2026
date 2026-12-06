let read_map filename =
  In_channel.with_open_text filename In_channel.input_lines |> Array.of_list

let show grid = Array.iter print_endline grid

let is_tree grid ~row ~col =
  row >= 0
  && row < Array.length grid
  && col >= 0
  && col < String.length grid.(row)
  && grid.(row).[col] = '#'

let () =
  let grid = read_map "example.txt" in
  show grid
