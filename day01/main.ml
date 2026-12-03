let count_ids ids =
  let counts = Hashtbl.create 16 in
  List.iter
    (fun id ->
      let n = Option.value (Hashtbl.find_opt counts id) ~default:0 in
      Hashtbl.replace counts id (n + 1))
    ids;
  counts

let () =
  let lines = In_channel.with_open_text "example.txt" In_channel.input_lines in
  let numbers = List.map int_of_string lines in
  let counts = count_ids numbers in
  List.iter (Printf.printf "%d\n") numbers;
  Hashtbl.iter (Printf.printf "%d: %d\n") counts
