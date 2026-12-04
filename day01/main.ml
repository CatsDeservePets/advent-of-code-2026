let read_ids filename =
  In_channel.with_open_text filename In_channel.input_lines
  |> List.map int_of_string

let count_ids ids =
  let counts = Hashtbl.create 16 in
  List.iter
    (fun id ->
      let n = Option.value (Hashtbl.find_opt counts id) ~default:0 in
      Hashtbl.replace counts id (n + 1))
    ids;
  counts

let top_ids counts =
  let entries = Hashtbl.to_seq counts |> List.of_seq in
  List.sort (fun a b -> Int.compare (snd b) (snd a)) entries
  |> List.take 3 |> List.map fst

let () =
  let ids = read_ids "example.txt" in
  let counts = count_ids ids in
  let top_3 = top_ids counts in
  let product = List.fold_left ( * ) 1 top_3 in
  List.iter (Printf.printf "%d\n") ids;
  Hashtbl.iter (Printf.printf "%d: %d\n") counts;
  List.iter (Printf.printf "%d\n") top_3;
  Printf.printf "%d\n" product
