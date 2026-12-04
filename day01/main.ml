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
  Hashtbl.to_seq counts |> List.of_seq
  |> List.sort (fun a b -> Int.compare (snd b) (snd a))
  |> List.take 3 |> List.map fst

let () =
  read_ids "example.txt" |> count_ids |> top_ids |> List.fold_left ( * ) 1
  |> Printf.printf "%d\n"
