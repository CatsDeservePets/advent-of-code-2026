let read_ids filename =
  In_channel.with_open_text filename In_channel.input_lines
  |> List.map int_of_string

let count_ids ids =
  let counts = Hashtbl.create 16 in
  List.iter
    (fun id ->
      let n = Hashtbl.find_opt counts id |> Option.value ~default:0 in
      Hashtbl.replace counts id (n + 1))
    ids;
  counts

let sort_by_count counts =
  Hashtbl.to_seq counts |> List.of_seq
  |> List.sort (fun a b -> Int.compare (snd a) (snd b))
  |> List.map fst

let product = List.fold_left ( * ) 1

let () =
  let ids = read_ids "input.txt" |> count_ids |> sort_by_count in
  Printf.printf "Part 1: %d\n" (ids |> List.rev |> List.take 3 |> product);
  Printf.printf "Part 2: %d\n" (ids |> List.take 3 |> product)
