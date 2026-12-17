let read_barcodes filename =
  In_channel.with_open_text filename In_channel.input_lines

let sum = List.fold_left ( + ) 0

let does_print barcode n =
  let len = String.length barcode in
  let rec check known i =
    if i >= len then true
    else
      match barcode.[i] with
      | '?' -> check known (i + n)
      | c -> (known = '?' || known = c) && check c (i + n)
  in
  Seq.init n Fun.id |> Seq.for_all (check '?')

let find_fewest_instructions barcode =
  let rec find n = if does_print barcode n then n else find (n + 1) in
  find 1

let () =
  let barcodes = read_barcodes "input.txt" in
  Printf.printf "Part 1: %d\n"
    (barcodes |> List.map find_fewest_instructions |> sum);
  Printf.printf "Part 2: %d\n"
    (barcodes |> String.concat "" |> find_fewest_instructions)
