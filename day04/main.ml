let read_barcodes filename =
  In_channel.with_open_text filename In_channel.input_lines

let sum = List.fold_left ( + ) 0
let find_fewest_instructions barcode = String.iter (fun c -> ()) barcode

let () =
  let barcodes = read_barcodes "example.txt" in
  List.iter find_fewest_instructions barcodes
