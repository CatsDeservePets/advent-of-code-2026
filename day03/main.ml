let read_map filename =
  In_channel.with_open_text filename In_channel.input_lines |> Array.of_list

let is_tree grid ~row ~col =
  row >= 0
  && row < Array.length grid
  && col >= 0
  && col < String.length grid.(row)
  && grid.(row).[col] = '#'

(* collect tree positions from top to bottom, left to right *)
let find_trees grid =
  grid
  |> Array.mapi (fun row line ->
      String.rfind_all ~sub:"#" (fun col trees -> (row, col) :: trees) line [])
  |> Array.to_list |> List.concat

let count_squares grid =
  let aligned = ref 0 and total = ref 0 in
  let rec check = function
    | [] -> ()
    | (r1, c1) :: rest ->
        List.iter
          (fun (r2, c2) ->
            let dr = r2 - r1 and dc = c2 - c1 in
            if
              (* avoid counting the same square twice *)
              dc > 0
              (* rotate by 90 degrees to find the other two corners *)
              && is_tree grid ~row:(r1 + dc) ~col:(c1 - dr)
              && is_tree grid ~row:(r2 + dc) ~col:(c2 - dr)
            then (
              incr total;
              (* count grid-aligned squares separately *)
              if dr = 0 then incr aligned))
          rest;
        check rest
  in
  check (find_trees grid);
  (!aligned, !total)

let () =
  let part1, part2 = read_map "input.txt" |> count_squares in
  Printf.printf "Part 1: %d\n" part1;
  Printf.printf "Part 2: %d\n" part2
