let read_map filename =
  In_channel.with_open_text filename In_channel.input_lines |> Array.of_list

let show grid = Array.iter print_endline grid

let is_tree grid ~row ~col =
  row >= 0
  && row < Array.length grid
  && col >= 0
  && col < String.length grid.(row)
  && grid.(row).[col] = '#'

let count_squares grid =
  let n = ref 0 in
  let find_trees = String.rfind_all ~sub:"#" List.cons in
  Array.iteri
    (fun row line ->
      let rec check = function
        | [] -> ()
        | left :: rest ->
            List.iter
              (fun right ->
                let down = row + (right - left) in
                if
                  is_tree grid ~row:down ~col:left
                  && is_tree grid ~row:down ~col:right
                then incr n)
              rest;
            check rest
      in
      check (find_trees line []))
    grid;
  !n

let () =
  let grid = read_map "input.txt" in
  Printf.printf "Squares: %d\n" (count_squares grid)
