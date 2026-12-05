let read_program filename =
  In_channel.with_open_text filename In_channel.input_line
  |> Option.value ~default:""

let color = function
  | 'r' -> 1
  | 'o' -> 2
  | 'y' -> 3
  | 'g' -> 4
  | 'b' -> 5
  | 'v' -> 6
  | _ -> 1

let move curr next = if next > curr then next - curr else next - curr + 6

let distance instructions =
  String.fold_left
    (fun (sum, prev) x ->
      let next = color x in
      (sum + move prev next, next))
    (0, color 'r')
    instructions
  |> fst

let () =
  assert (distance "obbvb" = 16);
  assert (distance "roygbv" = 11);
  assert (distance "vbgyor" = 30);
  assert (distance "vvvvvv" = 35)

let () = read_program "input.txt" |> distance |> Printf.printf "Distance: %d\n"
