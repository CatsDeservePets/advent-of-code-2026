let read_program filename =
  In_channel.with_open_text filename In_channel.input_line
  |> Option.value ~default:""

let color a =
  match a with
  | 'r' -> 1
  | 'o' -> 2
  | 'y' -> 3
  | 'g' -> 4
  | 'b' -> 5
  | 'v' -> 6
  | _ -> 1

let move curr next = if next > curr then next - curr else next - curr + 6

let move_and_print curr next =
  Printf.printf "curr: %d next: %d -> %d\n" curr next (move curr next)

let distance =
  String.fold_left
    (fun (sum, prev) x ->
      let next = color x in
      (sum + move prev next, next))
    (0, color 'r')

let () =
  let program = read_program "input.txt" in
  String.iter (fun a -> Printf.printf "%c: %d\n" a (a |> color)) program;

  move_and_print 2 5;
  move_and_print 5 2;
  move_and_print 5 5;

  Printf.printf "Distance: %d" (fst (distance program))
