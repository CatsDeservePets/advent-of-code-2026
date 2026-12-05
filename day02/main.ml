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

let () =
  let program = read_program "example.txt" in
  String.iter (fun a -> Printf.printf "%c: %d\n" a (a |> color)) program
