open! Core

let rep = function
  | 'r' -> 0
  | 'o' -> 1
  | 'y' -> 2
  | 'g' -> 3
  | 'b' -> 4
  | 'v' -> 5
  | c -> failwithf "invalid color: %c" c ()

let hop c t = match (rep t - rep c) % 6 with 0 -> 6 | d -> d

let distance chars =
  List.fold chars ~init:('r', 0) ~f:(fun (c, acc) t -> (t, acc + hop c t))
  |> snd
  |> Int.to_string

let read_chars ic = In_channel.input_line_exn ic |> String.to_list

let part1 ic = read_chars ic |> distance

let part2 ic =
  read_chars ic
  |> List.sort ~compare:(Comparable.lift Int.compare ~f:(fun c -> -rep c % 6))
  |> distance

let () =
  let solve =
    match Sys.get_argv () with
    | [| _; "1" |] -> part1
    | [| _; "2" |] -> part2
    | _ -> failwith "usage: sol <1|2> < input"
  in
  In_channel.stdin |> solve |> print_endline
