open! Core

let is_example = Option.is_some (Sys.getenv "AOC_EXAMPLE")
let part1 (_input : string) : string = failwith "unsolved"
let part2 (_input : string) : string = failwith "unsolved"

let () =
  let solve =
    match Sys.get_argv () with
    | [| _; "1" |] -> part1
    | [| _; "2" |] -> part2
    | _ -> failwith "usage: sol <1|2> < input"
  in
  print_endline (solve (In_channel.input_all In_channel.stdin))
