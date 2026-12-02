open! Core

let seq_of_ic (ic : In_channel.t) : int Sequence.t =
  Sequence.unfold ~init:() ~f:(fun () ->
      In_channel.input_line ic
      |> Option.bind ~f:(Fn.compose Int.of_string_opt String.strip)
      |> Option.map ~f:(fun x -> (x, ())))

let freq (seq : int Sequence.t) : (int * int) list =
  let tbl = Hashtbl.create (module Int) in
  Sequence.iter seq ~f:(Hashtbl.incr tbl);
  Hashtbl.to_alist tbl

let take_n (seq : int Sequence.t) ~(n : int) ~compare : (int * int) list =
  let sorted = freq seq |> List.sort ~compare in
  List.take sorted n

let top_n (seq : int Sequence.t) ~(n : int) : (int * int) list =
  take_n seq ~n
    ~compare:(Comparable.lift Int.compare ~f:snd |> Comparable.reverse)

let bot_n (seq : int Sequence.t) ~(n : int) : (int * int) list =
  take_n seq ~n ~compare:(Comparable.lift Int.compare ~f:snd)

let part1 ic =
  seq_of_ic ic
  |> top_n ~n:3
  |> List.map ~f:fst
  |> List.reduce_exn ~f:( * )
  |> Int.to_string

let part2 ic =
  seq_of_ic ic
  |> bot_n ~n:3
  |> List.map ~f:fst
  |> List.reduce_exn ~f:( * )
  |> Int.to_string

let () =
  let solve =
    match Sys.get_argv () with
    | [| _; "1" |] -> part1
    | [| _; "2" |] -> part2
    | _ -> failwith "usage: sol <1|2> < input"
  in
  print_endline (solve In_channel.stdin)
