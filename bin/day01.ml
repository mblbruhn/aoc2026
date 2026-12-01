(* Day 1 of AoC 2026*)

let real_input = "inputs/day01.txt"
let test_input = "inputs/day01-example.txt"

let shared puzzle =
  let ids =
    In_channel.with_open_text puzzle In_channel.input_lines
    |> List.map int_of_string
  in
  let counts = Array.make (List.fold_left max 0 ids + 1) 0 in
  List.iter (fun x -> counts.(x) <- counts.(x) + 1) ids;
  counts
  |> Array.mapi (fun idx count -> (idx, count))
  |> Array.to_list
  |> List.sort (fun x y -> compare (snd y) (snd x))

let part1 puzzle =
  shared puzzle |> List.take 3 |> List.map fst |> List.fold_left ( * ) 1

let part2 puzzle =
  shared puzzle
  |> List.take_while (fun (_, count) -> count > 0)
  |> List.rev |> List.take 3 |> List.map fst |> List.fold_left ( * ) 1

let solution_part1 = part1 real_input
let solution_part2 = part2 real_input

let () =
  print_endline
    ("Solution part 1: "
    ^ string_of_int solution_part1
    ^ "\nSolution part 2: "
    ^ string_of_int solution_part2)
