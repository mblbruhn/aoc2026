(* Day 2 *)

let real = "inputs/day02.txt"
let example = "inputs/day02-example.txt"
let beacons = "roygbv"
let translate = String.index beacons
let dist a b = if a < b then b - a else b + 6 - a

let shared puzzle =
  In_channel.with_open_text puzzle In_channel.input_line |> Option.get

let part1 puzzle =
  shared puzzle
  |> String.fold_left
       (fun (acc, curr) nxt ->
         let nxt = translate nxt in
         (acc + dist curr nxt, nxt))
       (0, translate 'r')
  |> fst

let part2 puzzle =
  let p = shared puzzle in
  let end_value =
    String.fold_left
      (fun curr_min c -> min curr_min (dist 0 (translate c)))
      max_int p
  in
  p |> String.length |> fun l -> ((l - 1) * 6) + end_value

let () = Printf.printf "Part1: %d\n" (part1 real)
let () = Printf.printf "Part2: %d\n" (part2 real)
