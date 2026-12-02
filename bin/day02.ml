(* Day 2 *)

let real = "inputs/day02.txt"
let example = "inputs/day02-example.txt"
let dist a b = if a < b then b - a else b + 6 - a
let beacons = "roygbv"
let translate c = String.index beacons c

let count c =
  String.fold_left (fun count char -> if char = c then count + 1 else count) 0

let part1 puzzle =
  In_channel.with_open_text puzzle In_channel.input_line
  |> Option.get
  |> String.fold_left
       (fun (acc, curr) nxt ->
         let nxt = translate nxt in
         (acc + dist curr nxt, nxt))
       (0, translate 'r')
  |> fst

let part2 puzzle =
  let p =
    In_channel.with_open_text puzzle In_channel.input_line |> Option.get
  in
  let end_value =
    String.fold_left
      (fun curr_min c -> min curr_min (dist 0 (translate c)))
      max_int p
  in
  p |> String.length |> fun l -> ((l - 1) * 6) + end_value

let () = Printf.printf "Part1: %d\n" (part1 real)
let () = Printf.printf "Part2: %d\n" (part2 real)
