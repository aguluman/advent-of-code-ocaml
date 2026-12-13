(** Day [[DAY]]: [Problem Title]
    
    See details at:
    {{:https://adventofcode.com/[YEAR]/day/[[DAY]]} Advent of Code [YEAR], Day [[DAY]]} *)

let parse input =
  input |> String.split_on_char '\n'
  |> List.filter (fun line -> String.trim line <> "")

let part1 input =
  let _ = parse input in
  0

let part2 input =
  let _ = parse input in
  0L
