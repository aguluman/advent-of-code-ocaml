(** Day 01: Dusty Shed

    Find the three container IDs that occur most often in the inventory list.

    {2 Problem Summary:}
    - {b Part 1:} Multiply the three most frequent IDs.
    - {b Part 2:} Multiply the three least frequent IDs.

    See details at:
    {{:https://adventofcode.com/2026/day/1} Advent of Code 2026, Day 01} *)

module IntMap = Map.Make (Int)

(** [parse input] returns the container IDs, one per non-empty line.

    Raises [Failure] when a line is not an integer, so a malformed inventory
    record cannot disappear silently. *)
let parse input =
  input |> String.split_on_char '\n' |> List.map String.trim
  |> List.filter (fun line -> line <> "")
  |> List.map (fun line ->
      match int_of_string_opt line with
      | Some id -> id
      | None -> failwith (Printf.sprintf "invalid container ID: %S" line))

(** [count ids] maps each ID to the number of times it occurs. *)
let count ids =
  List.fold_left
    (fun counts id ->
      let seen =
        match IntMap.find_opt id counts with
        | Some n -> n
        | None -> 0
      in
      IntMap.add id (seen + 1) counts)
    IntMap.empty ids

type extreme =
  | Most_common
  | Least_common

(** [three ~extreme ids] returns the three IDs at one end of the frequency
    ranking.

    @raise Failure
      if there are fewer than three distinct IDs, or if the third and fourth IDs
      are tied. In the tied case the question has no single answer, and choosing
      one silently would be a lie. *)
let three ~extreme ids =
  let ranked =
    IntMap.bindings (count ids)
    |> List.sort (fun (_, a) (_, b) ->
        match extreme with
        | Most_common -> compare b a
        | Least_common -> compare a b)
  in
  match ranked with
  | _ :: _ :: (_, third) :: (_, fourth) :: _ when third = fourth ->
      failwith "ambiguous: tie for third place"
  | (a, _) :: (b, _) :: (c, _) :: _ -> (a, b, c)
  | _ -> failwith "need at least three distinct container IDs"

let top_three ids = three ~extreme:Most_common ids
let bottom_three ids = three ~extreme:Least_common ids

(** [part1 input] multiplies the three most common container IDs.

    @param input Raw input string from the puzzle
    @return Solution for part 1 *)
let part1 input =
  let a, b, c = top_three (parse input) in
  a * b * c

(** [part2 input] solves part 2 of the challenge

    @param input Raw input string from the puzzle
    @return Solution for part 2 *)
let part2 input =
  let a, b, c = bottom_three (parse input) in
  Int64.(mul (mul (of_int a) (of_int b)) (of_int c))
