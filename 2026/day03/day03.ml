(** Day 03: Foggy Forest

    Count grid-aligned squares whose four corners are all trees.

    {2 Problem Summary:}
    - {b Part 1:} Count axis-aligned squares with a tree at each corner.
    - {b Part 2:} Count squares at any rotation with a tree at each corner.

    See details at:
    {{:https://adventofcode.com/2026/day/3} Advent of Code 2026, Day 03} *)

(** A map: [grid.(row).(column)] is [true] exactly where a tree stands. *)
type grid = bool array array

(** [parse input] turns the map into a rectangular boolean grid.

    @raise Failure
      if the map is empty, has a ragged row, or contains a character other than
      [\#] and [.]. *)
let parse input =
  let rows =
    input |> String.split_on_char '\n' |> List.map String.trim
    |> List.filter (fun line -> line <> "")
  in
  match rows with
  | [] -> failwith "empty map"
  | first :: _ ->
      let width = String.length first in
      if width = 0 then failwith "empty map row";
      let parse_row line =
        if String.length line <> width then failwith "ragged map";
        Array.init width (fun column ->
            match line.[column] with
            | '#' -> true
            | '.' -> false
            | c ->
                failwith
                  (Printf.sprintf "invalid map character %C at column %d" c
                     column))
      in
      Array.of_list (List.map parse_row rows)

(** [count_squares grid] counts the axis-aligned squares whose four corners are
    trees. A square of side [s] is determined by its top-left corner, so each
    one is counted exactly once. *)
let count_squares grid =
  let height = Array.length grid in
  let width = if height = 0 then 0 else Array.length grid.(0) in
  let count_from row column =
    let max_side = min (height - 1 - row) (width - 1 - column) in
    let rec sides side total =
      if side > max_side then total
      else
        let complete =
          grid.(row).(column + side)
          && grid.(row + side).(column)
          && grid.(row + side).(column + side)
        in
        sides (side + 1) (if complete then total + 1 else total)
    in
    sides 1 0
  in
  Array.mapi
    (fun row cells ->
      Array.mapi
        (fun column tree -> if tree then count_from row column else 0)
        cells
      |> Array.fold_left ( + ) 0)
    grid
  |> Array.fold_left ( + ) 0

(** [part1 input] counts all corner squares in the map.

    @param input Raw map from the puzzle
    @return Number of squares *)
let part1 input = count_squares (parse input)

(** [tree_points grid] lists the coordinates of every tree in the map. *)
let tree_points grid =
  Array.mapi
    (fun row cells ->
      Array.mapi
        (fun column tree -> if tree then Some (row, column) else None)
        cells)
    grid
  |> Array.to_list
  |> List.concat_map Array.to_list
  |> List.filter_map Fun.id |> Array.of_list

(** [count_rotated grid] counts squares at any rotation whose four corners are
    trees.

    For each ordered pair [A] then [B] of tree corners, let [v = B - A] and
    rotate it a quarter turn counter-clockwise. The other two corners are
    [B + R v] and [A + R v]; if both are trees, they complete a square.

    Every square has four counter-clockwise edges, so it is found exactly four
    times: once from each of those edges. Dividing by four therefore counts each
    square once. *)
let count_rotated grid =
  let height = Array.length grid in
  let width = if height = 0 then 0 else Array.length grid.(0) in
  let points = tree_points grid in
  let in_bounds row column =
    row >= 0 && row < height && column >= 0 && column < width
  in
  let completes (ar, ac) (br, bc) =
    let v_row = br - ar and v_col = bc - ac in
    if v_row = 0 && v_col = 0 then false
    else
      let cr = br - v_col and cc = bc + v_row in
      let dr = ar - v_col and dc = ac + v_row in
      in_bounds cr cc && in_bounds dr dc && grid.(cr).(cc) && grid.(dr).(dc)
  in
  let total =
    Array.fold_left
      (fun total a ->
        Array.fold_left
          (fun total b -> if completes a b then total + 1 else total)
          total points)
      0 points
  in
  if total mod 4 <> 0 then failwith "square count is not divisible by 4";
  total / 4

(** [part2 input] counts all squares regardless of rotation.

    @param input Raw map from the puzzle
    @return Number of squares *)
let part2 input = Int64.of_int (count_rotated (parse input))
