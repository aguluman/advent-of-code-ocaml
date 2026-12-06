(** Day 06: Obscured Airfield

    Rebuild a square grid of lights from its wire list and find the light in the
    middle.

    {2 Problem Summary:}
    - {b Part 1:} The manual lists every undirected wire between orthogonally
      adjacent lights. Find the ID of the unique centre light.
    - {b Part 2:} Rotate or reflect the grid so lights 1, 2 and 3 land on their
      given coordinates, then find light 2026.

    See details at:
    {{:https://adventofcode.com/2026/day/6} Advent of Code 2026, Day 06} *)

module IntSet = Set.Make (Int)
module IntMap = Map.Make (Int)

(** [int_of_field field] parses a light ID.

    @raise Failure if [field] is not an integer. *)
let int_of_field field =
  match int_of_string_opt field with
  | Some value -> value
  | None -> failwith (Printf.sprintf "invalid light ID: %S" field)

(** [neighbours graph light] is the set of lights wired directly to [light]. *)
let neighbours graph light =
  Option.value ~default:IntSet.empty (IntMap.find_opt light graph)

(** [add_vertex graph light] makes sure [light] is a key, even when it has no
    wires of its own. *)
let add_vertex graph light =
  if IntMap.mem light graph then graph else IntMap.add light IntSet.empty graph

(** [add_edge graph left right] records the undirected wire [left]--[right].
    Both endpoints become keys, so a light that only appears on the right of a
    line is still part of the graph. *)
let add_edge graph left right =
  if left = right then graph
  else
    let connect graph vertex neighbour =
      IntMap.add vertex (IntSet.add neighbour (neighbours graph vertex)) graph
    in
    connect (connect graph left right) right left

(** [parse_line graph line] adds one manual line to [graph]. A line with no dash
    names a light with no wires.

    @raise Failure if an ID is not an integer *)
let parse_line graph line =
  match String.index_opt line '-' with
  | None -> add_vertex graph (int_of_field (String.trim line))
  | Some dash ->
      let light = int_of_field (String.sub line 0 dash |> String.trim) in
      let rest = String.sub line (dash + 1) (String.length line - dash - 1) in
      let graph = add_vertex graph light in
      rest |> String.split_on_char ',' |> List.map String.trim
      |> List.filter (fun field -> field <> "")
      |> List.fold_left
           (fun graph field -> add_edge graph light (int_of_field field))
           graph

(** Helper function to parse input string into a structured data format

    @param input Raw input string from the puzzle
    @return the undirected wire graph described by [input]. *)
let parse input =
  input |> String.split_on_char '\n' |> List.map String.trim
  |> List.filter (fun line -> line <> "")
  |> List.fold_left parse_line IntMap.empty

(** [distance graph start] maps every light to its graph distance from [start].
    The grid is connected, so every light appears in the result. *)
let distance graph start =
  let rec expand distance frontier seen =
    if IntSet.is_empty frontier then seen
    else
      let next =
        IntSet.fold
          (fun light acc ->
            IntSet.fold
              (fun neighbour acc ->
                if IntMap.mem neighbour seen then acc
                else IntSet.add neighbour acc)
              (neighbours graph light) acc)
          frontier IntSet.empty
      in
      let seen =
        IntSet.fold (fun light seen -> IntMap.add light distance seen) next seen
      in
      expand (distance + 1) next seen
  in
  expand 1 (IntSet.singleton start) (IntMap.singleton start 0)

(** [corner graph] returns the lights that have exactly two wires. In a square
    grid with side length at least three, those are exactly the four corner
    lights: interior lights have four wires and non-corner edge lights have
    three. *)
let corners graph =
  IntMap.fold
    (fun light adjacent acc ->
      if IntSet.cardinal adjacent = 2 then light :: acc else acc)
    graph []

(** [centre graph] is the ID of the light in the middle of the square grid.

    Pick a corner [a] and the nearest other corner [b]; both are an adjacent
    corner of the grid. For a grid of side [n], [a] and [b] are [n - 1] apart,
    and the unique light at the distance [n - 1] from both is the centre.

    @raise Failure if the graph is not a square grid with a unique centre. *)
let centre graph =
  match IntMap.cardinal graph with
  | 0 -> failwith "empty manual"
  | 1 -> fst (IntMap.choose graph)
  | _ -> (
      let corner =
        match corners graph with
        | corner :: _ -> corner
        | [] -> failwith "no corner light: not a square grid"
      in
      let from_corner = distance graph corner in
      let nearest_other_corner =
        IntMap.fold
          (fun light adjacent best ->
            if light = corner || IntSet.cardinal adjacent <> 2 then best
            else
              match (IntMap.find_opt light from_corner, best) with
              | None, _ -> best
              | Some distance, None -> Some (light, distance)
              | Some distance, Some (_, closest) ->
                  if distance < closest then Some (light, distance) else best)
          graph None
      in
      match nearest_other_corner with
      | None -> failwith "the grid has no second corner"
      | Some (other, side) -> (
          let from_other = distance graph other in
          let centres =
            IntMap.fold
              (fun light distance acc ->
                if
                  distance = side
                  && IntMap.find_opt light from_other = Some side
                then light :: acc
                else acc)
              from_corner []
          in
          match centres with
          | [ middle ] -> middle
          | [] -> failwith "no single cantre light"
          | _ -> failwith "more than one centre light"))

(** [frame graph] returns a corner [c], the two corners [p] and [q] adjacent to
    it, and the side length minus one. *)
let frame graph =
  match corners graph with
  | [] -> failwith "no corner light: not a square grid"
  | c :: _ -> (
      let from_c = distance graph c in
      let farthest =
        List.fold_left
          (fun best light ->
            match best with
            | None -> Some light
            | Some current -> (
                match
                  (IntMap.find_opt light from_c, IntMap.find_opt current from_c)
                with
                | Some distance, Some best_distance
                  when distance > best_distance -> Some light
                | _ -> best))
          None (corners graph)
      in
      let opposite =
        match farthest with
        | Some light -> light
        | None -> failwith "the grid has no opposite corner"
      in
      let side =
        match IntMap.find_opt opposite from_c with
        | Some distance when distance mod 2 = 0 -> distance / 2
        | _ -> failwith "the grid is not square"
      in
      let adjacent =
        List.filter
          (fun light ->
            light <> c && light <> opposite
            && IntMap.find_opt light from_c = Some side)
          (corners graph)
      in
      match adjacent with
      | [ p; q ] -> (c, p, q, side)
      | _ -> failwith "the grid does not have two adjacent corners")

(** [coordinates graph] places every light on integer grid coordinates. The
    result is correct up to one of the eight rotations or reflections of the
    square. *)
let coordinates graph =
  let c, p, q, side = frame graph in
  let from_c = distance graph c in
  let from_p = distance graph p in
  let from_q = distance graph q in
  IntMap.mapi
    (fun light _ ->
      let dc = IntMap.find light from_c in
      let dp = IntMap.find light from_p in
      let dq = IntMap.find light from_q in
      ((dc - dp + side) / 2, (dc - dq + side) / 2))
    graph

(** The eight rotations and reflections of the square grid. *)
let symmetries =
  [
    (fun (x, y) -> (x, y));
    (fun (x, y) -> (-x, y));
    (fun (x, y) -> (x, -y));
    (fun (x, y) -> (-x, -y));
    (fun (x, y) -> (y, x));
    (fun (x, y) -> (-y, x));
    (fun (x, y) -> (y, -x));
    (fun (x, y) -> (-y, -x));
  ]

(** [orient ~anchors ~target coordinates] applies the unique rotation or
    reflection that places each anchor light at its target coordinate, then
    returns the coordinate of [target]. *)
let orient ~anchors ~target coordinates =
  let position light =
    match IntMap.find_opt light coordinates with
    | Some point -> point
    | None -> failwith (Printf.sprintf "missing light ID: %d" light)
  in
  let (first, first_target), (second, second_target), (third, third_target) =
    match anchors with
    | [ first; second; third ] -> (first, second, third)
    | _ -> failwith "expected exactly three anchor lights"
  in
  let first_base = position first
  and second_base = position second
  and third_base = position third in
  let candidates =
    List.filter_map
      (fun transform ->
        let x, y = transform first_base in
        let shift_x = fst first_target - x in
        let shift_y = snd first_target - y in
        let place point =
          let x, y = transform point in
          (x + shift_x, y + shift_y)
        in
        if place second_base = second_target && place third_base = third_target
        then Some place
        else None)
      symmetries
  in
  match candidates with
  | [ place ] -> place (position target)
  | [] -> failwith "the anchors do not determine an orientation"
  | _ -> failwith "more than one orientation fits the anchors"

(** [part1 input] finds the ID of the light in the middle of the grid.

    @param input Raw input string from the puzzle
    @return Solution for part 1 *)
let part1 input = centre (parse input)

(** [part2 input] solves part 2 of the challenge

    @param input Raw input string from the puzzle
    @return Solution for part 2 *)
let part2 input =
  orient
    ~anchors:[ (1, (47, 30)); (2, (29, 59)); (3, (56, 35)) ]
    ~target:2026
    (coordinates (parse input))
