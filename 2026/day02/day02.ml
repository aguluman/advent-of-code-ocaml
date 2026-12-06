(** Day 02: Fulminating Farmland

    A robot follows a program of waypoint colours along a repeating six-colour
    track. Find the total distance travelled.

    {2 Problem Summary:}
    - {b Part 1:} Sum the distances for the whole program, starting at red.
    - {b Part 2:} Rearrange the same colours greedily, furthest move first, and
      sum the resulting distances.

    See details at:
    {{:https://adventofcode.com/2026/day/2} Advent of Code 2026, Day 02} *)

(** The six colours of the repeating [r o y g b v] track. *)
type color =
  | Red
  | Orange
  | Yellow
  | Green
  | Blue
  | Violet

(** [color_of_char c] is the waypoint colour named by [c].

    @raise Failure if [c] is not one of [r], [o], [y], [g], [b], [v]. *)
let color_of_char = function
  | 'r' -> Red
  | 'o' -> Orange
  | 'y' -> Yellow
  | 'g' -> Green
  | 'b' -> Blue
  | 'v' -> Violet
  | c -> failwith (Printf.sprintf "invalid waypoint colour: %C" c)

(** [index c] is the position of [c] in one cycle, from red ([0]) to violet
    ([5]). *)
let index = function
  | Red -> 0
  | Orange -> 1
  | Yellow -> 2
  | Green -> 3
  | Blue -> 4
  | Violet -> 5

(** Colours are ordered by their position in the cycle. The map gives a
    persistent histogram, so counting and consuming instructions never mutate
    shared state. *)
module ColorMap = Map.Make (struct
  type t = color

  let compare left right = Int.compare (index left) (index right)
end)

(** [distance ~from target] is the number of waypoints from [from] to the next
    [target] waypoint. It is always between 1 and 6: asking for the colour the
    robot is already on moves a full cycle. *)
let distance ~from target =
  let steps = (index target - index from + 6) mod 6 in
  if steps = 0 then 6 else steps

(** [travel program] is the total distance travelled by a robot that starts on
    red and executes [program]. *)
let travel program =
  List.fold_left
    (fun (here, total) next -> (next, total + distance ~from:here next))
    (Red, 0) program
  |> snd

(** [count program] is a histogram of how many times each colour occurs. Colours
    that never occur have no entry, so they count as zero. *)
let count program =
  List.fold_left
    (fun counts colour ->
      ColorMap.update colour
        (function
          | None -> Some 1
          | Some occurrences -> Some (occurrences + 1))
        counts)
    ColorMap.empty program

(** [farthest counts here] is the remaining colour that moves furthest from
    [here].

    The maximum is unique: the colour [here] itself moves 6, while the other
    five colours move 1, 2, 3, 4, and 5 respectively. So there is no tie to
    break.

    @raise Failure if no instruction remains. *)
let farthest counts here =
  match ColorMap.bindings counts with
  | [] -> failwith "no instructions left"
  | (first, _) :: rest ->
      List.fold_left
        (fun best (colour, _) ->
          if distance ~from:here colour > distance ~from:here best then colour
          else best)
        first rest

(** [use counts colour] removes one [colour] from the histogram. A colour that
    reaches zero disappears, so [ColorMap.bindings] only lists instructions that
    are still available. *)
let use counts colour =
  ColorMap.update colour
    (function
      | Some 1 | None -> None
      | Some occurrences -> Some (occurrences - 1))
    counts

(** [rearrange program] is the total distance travelled when the robot always
    takes, from those instructions not yet used, the colour that moves it
    furthest. *)
let rearrange program =
  let rec go here remaining total counts =
    if remaining = 0 then total
    else
      let next = farthest counts here in
      go next (remaining - 1)
        (total + distance ~from:here next)
        (use counts next)
  in
  go Red (List.length program) 0 (count program)

(** [parse input] returns the program as a list of colours.

    [input] is one line of colour letters. Blank outer whitespace is ignored;
    any other character is rejected rather than skipped, so a typo cannot
    silently change the route.

    @raise Failure
      if [input] contains a character that is not a waypoint colour. *)
let parse input =
  input |> String.trim |> String.to_seq |> List.of_seq |> List.map color_of_char

(** [part1 input] sums the distances for the whole program.

    @param input Raw program from the puzzle
    @return Total distance travelled *)
let part1 input = travel (parse input)

(** [part2 input] rearranges the program to move as far as possible on each
    instruction, then sums those distances.

    @param input Raw program from the puzzle
    @return Total distance travelled by the rearranged program *)
let part2 input = Int64.of_int (rearrange (parse input))
