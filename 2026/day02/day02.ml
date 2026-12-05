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

(** Every colour, in track order. *)
let all = [ Red; Orange; Yellow; Green; Blue; Violet ]

(** [count program] is a histogram of how many times each colour occurs, with
    slot [index c] holding the count for [c]. *)
let count program =
  let counts = Array.make 6 0 in
  List.iter (fun c -> counts.(index c) <- counts.(index c) + 1) program;
  counts

(** [farthest counts here] is the remaining colour that moves furthest from
    [here].

    The maximum is unique: the colour [here] itself moves 6, while the other
    five colours move 1, 2, 3, 4, and 5 respectively. So there is no tie to
    break.

    @raise Failure if no instruction remains. *)
let farthest counts here =
  match List.filter (fun c -> counts.(index c) > 0) all with
  | [] -> failwith "no instructions left"
  | first :: rest ->
      List.fold_left
        (fun best c ->
          if distance ~from:here c > distance ~from:here best then c else best)
        first rest

(** [rearrange program] is the total distance travelled when the robot always
    takes, from those instructions not yet used, the colour that moves it
    furthest. The histogram is local to this call, so the greedy walk is the
    only state that matters. *)
let rearrange program =
  let counts = count program in
  let rec go here remaining total =
    if remaining = 0 then total
    else
      let next = farthest counts here in
      let i = index next in
      counts.(i) <- counts.(i) - 1;
      go next (remaining - 1) (total + distance ~from:here next)
  in
  go Red (List.length program) 0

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
