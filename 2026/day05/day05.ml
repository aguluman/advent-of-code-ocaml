(** Day 05: Rhythmic Factory

    Work out which microwave values are reachable from zero with a limited
    number of button presses.

    {2 Problem Summary:}
    - {b Part 1:} Sum every value reachable in at most three presses.
    - {b Part 2:} Sum every value reachable at all, with a four-digit screen
      that ignores presses which would overflow.

    See details at:
    {{:https://adventofcode.com/2026/day/5} Advent of Code 2026, Day 05} *)

module IntSet = Set.Make (Int)

(** One microwave button. Numeric arguments are kept as strings where the button
    is textual, so replacement patterns are not silently reinterpreted as
    numbers. *)
type button =
  | Append of string
  | Multiply of int
  | Divide of int
  | Replace of string * string
  | Octal
  | Backspace

(** [int_of_token token] parses a numeric button argument.

    @raise Failure if [token] is not an integer. *)
let int_of_token token =
  match int_of_string_opt token with
  | Some number -> number
  | None -> failwith (Printf.sprintf "invalid button number: %S" token)

(** [parse_button token] turns one bracketed button such as ["[7]"] or
    ["[1->9]"] into a [button].

    @raise Failure if [token] is malformed or names an unknown button. *)
let parse_button token =
  let length = String.length token in
  if length < 2 || token.[0] <> '[' || token.[length - 1] <> ']' then
    failwith (Printf.sprintf "malformed button: %S" token);
  let inner = String.sub token 1 (length - 2) in
  match inner with
  | "oct" -> Octal
  | "bksp" -> Backspace
  | _ -> (
      let inner_length = String.length inner in
      if inner_length > 0 && inner.[0] = '*' then
        Multiply (int_of_token (String.sub inner 1 (inner_length - 1)))
      else if inner_length > 0 && inner.[0] = '/' then
        Divide (int_of_token (String.sub inner 1 (inner_length - 1)))
      else
        match String.index_opt inner '>' with
        | Some arrow when arrow > 0 && inner.[arrow - 1] = '-' ->
            let left = String.sub inner 0 (arrow - 1) in
            let right =
              String.sub inner (arrow + 1) (inner_length - arrow - 1)
            in
            ignore (int_of_token left);
            ignore (int_of_token right);
            Replace (left, right)
        | _ ->
            ignore (int_of_token inner);
            Append inner)

(** [parse input] returns the microwave's buttons.

    @raise Failure if a token is not a valid button. *)
let parse input =
  input |> String.split_on_char ' ' |> List.map String.trim
  |> List.filter (fun token -> token <> "")
  |> List.map parse_button

(** [replace_all ~pattern ~replacement text] replaces every non-overlapping
    occurrence of [pattern] in [text]. *)
let replace_all ~pattern ~replacement text =
  let pattern_length = String.length pattern in
  if pattern_length = 0 then text
  else
    let text_length = String.length text in
    let buffer = Buffer.create text_length in
    let rec loop position =
      if position >= text_length then ()
      else if
        position + pattern_length <= text_length
        && String.sub text position pattern_length = pattern
      then (
        Buffer.add_string buffer replacement;
        loop (position + pattern_length))
      else (
        Buffer.add_char buffer text.[position];
        loop (position + 1))
    in
    loop 0;
    Buffer.contents buffer

(** [press value button] is the value shown after pressing [button]. *)
let press value = function
  | Append digits ->
      if value = 0 then int_of_token digits
      else int_of_token (string_of_int value ^ digits)
  | Multiply factor -> value * factor
  | Divide divisor -> value / divisor
  | Replace (pattern, replacement) ->
      int_of_token (replace_all ~pattern ~replacement (string_of_int value))
  | Octal -> int_of_token (Printf.sprintf "%o" value)
  | Backspace -> value / 10

(** [reachable ~presses buttons] is the set of values obtainable with at most
    [presses] presses, including the starting value [0]. *)
let reachable ~presses buttons =
  let step frontier =
    IntSet.fold
      (fun value reached ->
        List.fold_left
          (fun reached button -> IntSet.add (press value button) reached)
          reached buttons)
      frontier IntSet.empty
  in
  let rec go remaining seen frontier =
    if remaining = 0 then seen
    else
      let next = step frontier in
      go (remaining - 1) (IntSet.union seen next) next
  in
  go presses (IntSet.singleton 0) (IntSet.singleton 0)

(** The largest value the part 2 screen can show. *)
let maximum_display = 9999

(** [press_within_limit value button] presses [button], except that a press
    whose result would need more than four digits does nothing. *)
let press_within_limit value button =
  let next = press value button in
  if next > maximum_display then value else next

(** [reachable_all buttons] is the set of every value reachable with any number
    of presses. The screen limit makes the state space finite, so the frontier
    eventually empties. *)
let reachable_all buttons =
  let step frontier =
    IntSet.fold
      (fun value reached ->
        List.fold_left
          (fun reached button ->
            IntSet.add (press_within_limit value button) reached)
          reached buttons)
      frontier IntSet.empty
  in
  let rec go seen frontier =
    let next = IntSet.diff (step frontier) seen in
    if IntSet.is_empty next then seen else go (IntSet.union seen next) next
  in
  go (IntSet.singleton 0) (IntSet.singleton 0)

(** [part1 input] sums every value reachable in at most three presses.

    @param input Raw button list from the puzzle
    @return Sum of the distinct reachable values *)
let part1 input =
  let values = reachable ~presses:3 (parse input) in
  IntSet.fold (fun value total -> value + total) values 0

(** [part2 input] sums every value reachable with any number of presses.

    @param input Raw button list from the puzzle
    @return Sum of the distinct reachable values *)
let part2 input =
  let values = reachable_all (parse input) in
  Int64.of_int (IntSet.fold (fun value total -> value + total) values 0)
