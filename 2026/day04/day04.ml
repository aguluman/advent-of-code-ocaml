(** Day 04: Perilous Pier

    Find the shortest instruction sequence that can print each damaged barcode.

    {2 Problem Summary:}
    - {b Part 1:} Sum the shortest repeating pattern length for every barcode.
    - {b Part 2:} Join the document into one barcode and find its shortest
      repeating pattern.

    See details at:
    {{:https://adventofcode.com/2026/day/4} Advent of Code 2026, Day 04} *)

(** [parse_barcode line] is the barcode as one slot per position: [None] where
    the colour is illegible, [Some colour] where it is known.

    @raise Failure
      if [line] contains a character that is neither a colour nor [?]. *)
let parse_barcode line =
  line |> String.to_seq |> List.of_seq
  |> List.map (fun c ->
      match c with
      | 'r' | 'o' | 'y' | 'g' | 'b' | 'v' -> Some c
      | '?' -> None
      | c -> failwith (Printf.sprintf "invalid barcode character: %C" c))
  |> Array.of_list

(** [parse input] returns one barcode per non-empty line. *)
let parse input =
  input |> String.split_on_char '\n' |> List.map String.trim
  |> List.filter (fun line -> line <> "")
  |> List.map parse_barcode

(** [document input] joins every line into the single barcode of part 2. *)
let document input =
  input |> String.split_on_char '\n' |> List.map String.trim
  |> List.filter (fun line -> line <> "")
  |> String.concat ""

(** [smallest_period barcode] is the shortest instruction list whose infinite
    repetition matches every known colour in [barcode].

    A period [p] works when all known positions with the same remainder modulo
    [p] agree on their colour. The [reference] argument below carries that
    colour through each residue class, so the check is a single pure pass.
    Period [p = length] always works because every position then has its own
    slot, so the search terminates. *)
let smallest_period barcode =
  let length = Array.length barcode in
  let consistent period =
    Array.init period (fun residue ->
        let rec scan position reference =
          if position >= length then true
          else
            match barcode.(position) with
            | None -> scan (position + period) reference
            | Some colour -> (
                match reference with
                | None -> scan (position + period) (Some colour)
                | Some known ->
                    known = colour && scan (position + period) reference)
        in
        scan residue None)
    |> Array.for_all Fun.id
  in
  let rec search period =
    if period >= length || consistent period then period else search (period + 1)
  in
  search 1

(** [part1 input] sums the shortest instruction counts for every barcode.

    @param input Raw barcode list from the puzzle
    @return Total number of instructions *)
let part1 input =
  parse input |> List.fold_left (fun total b -> total + smallest_period b) 0

(** [part2 input] finds the shortest period of the whole document treated as a
    single barcode.

    @param input Raw multi-line document from the puzzle
    @return Number of instructions *)
let part2 input =
  Int64.of_int (smallest_period (parse_barcode (document input)))
