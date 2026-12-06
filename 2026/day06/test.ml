open OUnit2
open Day06

(** Example input from the challenge *)
let example_input = {|7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3|}

(** Helper function to create test cases for part1 *)
let make_part1_test name expected_output input =
  name >:: fun _ ->
  assert_equal expected_output (part1 input) ~printer:string_of_int

(** Helper function to create test cases for part2 Printer for coordinate
    answers. *)
let point_printer (x, y) = Printf.sprintf "%d,%d" x y

(** [reverse_lines text] keeps the same edges but reverses the line order. *)
let reverse_lines text =
  text |> String.split_on_char '\n' |> List.rev |> String.concat "\n"

(** [manual ids] builds a manual for the square grid [ids]. Every wire is listed
    once, from its upper or left endpoint, and a light may appear on the left of
    several lines. *)
let manual ids =
  let size = Array.length ids in
  let wire left right = Printf.sprintf "%d-%d" left right in
  List.init size (fun row ->
      List.init size (fun column ->
          let here = ids.(row).(column) in
          let right =
            if column + 1 = size then []
            else [ wire here ids.(row).(column + 1) ]
          in
          let down =
            if row + 1 = size then [] else [ wire here ids.(row + 1).(column) ]
          in
          right @ down)
      |> List.concat)
  |> List.concat |> String.concat "\n"

(** A 5x5 grid with non-contiguous IDs; its middle is [122]. *)
let grid_5 =
  Array.init 5 (fun row ->
      Array.init 5 (fun column -> 100 + (row * 10) + column))

(** The same size with the IDs scrambled; its middle is [1009]. *)
let grid_5_scrambled =
  Array.init 5 (fun row ->
      Array.init 5 (fun column -> 1000 + (((row * 5) + column) * 7 mod 25)))

(** Part 1 test cases *)
let part1_tests =
  [
    make_part1_test "example" 6 example_input;
    make_part1_test "example_reversed_lines" 6 (reverse_lines example_input);
    make_part1_test "single_light" 42 "42";
    make_part1_test "generated_5x5" 122 (manual grid_5);
    make_part1_test "generated_5x5_scrambled" 1009 (manual grid_5_scrambled);
  ]

(** Part 2 test cases *)
let part2_tests =
  [
    ( "example_part2" >:: fun _ ->
      assert_equal (12, 22)
        (orient
           ~anchors:[ (1, (11, 20)); (2, (10, 22)); (3, (12, 20)) ]
           ~target:7
           (coordinates (parse example_input)))
        ~printer:point_printer );
  ]

(** Complete test suite *)
let suite =
  "Day06 Test Suite"
  >::: [ "Part 1 Tests" >::: part1_tests; "Part 2 Tests" >::: part2_tests ]

(** Run the tests *)
let () = run_test_tt_main suite

(** Main entry point - reads input, runs both function parts and prints results
    with timing *)
let () =
  try
    let has_input = not (Unix.isatty Unix.stdin) in

    if has_input then
      let input = In_channel.input_all In_channel.stdin |> String.trim in
      if String.length input > 0 then (
        let timer_start = Unix.gettimeofday () in

        input |> part1 |> Printf.printf "Part 1: %d\n%!";
        let x, y = part2 input in
        Printf.printf "Part 2: %d,%d\n%!" x y;

        Unix.gettimeofday () -. timer_start
        |> Printf.printf "Elapsed time: %.4f seconds\n%!")
  with
  | Failure msg -> Printf.printf "Error: %s\n%!" msg
  | e -> Printf.printf "Unexpected error: %s\n%!" (Printexc.to_string e)
