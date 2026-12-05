open OUnit2
open Day03

(** Helper function to create test cases for part1 *)
let make_part1_test name expected_output input =
  name >:: fun _ ->
  assert_equal expected_output (part1 input) ~printer:string_of_int

(** Helper function to create test cases for part2 *)
let make_part2_test name expected_output input =
  name >:: fun _ ->
  assert_equal expected_output (part2 input) ~printer:Int64.to_string

(** All maps from the challenge, with the number of squares each contains. *)
let examples =
  [
    ("one_square_a", 1, {|#...#
.....
.....
.....
#...#|});
    ("one_square_b", 1, {|.#..#
.....
.....
.#..#
.....|});
    ("one_square_c", 1, {|.....
.....
.##..
.##..
.....|});
    ("one_square_d", 1, {|#.###
.##.#
##.##
.#.#.
.##.#|});
    ("two_squares_a", 2, {|#..#
.##.
.##.
#..#|});
    ("two_squares_b", 2, {|#...#
.....
..#.#
.....
#.#.#|});
    ( "two_squares_c",
      2,
      {|#...#..
.......
..#...#
.......
#...#..
.......
..#...#|} );
    ("two_squares_d", 2, {|.##..
.##.#
.....
#.##.
..##.|});
    ("five_squares", 5, {|#.#.#
.....
#.#.#
.....
#.#.#|});
    ("thirty_squares", 30, {|#####
#####
#####
#####
#####|});
  ]

(** Part 1 test cases *)
let part1_tests =
  List.map
    (fun (name, expected, grid) -> make_part1_test name expected grid)
    examples

(** Maps from the challenge where squares may be rotated. *)
let rotated_examples =
  [
    ("rotated_one_a", 1L, {|#...#
.....
.....
.....
#...#|});
    ("rotated_one_b", 1L, {|.#...
....#
.....
#....
...#.|});
    ("rotated_one_c", 1L, {|..#..
.....
#...#
.....
..#..|});
    ( "rotated_one_d",
      1L,
      {|....#..
.......
#......
.......
......#
.......
..#....|} );
    ( "rotated_six_a",
      6L,
      {|#..#..#
.......
.......
#..#..#
.......
.......
#..#..#|} );
    ( "rotated_six_b",
      6L,
      {|..#....
....#..
.#....#
...#...
#....#.
..#....
....#..|} );
    ("rotated_five", 5L, {|#.###
.##.#
##.##
.#.#.
.##.#|});
    ( "rotated_full_7",
      196L,
      {|#######
#######
#######
#######
#######
#######
#######|} );
  ]

(** Part 2 test cases *)
let part2_tests =
  List.map
    (fun (name, expected, grid) -> make_part2_test name expected grid)
    rotated_examples

(** Complete test suite *)
let suite =
  "Day03 Test Suite"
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
        input |> part2 |> Printf.printf "Part 2: %Ld\n%!";

        Unix.gettimeofday () -. timer_start
        |> Printf.printf "Elapsed time: %.4f seconds\n%!")
  with
  | Failure msg -> Printf.printf "Error: %s\n%!" msg
  | e -> Printf.printf "Unexpected error: %s\n%!" (Printexc.to_string e)
