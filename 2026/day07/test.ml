open OUnit2
open Day07

let point_printer (x, y) = Printf.sprintf "%d,%d" x y

let example_input =
  {|A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B|}

let part2_example = example_input ^ "\nX is between A and C"

let make_part1_test name expected_output input =
  name >:: fun _ ->
  assert_equal expected_output (part1 input) ~printer:point_printer

let make_part2_test name expected_output input =
  name >:: fun _ ->
  assert_equal expected_output (part2 input) ~printer:point_printer

let part1_tests = [ make_part1_test "example" (10185, 13797) example_input ]
let part2_tests = [ make_part2_test "example" (10508, 13742) part2_example ]

let suite =
  "Day07 Test Suite"
  >::: [ "Part 1 Tests" >::: part1_tests; "Part 2 Tests" >::: part2_tests ]

let () = run_test_tt_main suite

let () =
  try
    let has_input = not (Unix.isatty Unix.stdin) in

    if has_input then
      let input = In_channel.input_all In_channel.stdin |> String.trim in
      if String.length input > 0 then (
        let timer_start = Unix.gettimeofday () in

        let x, y = part1 input in
        Printf.printf "Part 1: %d,%d\n%!" x y;
        let x, y = part2 input in
        Printf.printf "Part 2: %d,%d\n%!" x y;

        Unix.gettimeofday () -. timer_start
        |> Printf.printf "Elapsed time: %.4f seconds\n%!")
  with
  | Failure msg -> Printf.printf "Error: %s\n%!" msg
  | e -> Printf.printf "Unexpected error: %s\n%!" (Printexc.to_string e)
