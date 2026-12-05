open OUnit2
open Day02

(** Helper function to create test cases for part1 *)
let make_part1_test name expected_output input =
  name >:: fun _ ->
  assert_equal expected_output (part1 input) ~printer:string_of_int

(** Helper function to create test cases for part2 *)
let make_part2_test name expected_output input =
  name >:: fun _ ->
  assert_equal expected_output (part2 input) ~printer:Int64.to_string

(** Every example from the challenge, including the wrap-around and same-colour
    cases. *)
let examples = [ ("obbvb", 16); ("roygbv", 11); ("vbgyor", 30); ("vvvvvv", 35) ]

(** Part 1 test cases *)
let part1_tests =
  List.map
    (fun (program, distance) ->
      make_part1_test ("example_" ^ program) distance program)
    examples

(** Part 2 test cases: each program rearranged for maximum distance. *)
let part2_examples =
  [
    ("rybryb", 32L);
    ("vrvbvg", 33L);
    ("groovyyoyo", 55L);
    ("roygbvroygbvroygbv", 103L);
  ]

(** Part 2 test cases *)
let part2_tests =
  List.map
    (fun (program, distance) ->
      make_part2_test ("rearranged_" ^ program) distance program)
    part2_examples

(** Complete test suite *)
let suite =
  "Day02 Test Suite"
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
