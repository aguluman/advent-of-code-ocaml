open OUnit2
open Day04

(** Helper function to create test cases for part1 *)
let make_part1_test name expected_output input =
  name >:: fun _ ->
  assert_equal expected_output (part1 input) ~printer:string_of_int

(** Helper function to create test cases for part2 *)
let make_part2_test name expected_output input =
  name >:: fun _ ->
  assert_equal expected_output (part2 input) ~printer:Int64.to_string

(** Every barcode from the challenge, with its shortest instruction count. *)
let examples =
  [
    ("rgbrgbrgbr", 3);
    ("?rv", 2);
    ("o??v???y", 5);
    ("??bg?v??", 4);
    ("??b?????", 1);
    ("???", 1);
    ("?r?b?", 3);
  ]

(** Part 1 test cases *)
let part1_tests =
  List.map
    (fun (barcode, expected) ->
      make_part1_test ("barcode_" ^ barcode) expected barcode)
    examples
  @ [
      make_part1_test "example_total" 16
        "rgbrgbrgbr\n?rv\no??v???y\n??bg?v??\n??b?????\n???\n";
    ]

(** The multi-line document from the part 2 example. *)
let part2_example =
  {|rro??
?g
?g???
??r?????
??g?
??
yy?v?o
???v
b?g??
?y??v?or
????r?o
??
?????
?r??v?r|}

(** Part 2 test cases *)
let part2_tests = [ make_part2_test "joined_document" 16L part2_example ]

(** Complete test suite *)
let suite =
  "Day04 Test Suite"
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
