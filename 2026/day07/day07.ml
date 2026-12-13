(** Day 07: Lava Flows

    See details at:
    {{:https://adventofcode.com/2026/day/7} Advent of Code 2026, Day 07} *)

type clue =
  | At of string * int * int
  | Offset of string * int * int * string
  | Between of string * string * string

let split_ws line =
  String.split_on_char ' ' line |> List.filter (fun word -> word <> "")

let pair text =
  match String.split_on_char ',' text with
  | [ left; right ] -> (int_of_string left, int_of_string right)
  | _ -> failwith ("bad point: " ^ text)

let parse_clue line =
  match split_ws line with
  | [ name; "is"; "at"; point ] ->
      let x, y = pair point in
      At (name, x, y)
  | [ name; "is"; offset; "from"; source ] ->
      let dx, dy = pair offset in
      Offset (name, dx, dy, source)
  | [ name; "is"; "between"; first; "and"; second ] ->
      Between (name, first, second)
  | _ -> failwith ("bad clue: " ^ line)

let parse input =
  input |> String.split_on_char '\n' |> List.map String.trim
  |> List.filter (fun line -> line <> "")
  |> List.map parse_clue

type equation = {
  terms : (string * int64) list;
  constant : int64;
}

let empty = { terms = []; constant = 0L }

let rec add_term terms name value =
  match terms with
  | [] -> if value = 0L then [] else [ (name, value) ]
  | (other, old) :: rest when other = name ->
      let total = Int64.add old value in
      if total = 0L then rest else (other, total) :: rest
  | term :: rest -> term :: add_term rest name value

let of_terms constant pairs =
  List.fold_left
    (fun equation (name, value) ->
      { equation with terms = add_term equation.terms name value })
    { empty with constant } pairs

let rec coeff terms name =
  match terms with
  | [] -> 0L
  | (other, value) :: rest -> if other = name then value else coeff rest name

let rec gcd left right =
  if right = 0L then if left < 0L then Int64.neg left else left
  else gcd right (Int64.rem left right)

let simplify equation =
  let divisor =
    List.fold_left
      (fun divisor (_, value) -> gcd divisor value)
      (gcd 0L equation.constant) equation.terms
  in
  if divisor <= 1L then equation
  else
    {
      terms =
        List.map
          (fun (name, value) -> (name, Int64.div value divisor))
          equation.terms;
      constant = Int64.div equation.constant divisor;
    }

let eliminate variable equation pivot =
  let mine = coeff equation.terms variable in
  let theirs = coeff pivot.terms variable in
  if mine = 0L || theirs = 0L then failwith "missing pivot";
  let keys =
    List.fold_left
      (fun keys (name, _) -> if List.mem name keys then keys else name :: keys)
      []
      (equation.terms @ pivot.terms)
  in
  let terms =
    List.fold_left
      (fun terms name ->
        let value =
          Int64.sub
            (Int64.mul (coeff equation.terms name) theirs)
            (Int64.mul (coeff pivot.terms name) mine)
        in
        add_term terms name value)
      [] keys
  in
  let constant =
    Int64.sub
      (Int64.mul equation.constant theirs)
      (Int64.mul pivot.constant mine)
  in
  simplify { terms; constant }

let order target left right =
  compare (left = target, left) (right = target, right)

let min_key compare_keys terms =
  List.fold_left
    (fun best (name, _) ->
      match best with
      | None -> Some name
      | Some current ->
          if compare_keys name current < 0 then Some name else best)
    None terms

let rec reduce equation pivots compare_keys =
  match min_key compare_keys equation.terms with
  | None -> equation
  | Some lead -> (
      match List.assoc_opt lead pivots with
      | None -> equation
      | Some pivot -> reduce (eliminate lead equation pivot) pivots compare_keys
      )

let solve equations target =
  let compare_keys = order target in
  let pivots =
    List.fold_left
      (fun pivots equation ->
        let reduced = reduce equation pivots compare_keys in
        match min_key compare_keys reduced.terms with
        | None ->
            if reduced.constant <> 0L then failwith "contradictory clues";
            pivots
        | Some lead -> (lead, reduced) :: pivots)
      [] equations
  in
  let equation =
    match List.assoc_opt target pivots with
    | Some equation -> equation
    | None -> failwith ("undetermined: " ^ target)
  in
  let coefficient = coeff equation.terms target in
  if Int64.rem equation.constant coefficient <> 0L then
    failwith ("not integral: " ^ target);
  Int64.to_int (Int64.div equation.constant coefficient)

let equations axis clues =
  List.map
    (function
      | At (name, x, y) -> of_terms (Int64.of_int (axis x y)) [ (name, 1L) ]
      | Offset (name, dx, dy, source) ->
          of_terms (Int64.of_int (axis dx dy)) [ (name, 1L); (source, -1L) ]
      | Between (name, first, second) ->
          of_terms 0L [ (name, 2L); (first, -1L); (second, -1L) ])
    clues

let locate clues target =
  let x = solve (equations (fun x _ -> x) clues) target in
  let y = solve (equations (fun _ y -> y) clues) target in
  (x, y)

let part1 input = locate (parse input) "SHOVEL"
let part2 input = locate (parse input) "X"
