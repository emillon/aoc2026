type instr =
  | Int of int
  | Mul of int
  | Div of int
  | Repl of char * char
  | Oct
  | Bksp
[@@deriving sexp_of]

type t = instr list [@@deriving sexp_of]

let parse =
  let open Parsing_util in
  parse_using
    (let open Angstrom in
     let wrapped x = char '[' *> x <* char ']' in
     let digit = satisfy Char.is_digit in
     sep_by1
       (char ' ')
       (wrapped
          (choice
             [ (let+ a = digit
                and+ _ = string "->"
                and+ b = digit in
                Repl (a, b))
             ; (let+ n = number in
                Int n)
             ; (let+ _ = char '*'
                and+ n = number in
                Mul n)
             ; (let+ _ = char '/'
                and+ n = number in
                Div n)
             ; (let+ _ = string "oct" in
                Oct)
             ; (let+ _ = string "bksp" in
                Bksp)
             ]))
     <* end_of_line)
;;

let sample = "[9] [*9] [/2] [1->9] [oct] [bksp]\n"

let%expect_test "parse" =
  parse sample |> [%sexp_of: t] |> print_s;
  [%expect {| ((Int 9) (Mul 9) (Div 2) (Repl 1 9) Oct Bksp) |}]
;;

let step instr n =
  match instr with
  | Int a -> if n = 0 then a else (10 * n) + a
  | Mul a -> n * a
  | Div a -> n / a
  | Repl (a, b) ->
    n
    |> Int.to_string
    |> String.map ~f:(fun c -> if Char.equal c a then b else c)
    |> Int.of_string
  | Oct -> Stdlib.Format.sprintf "%o" n |> Int.of_string
  | Bksp -> n / 10
;;

let all_possible buttons =
  List.dedup_and_sort
    ~compare:Int.compare
    (let open List.Let_syntax in
     let v0 = 0 in
     let%bind b0 = buttons in
     let v1 = step b0 v0 in
     let%bind b1 = buttons in
     let v2 = step b1 v1 in
     let%map b2 = buttons in
     let v3 = step b2 v2 in
     v3)
;;

let f1 s = parse s |> all_possible |> Algo.sum

let%expect_test "f1" =
  f1 sample |> printf "%d";
  [%expect {| 4268 |}]
;;

let next_set buttons l =
  let open List.Let_syntax in
  let%bind n = l in
  let%bind instr = buttons in
  let r = step instr n in
  let%map () = Algo.guard (r < 10000) in
  r
;;

let f2 s =
  let buttons = parse s in
  let rec go s =
    let next = Set.to_list s |> next_set buttons |> Set.of_list (module Int) in
    if Set.equal s next then s else go next
  in
  Set.singleton (module Int) 0 |> go |> Set.fold ~init:0 ~f:( + )
;;

let%expect_test "f2" =
  f2 sample |> printf "%d";
  [%expect {| 35332647 |}]
;;

let run () = Run.run ~f1 ~f2 Day05_input.data
