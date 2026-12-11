type base =
  | Add of int
  | Sub of int
[@@deriving sexp_of]

type cond =
  | Lt of int
  | Gt of int
[@@deriving sexp_of]

type instr =
  { base : base
  ; cond : cond option
  }
[@@deriving sexp_of]

type t = instr list [@@deriving sexp_of]

let some p =
  let open Angstrom in
  option
    None
    (let+ p in
     Some p)
;;

let parse =
  let open Parsing_util in
  parse_lines_using
    (let open Angstrom in
     let base =
       choice
         [ (let+ n = string "acc + " *> signed_number in
            Add n)
         ; (let+ n = signed_number <* string " - acc" in
            Sub n)
         ]
     in
     let cond =
       some
         (let+ lt = string " if acc " *> enum [ "<", true; ">", false ]
          and+ n = string " " *> signed_number in
          if lt then Lt n else Gt n)
     in
     string "acc = "
     *>
     let+ base
     and+ cond in
     { base; cond })
;;

let sample =
  String.concat_lines
    [ "acc = acc + 48 if acc < 460"
    ; "acc = 1538 - acc"
    ; "acc = 2109 - acc if acc > 1055"
    ; "acc = acc + 513"
    ; "acc = acc + -8 if acc > 1554"
    ; "acc = 3937 - acc"
    ; "acc = 4773 - acc if acc > 2385"
    ; "acc = acc + 1 if acc > 2380"
    ; "acc = 4765 - acc if acc < 2382"
    ; "acc = acc + -1 if acc < 2384"
    ; "acc = 4769 - acc if acc < 2385"
    ; "acc = acc + -359"
    ]
;;

let eval_cond a = function
  | None -> true
  | Some (Gt b) -> a > b
  | Some (Lt b) -> a < b
;;

let eval_base a = function
  | Add b -> a + b
  | Sub b -> b - a
;;

let eval_step acc { base; cond } =
  match eval_cond acc cond with
  | false -> acc
  | true -> eval_base acc base
;;

let eval t ~init = List.fold t ~init ~f:(fun acc instr -> eval_step acc instr)
let f1 s = parse s |> eval ~init:2026

let%expect_test "f1" =
  f1 sample |> printf "%d";
  [%expect {| 3545 |}]
;;

let f2 _ = 0
let run () = Run.run ~f1 ~f2 Day11_input.data
