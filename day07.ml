type eqn =
  | Pos of Vec.t
  | Delta of Vec.t * string
  | Between of string * string
[@@deriving equal, sexp_of]

type t = eqn list Map.M(String).t [@@deriving equal, sexp_of]

let parse s =
  let open Parsing_util in
  parse_lines_using
    (let open Angstrom in
     let id = take_while1 Char.is_uppercase in
     let pos = both (number <* char ',') number in
     let sign = enum [ "+", Fn.id; "-", ( ~- ) ] in
     let delta =
       let+ sx = sign
       and+ x = number
       and+ _ = char ','
       and+ sy = sign
       and+ y = number in
       sx x, sy y
     in
     let eqn =
       choice
         [ (let+ pos = string "at " *> pos in
            Pos pos)
         ; (let+ delta
            and+ _ = string " from "
            and+ id in
            Delta (delta, id))
         ; (let+ a = string "between " *> id
            and+ b = string " and " *> id in
            Between (a, b))
         ]
     in
     let+ id
     and+ _ = string " is "
     and+ eqn in
     id, eqn)
    s
  |> Map.of_alist_multi (module String)
;;

let sample =
  String.concat_lines
    [ "A is at 10606,13707"
    ; "B is +17,-161 from A"
    ; "C is -91,+60 from D"
    ; "E is at 10379,13888"
    ; "G is +0,-0 from H"
    ; "SHOVEL is between F and C"
    ; "F is at 9960,13817"
    ; "D is between E and B"
    ]
;;

let%expect_test "parse" =
  print_s [%message (parse sample : t)];
  [%expect
    {|
    ("parse sample"
     ((A ((Pos (10606 13707)))) (B ((Delta (17 -161) A)))
      (C ((Delta (-91 60) D))) (D ((Between E B))) (E ((Pos (10379 13888))))
      (F ((Pos (9960 13817)))) (G ((Delta (0 0) H))) (SHOVEL ((Between F C)))))
    |}]
;;

let midpoint (x, y) = x / 2, y / 2
let between a b = midpoint (Vec.add a b)

let rec eval t id =
  let eqns = Map.find_exn t id in
  let eqn = List.hd_exn eqns in
  match eqn with
  | Pos p -> p
  | Delta (d, id) ->
    let v = eval t id in
    Vec.add v d
  | Between (a, b) ->
    let va = eval t a in
    let vb = eval t b in
    between va vb
;;

let pos_to_string (x, y) = Printf.sprintf "%d,%d" x y

let f1 s =
  let t = parse s in
  eval t "SHOVEL" |> pos_to_string
;;

let%expect_test "f1" =
  f1 sample |> printf "%s";
  [%expect {| 10185,13797 |}]
;;

let eval2 t id =
  let ctx = Z3.mk_context [] in
  let var name = Z3.Arithmetic.Real.mk_const_s ctx name in
  let int n = Z3.Arithmetic.Real.mk_numeral_i ctx n in
  let pos_vars v =
    let vx = var (v ^ "_x") in
    let vy = var (v ^ "_y") in
    vx, vy
  in
  let ( =: ) a b = Z3.Boolean.mk_eq ctx a b in
  let ( +: ) a b = Z3.Arithmetic.mk_add ctx [ a; b ] in
  let ( /. ) e n = Z3.Arithmetic.mk_div ctx e (int n) in
  let constraints_for_eqn (vx, vy) = function
    | Pos (x, y) -> [ vx =: int x; vy =: int y ]
    | Delta ((dx, dy), a) ->
      let ax, ay = pos_vars a in
      [ vx =: int dx +: ax; vy =: int dy +: ay ]
    | Between (a, b) ->
      let ax, ay = pos_vars a in
      let bx, by = pos_vars b in
      [ vx =: (ax +: bx) /. 2; vy =: (ay +: by) /. 2 ]
  in
  let constraints =
    Map.fold t ~init:[] ~f:(fun ~key ~data:eqns acc ->
      List.fold eqns ~init:acc ~f:(fun acc eqn ->
        let vx, vy = pos_vars key in
        constraints_for_eqn (vx, vy) eqn @ acc))
  in
  let solver = Z3.Solver.mk_solver ctx None in
  Z3.Solver.add solver constraints;
  match Z3.Solver.check solver [] with
  | Z3.Solver.SATISFIABLE ->
    let model = Option.value_exn (Z3.Solver.get_model solver) in
    let value name =
      let expr = Option.value_exn (Z3.Model.eval model (var name) true) in
      Z3.Arithmetic.Integer.numeral_to_string expr |> Int.of_string
    in
    value (id ^ "_x"), value (id ^ "_y")
  | status -> raise_s [%message (Z3.Solver.string_of_status status : string)]
;;

let f2 s =
  let t = parse s in
  eval2 t "X" |> pos_to_string
;;

let run () = Run.run_string ~f1 ~f2 Day07_input.data
