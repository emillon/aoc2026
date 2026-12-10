type t =
  { paths : Set.M(Vec).t
  ; robots : Set.M(Vec).t
  ; shelters : Set.M(Vec).t
  }
[@@deriving sexp_of]

let add_path t ~pos = { t with paths = Set.add t.paths pos }

let parse_region =
  let empty_set = Set.empty (module Vec) in
  let empty = { paths = empty_set; robots = empty_set; shelters = empty_set } in
  Vec.parse_2d ~init:empty ~f:(fun pos acc c ->
    match c with
    | '#' -> acc
    | '.' -> add_path acc ~pos
    | '@' -> { acc with robots = Set.add acc.robots pos }
    | 'S' -> { acc with shelters = Set.add acc.shelters pos } |> add_path ~pos
    | c -> raise_s [%message "parse" (c : char)])
;;

let split_regions s =
  let add l rs = (List.rev l |> String.concat_lines) :: rs in
  let last_reg, regs =
    List.fold (String.split_lines s) ~init:([], []) ~f:(fun (cur_reg, full_regs) line ->
      match line with
      | "" -> [], add cur_reg full_regs
      | line -> line :: cur_reg, full_regs)
  in
  add last_reg regs |> List.rev
;;

let parse s = split_regions s |> List.map ~f:parse_region

let neighbours t start =
  List.filter_map
    [ 1, 0; -1, 0; 0, 1; 0, -1 ]
    ~f:(fun d ->
      let pos = Vec.add start d in
      Option.some_if (Set.mem t.paths pos) pos)
;;

let robot_path_len t start =
  let exception Found of int in
  let visited = ref (Set.empty (module Vec)) in
  let rec go pos dist =
    if not (Set.mem !visited pos)
    then (
      visited := Set.add !visited pos;
      if Set.mem t.shelters pos then raise (Found dist);
      List.iter (neighbours t pos) ~f:(fun next -> go next (dist + 1)))
  in
  try
    go start 0;
    raise_s [%message "robot_path_len" "no path"]
  with
  | Found n -> n
;;

let f1 s =
  let regions = parse s in
  List.fold regions ~init:1 ~f:(fun acc t ->
    acc * Set.fold t.robots ~init:0 ~f:(fun acc robot -> acc + robot_path_len t robot))
;;

let sample =
  String.concat_lines
    [ "###################"
    ; "#@#...#@....#@....#"
    ; "#.#.#.#.###.#.#####"
    ; "#...#.#.#.#.#.#...#"
    ; "#.#####.#.#.#.#.#.#"
    ; "#....S#...#S#...#S#"
    ; "###################"
    ; ""
    ; "#########################"
    ; "#@..#.#@....#@..#.#@....#"
    ; "#.###.#.#####.#.#.#####.#"
    ; "#.....#.#...#.#.#.#.#...#"
    ; "#####.#.#.###.###.#.#.###"
    ; "#....S#....S#....S#....S#"
    ; "#########################"
    ; ""
    ; "#########################"
    ; "#@..#...#@....#.#@......#"
    ; "#.#.#.#.#.#####.#.#.#####"
    ; "#.#...#.#.#.....#.#.....#"
    ; "#.#######.#.###.#.#####.#"
    ; "#...#...#.#...#.#.#...#.#"
    ; "#.#.#.###.###.#.#.###.#.#"
    ; "#.#....S#.....#S#...#..S#"
    ; "#########################"
    ]
;;

let%expect_test "f1" =
  f1 sample |> printf "%d";
  [%expect {| 48384 |}]
;;

let f2 _ = 0
let run () = Run.run ~f1 ~f2 Day10_input.data
