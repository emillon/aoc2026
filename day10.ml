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
    | '@' -> { acc with robots = Set.add acc.robots pos } |> add_path ~pos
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
let all_moves = [ 1, 0; -1, 0; 0, 1; 0, -1 ]

let neighbours t start =
  List.filter_map all_moves ~f:(fun d ->
    let pos = Vec.add start d in
    Option.some_if (Set.mem t.paths pos) pos)
;;

let dist_map t start =
  let queue = Queue.singleton (start, 0) in
  let r = ref (Map.empty (module Vec)) in
  while not (Queue.is_empty queue) do
    let pos, dist = Queue.dequeue_exn queue in
    if not (Map.mem !r pos)
    then (
      r := Map.add_exn !r ~key:pos ~data:dist;
      neighbours t pos
      |> List.map ~f:(fun next_pos -> next_pos, dist + 1)
      |> Queue.enqueue_all queue)
  done;
  !r
;;

let dist_map_multi t s =
  let m =
    Set.fold
      s
      ~init:(Map.empty (module Vec))
      ~f:(fun acc start -> Map.merge_disjoint_exn acc (dist_map t start))
  in
  Staged.stage (fun k -> Map.find_exn m k)
;;

let f1 s =
  let regions = parse s in
  List.map regions ~f:(fun t ->
    let dist = Staged.unstage (dist_map_multi t t.shelters) in
    Set.fold t.robots ~init:0 ~f:(fun acc pos -> acc + dist pos))
  |> Algo.product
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

module Robot_vector = struct
  module T = struct
    type t = Vec.t list [@@deriving compare, sexp_of]
  end

  include T
  include Comparable.Make (T)

  let initial t = Set.to_list t.robots

  let move t l vec =
    List.map l ~f:(fun base ->
      let pos = Vec.add base vec in
      if Set.mem t.paths pos then pos else base)
  ;;
end

module State = struct
  type t =
    { moves : int
    ; heuristic : int
    ; robots : Robot_vector.t
    }

  let a_star_priority t = t.moves + t.heuristic
  let compare = Comparable.lift Int.compare ~f:a_star_priority
end

let broadcast_len t =
  let exception Found of int in
  let dist_from_shelter = Staged.unstage (dist_map_multi t t.shelters) in
  let make_state robots moves =
    let heuristic = List.map robots ~f:dist_from_shelter |> List.reduce_exn ~f:Int.max in
    { State.moves; heuristic; robots }
  in
  let heap = Pairing_heap.create ~cmp:State.compare () in
  let initial = make_state (Robot_vector.initial t) 0 in
  let best = ref (Map.empty (module Robot_vector)) in
  let add x =
    Pairing_heap.add heap x;
    best := Map.set !best ~key:x.robots ~data:x.moves
  in
  add initial;
  try
    while not (Pairing_heap.is_empty heap) do
      let state = Pairing_heap.pop_exn heap in
      if state.moves <= Map.find_exn !best state.robots
      then
        if state.heuristic = 0
        then raise (Found state.moves)
        else
          List.iter all_moves ~f:(fun move ->
            let robots = Robot_vector.move t state.robots move in
            let moves' = state.moves + 1 in
            let state' = make_state robots moves' in
            let is_better =
              match Map.find !best robots with
              | None -> true
              | Some prev -> moves' < prev
            in
            if is_better then add state')
    done;
    raise_s [%message "broadcast_len" "no path"]
  with
  | Found n -> n
;;

let f2 s =
  let regions = parse s in
  List.map regions ~f:broadcast_len |> Algo.product
;;

let run () = Run.run ~f1 ~f2 Day10_input.data
