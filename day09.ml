type tile =
  | Block
  | Empty
  | EW
  | NE
  | NS
  | NW
  | SE
  | SW
[@@deriving equal, sexp_of]

module Dir = struct
  type t =
    | N
    | S
    | E
    | W
  [@@deriving sexp_of]

  let all = [ N; S; E; W ]

  let opp = function
    | N -> S
    | S -> N
    | E -> W
    | W -> E
  ;;

  let vec = function
    | N -> 0, -1
    | S -> 0, 1
    | E -> 1, 0
    | W -> -1, 0
  ;;

  let has_connection d t =
    match d, t with
    | _, Some Empty -> None
    | _, None -> Some false
    | _, Some Block -> Some false
    | E, Some SE -> Some true
    | N, Some NS -> Some true
    | W, Some EW -> Some true
    | E, Some NE -> Some true
    | S, Some NS -> Some true
    | E, Some EW -> Some true
    | W, Some NW -> Some true
    | N, Some NW -> Some true
    | S, Some SW -> Some true
    | W, Some SW -> Some true
    | N, Some NE -> Some true
    | S, Some SE -> Some true
    | W, Some SE -> Some false
    | W, Some NE -> Some false
    | N, Some EW -> Some false
    | W, Some NS -> Some false
    | S, Some NW -> Some false
    | S, Some EW -> Some false
    | N, Some SW -> Some false
    | E, Some NW -> Some false
    | E, Some SW -> Some false
    | E, Some NS -> Some false
    | S, Some NE -> Some false
    | N, Some SE -> Some false
  ;;
end

type t = tile Map.M(Vec).t [@@deriving equal, sexp_of]

let parse_char = function
  | '.' -> Some Empty
  | '#' -> Some Block
  | 'F' -> Some SE
  | 'L' -> Some NE
  | '7' -> Some SW
  | '-' -> Some EW
  | '|' -> Some NS
  | 'J' -> Some NW
  | c -> raise_s [%message "parse_char" (c : char)]
;;

let parse =
  Vec.parse_2d
    ~init:(Map.empty (module Vec))
    ~f:(fun pos acc c ->
      match parse_char c with
      | None -> acc
      | Some data -> Map.add_exn acc ~key:pos ~data)
;;

let has_connection_opp dir t = Dir.has_connection (Dir.opp dir) t

let fold_neighbours t ~init ~f =
  Map.fold t ~init ~f:(fun ~key ~data acc ->
    match data with
    | Empty ->
      let tn = Map.find t (Vec.add key (0, -1)) in
      let ts = Map.find t (Vec.add key (0, 1)) in
      let te = Map.find t (Vec.add key (1, 0)) in
      let tw = Map.find t (Vec.add key (-1, 0)) in
      let n = has_connection_opp N tn in
      let s = has_connection_opp S ts in
      let e = has_connection_opp E te in
      let w = has_connection_opp W tw in
      f ~n ~s ~e ~w ~key acc
    | _ -> acc)
;;

let fill_blank ~n ~s ~e ~w =
  match n, s, e, w with
  (* 2 false *)
  | (Some true | None), (Some true | None), Some false, Some false -> Some NS
  | (Some true | None), Some false, (Some true | None), Some false -> Some NE
  | (Some true | None), Some false, Some false, (Some true | None) -> Some NW
  | Some false, (Some true | None), (Some true | None), Some false -> Some SE
  | Some false, (Some true | None), Some false, (Some true | None) -> Some SW
  | Some false, Some false, (Some true | None), (Some true | None) -> Some EW
  (* 2 true *)
  | (Some false | None), (Some false | None), Some true, Some true -> Some EW
  | (Some false | None), Some true, (Some false | None), Some true -> Some SW
  | (Some false | None), Some true, Some true, (Some false | None) -> Some SE
  | Some true, (Some false | None), (Some false | None), Some true -> Some NW
  | Some true, (Some false | None), Some true, (Some false | None) -> Some NE
  | Some true, Some true, (Some false | None), (Some false | None) -> Some NS
  (* 3+ None *)
  | None, None, None, None
  | None, None, None, Some _
  | None, None, Some _, None
  | None, Some _, None, None
  | Some _, None, None, None -> None
  (* 3+ false *)
  | None, Some false, Some false, Some false
  | Some false, None, Some false, Some false
  | Some false, Some false, None, Some false
  | Some false, Some false, Some false, None
  | Some false, Some false, Some false, Some false -> Some Block
  (* 3+ true *)
  | Some true, Some true, Some true, _
  | Some true, Some true, _, Some true
  | Some true, _, Some true, Some true
  | _, Some true, Some true, Some true -> assert false
  (* 1 true, 3 false *)
  | Some false, Some false, Some false, Some true
  | Some false, Some false, Some true, Some false
  | Some false, Some true, Some false, Some false
  | Some true, Some false, Some false, Some false -> assert false
  (* 2 nones, 2 different values *)
  | None, None, Some _, Some _
  | None, Some _, None, Some _
  | None, Some _, Some _, None
  | Some _, None, None, Some _
  | Some _, None, Some _, None
  | Some _, Some _, None, None -> None
;;

let fill_step t =
  fold_neighbours t ~init:t ~f:(fun ~n ~s ~e ~w ~key acc ->
    match fill_blank ~n ~s ~e ~w with
    | Some data -> Map.set acc ~key ~data
    | None -> acc)
;;

let rec fill t =
  let next = fill_step t in
  if equal t next then t else fill next
;;

let factor (x, y) = 1 + (1000 * x) + y

let base = function
  | Empty -> 0
  | Block -> 0
  | NS -> 2
  | EW -> 3
  | SE -> 5
  | SW -> 7
  | NE -> 11
  | NW -> 13
;;

let microseconds t =
  Map.fold t ~init:0 ~f:(fun ~key ~data acc -> acc + (factor key * base data))
;;

let sample =
  String.concat_lines [ "...#.."; "......"; "F...F."; "L..7.."; "......"; "...#.." ]
;;

let%expect_test "parse and fill" =
  let t = parse sample in
  print_s [%message (t : t)];
  [%expect
    {|
    (t
     (((0 0) Empty) ((0 1) Empty) ((0 2) SE) ((0 3) NE) ((0 4) Empty)
      ((0 5) Empty) ((1 0) Empty) ((1 1) Empty) ((1 2) Empty) ((1 3) Empty)
      ((1 4) Empty) ((1 5) Empty) ((2 0) Empty) ((2 1) Empty) ((2 2) Empty)
      ((2 3) Empty) ((2 4) Empty) ((2 5) Empty) ((3 0) Block) ((3 1) Empty)
      ((3 2) Empty) ((3 3) SW) ((3 4) Empty) ((3 5) Block) ((4 0) Empty)
      ((4 1) Empty) ((4 2) SE) ((4 3) Empty) ((4 4) Empty) ((4 5) Empty)
      ((5 0) Empty) ((5 1) Empty) ((5 2) Empty) ((5 3) Empty) ((5 4) Empty)
      ((5 5) Empty)))
    |}];
  let filled = fill t in
  print_s [%message (filled : t)];
  [%expect
    {|
    (filled
     (((0 0) SE) ((0 1) NE) ((0 2) SE) ((0 3) NE) ((0 4) SE) ((0 5) NE)
      ((1 0) EW) ((1 1) Empty) ((1 2) Empty) ((1 3) Empty) ((1 4) Empty)
      ((1 5) EW) ((2 0) SW) ((2 1) Empty) ((2 2) Empty) ((2 3) Empty)
      ((2 4) Empty) ((2 5) NW) ((3 0) Block) ((3 1) Empty) ((3 2) NW) ((3 3) SW)
      ((3 4) Empty) ((3 5) Block) ((4 0) SE) ((4 1) Empty) ((4 2) SE)
      ((4 3) Empty) ((4 4) Empty) ((4 5) NE) ((5 0) SW) ((5 1) Empty)
      ((5 2) Empty) ((5 3) Empty) ((5 4) Empty) ((5 5) NW)))
    |}]
;;

let%expect_test "microseconds" =
  [ "F-7"; "|#|"; "L-J" ] |> String.concat_lines |> parse |> microseconds |> printf "%d";
  [%expect {| 50104 |}]
;;

let f1 s = parse s |> fill |> microseconds

let%expect_test "f1" =
  [ ".........."
  ; ".|.F..|..."
  ; "..|....-.."
  ; "...L.F-..J"
  ; "L...#...-."
  ; ".....-...|"
  ; "..7#L..|.."
  ; "|........."
  ; "..||..-.-."
  ; ".........."
  ]
  |> String.concat_lines
  |> f1
  |> printf "%d";
  [%expect {| 1853455 |}]
;;

let find_todo t =
  Map.fold t ~init:[] ~f:(fun ~key ~data acc ->
    match data with
    | Empty -> key :: acc
    | Block | EW | NE | NS | NW | SE | SW -> acc)
;;

let all_tiles = [ EW; NE; NS; NW; SE; SW ]

let dirs : _ -> Dir.t * Dir.t = function
  | EW -> E, W
  | NE -> N, E
  | NS -> N, S
  | NW -> N, W
  | SE -> S, E
  | SW -> S, W
  | v -> raise_s [%message "dirs" (v : tile)]
;;

let locally_ok t key =
  let v = Map.find t key in
  List.for_all Dir.all ~f:(fun dir ->
    let ours = Dir.has_connection dir v in
    let theirs = has_connection_opp dir (Map.find t (Vec.add key (Dir.vec dir))) in
    match ours, theirs with
    | None, _ | _, None -> true
    | Some a, Some b -> Bool.equal a b)
;;

let find_pos t pos =
  match Map.find_exn t pos with
  | Empty -> None
  | (EW | NE | NS | NW | SE | SW) as v ->
    let a, b = dirs v in
    Some (Vec.add pos (Dir.vec a), Vec.add pos (Dir.vec b))
  | Block as v -> raise_s [%message "find_pos" (v : tile)]
;;

let has_short_cycle_around ~traces t start =
  let rec go pos prev_pos acc =
    if Vec.equal start pos
    then acc < traces
    else (
      match find_pos t pos with
      | None -> false
      | Some (np0, np1) ->
        if Vec.equal np0 prev_pos then go np1 pos (acc + 1) else go np0 pos (acc + 1))
  in
  let pos0, _ = Option.value_exn (find_pos t start) in
  go pos0 start 1
;;

let globally_ok ~traces t pos = not (has_short_cycle_around ~traces t pos)

let propagate ~traces t start_pos =
  let neighbours p = List.map Dir.all ~f:(fun d -> Vec.add p (Dir.vec d)) in
  let rec loop t = function
    | [] -> Some t
    | p :: q ->
      (match Map.find t p with
       | Some Empty ->
         let get dir = has_connection_opp dir (Map.find t (Vec.add p (Dir.vec dir))) in
         let n = get N in
         let s = get S in
         let e = get E in
         let w = get W in
         (match fill_blank ~n ~s ~e ~w with
          | exception _ -> None
          | Some Block -> None
          | Some tile ->
            let t' = Map.set t ~key:p ~data:tile in
            if globally_ok ~traces t' p then loop t' (neighbours p @ q) else None
          | None -> loop t q)
       | _ -> loop t q)
  in
  loop t (neighbours start_pos)
;;

let fill_completely t =
  let traces =
    Map.count t ~f:(function
      | Block -> false
      | Empty | EW | NE | NS | NW | SE | SW -> true)
  in
  let exception Found of t in
  let rec go t todo =
    let todo = List.filter todo ~f:(fun p -> equal_tile (Map.find_exn t p) Empty) in
    match todo with
    | [] -> raise (Found t)
    | pos :: rest ->
      List.iter all_tiles ~f:(fun tile ->
        let t' = Map.set t ~key:pos ~data:tile in
        if locally_ok t' pos && globally_ok ~traces t' pos
        then (
          match propagate ~traces t' pos with
          | None -> ()
          | Some t'' -> go t'' rest))
  in
  try
    go t (find_todo t);
    raise_s [%message "fill_completely" "no candidate"]
  with
  | Found t -> t
;;

let f2 s = parse s |> fill |> fill_completely |> microseconds
let run () = Run.run ~f1 ~f2 Day09_input.data
