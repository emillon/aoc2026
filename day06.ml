type t = Set.M(Int).t Map.M(Int).t [@@deriving sexp_of]

let filter t ~f =
  Map.fold
    t
    ~init:(Map.empty (module Int))
    ~f:(fun ~key ~data acc ->
      if f key then Map.add_exn acc ~key ~data:(Set.filter data ~f) else acc)
;;

let add_edge_single t ~src ~dst =
  let empty = Set.empty (module Int) in
  Map.update t src ~f:(fun vo ->
    let v = Option.value vo ~default:empty in
    Set.add v dst)
;;

let add_edge t a b = t |> add_edge_single ~src:a ~dst:b |> add_edge_single ~src:b ~dst:a

let parse s =
  let open Parsing_util in
  parse_lines_using
    (let open Angstrom in
     let+ src = number
     and+ _ = char '-'
     and+ dsts = sep_by1 (char ',') number in
     src, dsts)
    s
  |> List.fold
       ~init:(Map.empty (module Int))
       ~f:(fun m (src, dsts) ->
         List.fold dsts ~init:m ~f:(fun m dst -> add_edge m src dst))
;;

let remove_layer t =
  let kept_nodes =
    Map.filter t ~f:(fun s -> Set.length s = 4) |> Map.keys |> Set.of_list (module Int)
  in
  filter t ~f:(fun node -> Set.mem kept_nodes node)
;;

let f1 s =
  let rec go t =
    if Map.length t = 1 then Map.keys t |> List.hd_exn else go (remove_layer t)
  in
  go (parse s) |> Int.to_string
;;

let sample =
  String.concat_lines [ "7-8"; "6-9,8"; "1-4,6"; "5-7,6,2"; "9-2,4"; "3-1"; "8-3" ]
;;

let%expect_test "f1" =
  f1 sample |> printf "%s";
  [%expect {| 6 |}]
;;

let dist_map t origin =
  let q = Queue.create () in
  Queue.enqueue q (origin, 0);
  let r = ref (Map.empty (module Int)) in
  while not (Queue.is_empty q) do
    let node, dist = Queue.dequeue_exn q in
    if not (Map.mem !r node)
    then (
      r := Map.add_exn !r ~key:node ~data:dist;
      Map.find_exn t node
      |> Set.iter ~f:(fun succ_node -> Queue.enqueue q (succ_node, dist + 1)))
  done;
  Staged.stage (fun x -> Map.find_exn !r x)
;;

let isqrt n = Int.to_float n |> Float.sqrt |> Float.to_int

let f2 s =
  let t = parse s in
  let l = isqrt (Map.length t) in
  let corners = Map.filter t ~f:(fun s -> Set.length s = 2) |> Map.keys in
  let c0 = List.hd_exn corners in
  let dist_from_c0 = Staged.unstage (dist_map t c0) in
  let c1 = List.find_exn corners ~f:(fun c -> c <> c0 && dist_from_c0 c = l - 1) in
  let dist_from_c1 = Staged.unstage (dist_map t c1) in
  let simple_coords n =
    let a = dist_from_c0 n in
    let b = dist_from_c1 n in
    let u = (a - b + l - 1) / 2 in
    u, a - u
  in
  let coords (flipx, flipy, swap) (x, y) =
    let x = if flipx then -x else x in
    let y = if flipy then -y else y in
    if swap then y, x else x, y
  in
  let changes =
    let open List.Let_syntax in
    let bool = [ true; false ] in
    let%bind flipx = bool in
    let%bind flipy = bool in
    let%map swap = bool in
    flipx, flipy, swap
  in
  let target = simple_coords 2026 in
  let p1 = simple_coords 1 in
  let p2 = simple_coords 2 in
  let p3 = simple_coords 3 in
  let x, y =
    List.find_map_exn changes ~f:(fun c ->
      let offset1 = Vec.sub (47, 30) (coords c p1) in
      let offset2 = Vec.sub (29, 59) (coords c p2) in
      let offset3 = Vec.sub (56, 35) (coords c p3) in
      if Vec.equal offset1 offset2 && Vec.equal offset2 offset3
      then Some (Vec.add offset1 (coords c target))
      else None)
  in
  Printf.sprintf "%d,%d" x y
;;

let run () = Run.run_string ~f1 ~f2 Day06_input.data
