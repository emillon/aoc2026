let parse =
  Vec.parse_2d
    ~init:(Set.empty (module Vec))
    ~f:(fun pos acc c ->
      match c with
      | '.' -> acc
      | '#' -> Set.add acc pos
      | _ -> raise_s [%message "parse" (c : char)])
;;

let rows t = Set.group_by t ~equiv:(fun a b -> snd a = snd b)

let pairs set =
  let open List.Let_syntax in
  let l = Set.to_list set in
  let%bind a = l in
  let _lt, _eq, gt = Set.split set a in
  let gt_l = Set.to_list gt in
  let%map b = gt_l in
  a, b
;;

let rectangles (t : Set.M(Vec).t) =
  let rec go = function
    | [] -> 0
    | row :: rows ->
      go rows
      + List.count (pairs row) ~f:(fun (a, b) ->
        let ax, ay = a in
        let bx, by = b in
        let delta = bx - ax in
        assert (ay = by);
        assert (delta > 0);
        let y = ay + delta in
        let c = ax, y in
        let d = bx, y in
        Set.mem t c && Set.mem t d)
  in
  go (rows t)
;;

let f1 s = parse s |> rectangles

let%expect_test "f1" =
  let test s = f1 s |> printf "%d" in
  test ".##..\n.##.#\n.....\n#.##.\n..##.";
  [%expect {| 2 |}];
  test "#.#.#\n.....\n#.#.#\n.....\n#.#.#";
  [%expect {| 5 |}];
  test "#####\n#####\n#####\n#####\n#####";
  [%expect {| 30 |}]
;;

let all_rectangles t =
  List.count (pairs t) ~f:(fun (a, b) ->
    let open Vec in
    let ab = sub b a in
    let bc = cmul i ab in
    let cd = cmul i bc in
    let c = add b bc in
    let d = add c cd in
    Set.mem t c && Set.mem t d)
  / 2
;;

let f2 s = parse s |> all_rectangles
let run () = Run.run ~f1 ~f2 Day03_input.data
