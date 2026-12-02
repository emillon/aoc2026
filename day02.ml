let parse_char = function
  | 'r' -> 0
  | 'o' -> 1
  | 'y' -> 2
  | 'g' -> 3
  | 'b' -> 4
  | 'v' -> 5
  | c -> raise_s [%message "parse_char" (c : char)]
;;

let parse s = String.strip s |> String.to_list |> List.map ~f:parse_char

let dist a b =
  match (b - a) % 6 with
  | 0 -> 6
  | x -> x
;;

let score l = List.fold l ~init:(0, 0) ~f:(fun (a, n) b -> b, n + dist a b) |> snd
let f1 s = parse s |> score

let%expect_test "f1" =
  let test s = f1 s |> printf "%d" in
  test "roygbv";
  [%expect {| 11 |}];
  test "vbgyor";
  [%expect {| 30 |}];
  test "vvvvvv";
  [%expect {| 35 |}]
;;

let split_furthest cur m =
  let open Option.Let_syntax in
  let%map k =
    Map.keys m |> List.max_elt ~compare:(Comparable.lift Int.compare ~f:(dist cur))
  in
  k, Map.find_exn m k, Map.remove m k
;;

let repeat n x = List.init n ~f:(fun _ -> x)

let reorder l =
  let counts =
    List.fold
      l
      ~init:(Map.empty (module Int))
      ~f:(fun m n ->
        Map.update m n ~f:(fun vo ->
          match vo with
          | None -> 1
          | Some n -> n + 1))
  in
  let rec go cur counts =
    match split_furthest cur counts with
    | None -> []
    | Some (next, n_next, counts') -> repeat n_next next @ go next counts'
  in
  go 0 counts
;;

let f2 s = parse s |> reorder |> score

let%expect_test "f2" =
  let test s = f2 s |> printf "%d" in
  test "vrvbvg";
  [%expect {| 33 |}];
  test "groovyyoyo";
  [%expect {| 55 |}];
  test "roygbvroygbvroygbv";
  [%expect {| 103 |}]
;;

let run () = Run.run ~f1 ~f2 Day02_input.data
