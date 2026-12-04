let fits s k =
  let bins =
    String.foldi
      s
      ~init:(Map.empty (module Int))
      ~f:(fun i acc c ->
        match c with
        | '?' -> acc
        | c ->
          Map.update acc (i % k) ~f:(fun vo ->
            match vo with
            | None -> Set.singleton (module Char) c
            | Some v -> Set.add v c))
  in
  Map.for_all bins ~f:(fun bin -> Set.length bin < 2)
;;

let shortest s =
  let rec go i = if fits s i then i else go (i + 1) in
  go 1
;;

let%expect_test "shortest" =
  let test s = shortest s |> printf "%d" in
  test "rgbrgbrgbr";
  [%expect {|3|}];
  test "o??v???y";
  [%expect {|5|}];
  test "??bg?v??";
  [%expect {|4|}];
  test "??b?????";
  [%expect {|1|}];
  test "???";
  [%expect {|1|}]
;;

let f1 s = String.split_lines s |> List.map ~f:shortest |> Algo.sum

let f2 s =
  String.filter s ~f:(function
    | '\n' -> false
    | _ -> true)
  |> shortest
;;

let run () = Run.run ~f1 ~f2 Day04_input.data
