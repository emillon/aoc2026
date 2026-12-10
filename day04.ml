let fits s k =
  let exception No in
  let m = Bytes.make k ' ' in
  try
    String.iteri s ~f:(fun i c ->
      match c with
      | '?' -> ()
      | _ ->
        let idx = i % k in
        (match Bytes.get m idx with
         | ' ' -> Bytes.set m idx c
         | c' when Char.equal c c' -> ()
         | _ -> raise No));
    true
  with
  | No -> false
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
