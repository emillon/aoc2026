let sample =
  String.concat_lines
    [ "57"
    ; "57"
    ; "55"
    ; "57"
    ; "76"
    ; "78"
    ; "57"
    ; "45"
    ; "43"
    ; "78"
    ; "43"
    ; "76"
    ; "43"
    ; "78"
    ; "57"
    ; "45"
    ; "57"
    ; "76"
    ; "43"
    ; "43"
    ; "76"
    ]
;;

let parse s = String.split_lines s |> List.map ~f:Int.of_string
let most_common l = List.take l 3 |> List.map ~f:fst

let add = function
  | None -> 1
  | Some n -> n + 1
;;

let f1 s =
  parse s
  |> List.fold ~init:(Map.empty (module Int)) ~f:(Map.update ~f:add)
  |> Map.to_alist
  |> List.sort ~compare:(Comparable.reverse (Comparable.lift Int.compare ~f:snd))
  |> most_common
  |> Algo.product
;;

let%expect_test "f1" =
  f1 sample |> printf "%d";
  [%expect {| 186276 |}]
;;

let f2 _s = 0
let run () = Run.run ~f1 ~f2 Day01_input.data
