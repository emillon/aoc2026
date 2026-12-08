type t =
  { seed : string
  ; start : int
  ; length : int
  }
[@@deriving sexp_of]

let parse =
  let open Parsing_util in
  parse_using
    (let open Angstrom in
     let line k v = string (k ^ ": ") *> v <* end_of_line in
     let+ seed = line "Seed" word
     and+ start = line "Password start" number
     and+ length = line "Password length" number in
     { seed; start; length })
;;

let isqrt m =
  if m < 2
  then m
  else (
    let rec loop x =
      let y = (x + (m / x)) / 2 in
      if y >= x then x else loop y
    in
    loop m)
;;

let idx i =
  let k = (isqrt ((8 * i) + 1) - 1) / 2 in
  (k * (k + 5) / 2) - i
;;

let%expect_test "idx" =
  for i = 0 to 14 do
    print_s [%message (i : int) (idx i : int)]
  done;
  [%expect
    {|
    ((i 0) ("idx i" 0))
    ((i 1) ("idx i" 2))
    ((i 2) ("idx i" 1))
    ((i 3) ("idx i" 4))
    ((i 4) ("idx i" 3))
    ((i 5) ("idx i" 2))
    ((i 6) ("idx i" 6))
    ((i 7) ("idx i" 5))
    ((i 8) ("idx i" 4))
    ((i 9) ("idx i" 3))
    ((i 10) ("idx i" 8))
    ((i 11) ("idx i" 7))
    ((i 12) ("idx i" 6))
    ((i 13) ("idx i" 5))
    ((i 14) ("idx i" 4))
    |}]
;;

let password t =
  let seed_len = String.length t.seed in
  let cache = ref (Map.empty (module Int)) in
  let rec char_at i =
    match Map.find !cache i with
    | Some v -> v
    | None ->
      let r = if i < seed_len then t.seed.[i] else char_at (idx (i - seed_len)) in
      cache := Map.add_exn !cache ~key:i ~data:r;
      r
  in
  String.init t.length ~f:(fun i -> char_at (t.start - 1 + i))
;;

let f1 s = parse s |> password

let sample =
  String.concat_lines [ "Seed: abcde"; "Password start: 60"; "Password length: 8" ]
;;

let%expect_test "f1" =
  f1 sample |> printf "%s";
  [%expect {| dceacbed |}]
;;

let harder t = { t with start = t.start + 100_000_000_000_000 }
let f2 s = parse s |> harder |> password

let%expect_test "f2" =
  f2 sample |> printf "%s";
  [%expect {| edebcaac |}]
;;

let run () = Run.run_string ~f1 ~f2 Day08_input.data
