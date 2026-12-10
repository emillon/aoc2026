module Time_ns = Core.Time_ns

let parse_line = function
  | "-" -> None
  | s ->
    (match String.split s ~on:' ' with
     | [ mean_s; _iters ] -> Some (Time_ns.Span.of_sec (Float.of_string mean_s))
     | _ -> failwith (Printf.sprintf "Unexpected bench line: %s" s))
;;

let format_span span =
  let s = Time_ns.Span.to_sec span in
  if Float.( >= ) s 1.0
  then Printf.sprintf "%6.2f s " s
  else if Float.( >= ) s 1e-3
  then Printf.sprintf "%6.2f ms" (s *. 1e3)
  else Printf.sprintf "%6.1f us" (s *. 1e6)
;;

let format_opt = function
  | None -> "      -  "
  | Some span -> format_span span
;;

let () =
  let lines = In_channel.input_lines In_channel.stdin |> List.map ~f:parse_line in
  let rec pair_up day = function
    | p1 :: p2 :: rest -> (day, p1, p2) :: pair_up (day + 1) rest
    | [] -> []
    | [ _ ] -> failwith "Expected an even number of benchmark lines"
  in
  let results = pair_up 1 lines in
  let sum_opt a b =
    match a, b with
    | None, None -> None
    | Some x, None -> Some x
    | None, Some y -> Some y
    | Some x, Some y -> Some Time_ns.Span.(x + y)
  in
  let total_p1 =
    List.fold results ~init:Time_ns.Span.zero ~f:(fun acc (_, p1, _) ->
      let p1 = Option.value p1 ~default:Time_ns.Span.zero in
      Time_ns.Span.(acc + p1))
  in
  let total_p2 =
    List.fold results ~init:Time_ns.Span.zero ~f:(fun acc (_, _, p2) ->
      let p2 = Option.value p2 ~default:Time_ns.Span.zero in
      Time_ns.Span.(acc + p2))
  in
  let grand_total = Time_ns.Span.(total_p1 + total_p2) in
  let grand_total_s = Time_ns.Span.to_sec grand_total in
  printf "%-6s  %-9s  %-9s  %-9s  %6s\n" "Day" "   Part 1" "   Part 2" "    Total" "%";
  printf "%s\n" (String.make 47 '-');
  List.iter results ~f:(fun (day, p1, p2) ->
    let day_total = sum_opt p1 p2 in
    let pct_str =
      match day_total with
      | Some span when Float.( > ) grand_total_s 0.0 ->
        Printf.sprintf "%5.1f%%" (100.0 *. Time_ns.Span.to_sec span /. grand_total_s)
      | _ -> "     -"
    in
    printf
      "Day %02d  %s  %s  %s  %s\n"
      day
      (format_opt p1)
      (format_opt p2)
      (format_opt day_total)
      pct_str);
  printf "%s\n" (String.make 47 '-');
  printf
    "%-6s  %s  %s  %s  %5.1f%%\n"
    "Total"
    (format_span total_p1)
    (format_span total_p2)
    (format_span grand_total)
    100.0
;;
