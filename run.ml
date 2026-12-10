module Time_ns = Core.Time_ns

let bench_fn f data =
  let min_time = Time_ns.Span.of_sec 0.1 in
  let t0 = Time_ns.now () in
  ignore (Stdlib.Sys.opaque_identity (f data));
  let first = Time_ns.diff (Time_ns.now ()) t0 in
  if Time_ns.Span.( >= ) first min_time
  then first, 1
  else (
    let start = Time_ns.now () in
    let rec loop n =
      ignore (Stdlib.Sys.opaque_identity (f data));
      let elapsed = Time_ns.diff (Time_ns.now ()) start in
      if Time_ns.Span.( >= ) elapsed min_time || n >= 10_000
      then Time_ns.Span.(elapsed / Float.of_int n), n
      else loop (n + 1)
    in
    loop 1)
;;

let run_gen ~f1 ~f2 data_opt ~print =
  let info = Cmdliner.Cmd.info "AOC" in
  let term =
    let open Cmdliner.Term.Syntax in
    let+ part =
      let open Cmdliner.Arg in
      required & opt (some (enum [ "1", `One; "2", `Two ])) None & info [ "part" ]
    and+ bench =
      let open Cmdliner.Arg in
      value & flag & info [ "bench" ]
    in
    let f =
      match part with
      | `One -> f1
      | `Two -> f2
    in
    match data_opt with
    | None -> printf "-\n"
    | Some data ->
      if bench
      then (
        let mean, iters = bench_fn f data in
        printf "%.9f %d\n" (Time_ns.Span.to_sec mean) iters)
      else print (f data)
  in
  let cmd = Cmdliner.Cmd.v info term in
  Cmdliner.Cmd.eval cmd |> Stdlib.exit
;;

let run ~f1 ~f2 = run_gen ~f1 ~f2 ~print:(printf "%d\n")
let run_string ~f1 ~f2 = run_gen ~f1 ~f2 ~print:(printf "%s\n")
