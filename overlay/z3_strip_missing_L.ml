let keep_ccobj s =
  not
    (String.starts_with ~prefix:"-L" s
     && not (Sys.file_exists (String.sub s 2 (String.length s - 2))))
;;

let fix_cmxa path =
  let ic = open_in_bin path in
  let magic = really_input_string ic (String.length Config.cmxa_magic_number) in
  assert (magic = Config.cmxa_magic_number);
  let info : Cmx_format.library_infos = input_value ic in
  close_in ic;
  let info = { info with lib_ccobjs = List.filter keep_ccobj info.lib_ccobjs } in
  let oc = open_out_bin path in
  output_string oc magic;
  output_value oc info;
  close_out oc
;;

let fix_cma path =
  let ic = open_in_bin path in
  let magic = really_input_string ic (String.length Config.cma_magic_number) in
  assert (magic = Config.cma_magic_number);
  let toc_pos = input_binary_int ic in
  seek_in ic 0;
  let prefix = really_input_string ic toc_pos in
  let lib : Cmo_format.library = input_value ic in
  close_in ic;
  let lib = { lib with lib_ccobjs = List.filter keep_ccobj lib.lib_ccobjs } in
  let oc = open_out_bin path in
  output_string oc prefix;
  output_value oc lib;
  close_out oc
;;

let () =
  let dir = Sys.argv.(1) in
  fix_cmxa (Filename.concat dir "z3ml.cmxa");
  fix_cma (Filename.concat dir "z3ml.cma")
;;
