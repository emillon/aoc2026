final: prev: {
  ocamlPackages = prev.ocamlPackages.overrideScope (ofinal: oprev: {
    z3 = oprev.z3.overrideAttrs (old: {
      nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ ofinal.ocaml ];
      postInstall = (old.postInstall or "") + ''
        chmod u+w "$OCAMLFIND_DESTDIR"/z3/z3ml.{cmxa,cma}
        ocaml -I +compiler-libs ocamlcommon.cma ${./z3_strip_missing_L.ml} "$OCAMLFIND_DESTDIR/z3"
      '';
    });
  });
}
