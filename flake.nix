{
  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-26.11";
    flake-utils.url = "github:numtide/flake-utils";
  };
  outputs = { self, nixpkgs, flake-utils }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = import nixpkgs {
          inherit system;
          overlays = [ (import ./overlay) ];
        };
      in
      {
        formatter = pkgs.nixpkgs-fmt;
        packages.default = pkgs.ocamlPackages.buildDunePackage {
          pname = "aoc2026";
          version = "n/a";
          src = ./.;
          buildInputs = with pkgs.ocamlPackages; [
            angstrom
            cmdliner
            core_kernel
            diet
            ocamlgraph
            ppx_jane
            z3
          ];
        };
        devShells.default = pkgs.mkShell {
          inputsFrom = [ self.packages.${system}.default ];
          nativeBuildInputs = [
            pkgs.prek
          ] ++ (with pkgs.ocamlPackages; [
            merlin
            ocamlformat_0_29_0
          ]);
          shellHook = ''
            unset LIBRARY_PATH
          '';
        };
      });
}
