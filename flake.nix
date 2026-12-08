{
  description = "manuscript — per-calc-row coverage (bisect_ppx, LLVM source coverage), for Chicomecoatl";

  inputs = {
    # The same nixpkgs revision as chicomecoatl's, xipe_totec's and tezcatl's
    # flake.nix: one pin keeps the same OCaml (a .cmt is read only by the
    # OCaml that wrote it) and the same Elixir/OTP across the tools.
    nixpkgs.url = "github:NixOS/nixpkgs/6201e203d09599479a3b3450ed24fa81537ebc4e";
  };

  outputs = { self, nixpkgs }:
    let
      system = "x86_64-linux";
      pkgs = import nixpkgs { inherit system; };
      ocamlPackages = pkgs.ocamlPackages;
    in
    {
      devShells.${system}.default = pkgs.mkShell {
        buildInputs = with ocamlPackages; [ ocaml dune_3 findlib ocaml-lsp ocamlformat yojson
          bisect_ppx
          ppxlib   # bisect_ppx needs it at build time and does not bring it
        ] ++ [
          # LLVM source coverage (llvm-profdata, llvm-cov) for the C ABI side
          pkgs.clang
          pkgs.llvm
        ];

        shellHook = ''
          echo "manuscript dev shell" >&2
        '';
      };
    };
}
