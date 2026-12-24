{
  description = "Advent of Code Haskell environment";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs = { self, nixpkgs, flake-utils }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = nixpkgs.legacyPackages.${system};
        haskellPackages = pkgs.haskellPackages;

        ghcWithAocDeps = haskellPackages.ghcWithPackages (ps: with ps; [
          containers
          hspec
          megaparsec
          mtl
          split
          text
          unordered-containers
          vector
        ]);
      in {
        devShells.default = pkgs.mkShell {
          packages = [
            ghcWithAocDeps
            haskellPackages.cabal-install
            haskellPackages.haskell-language-server
            haskellPackages.hspec-discover
            pkgs.ghcid
          ];
        };
      });
}
