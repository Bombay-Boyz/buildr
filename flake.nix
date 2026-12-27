{
  description = "buildr — compilation renderer and build front-end for Haskell";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
  };

  outputs = { self, nixpkgs }:
    let
      supportedSystems = [ "x86_64-linux" "aarch64-linux" "aarch64-darwin" "x86_64-darwin" ];
      forAllSystems = nixpkgs.lib.genAttrs supportedSystems;
    in {
      packages = forAllSystems (system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
          hsPkgs = pkgs.haskell.packages.ghc910;
        in {
          default = hsPkgs.callCabal2nix "buildr" self { };
          buildr = self.packages.${system}.default;
        });

      devShells = forAllSystems (system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
          hsPkgs = pkgs.haskell.packages.ghc910;
        in {
          default = hsPkgs.shellFor {
            packages = p: [ self.packages.${system}.default ];
            buildInputs = [
              pkgs.cabal-install
              hsPkgs.ghc
              hsPkgs.hlint
              hsPkgs.fourmolu
            ];
          };
        });
    };
}
