{
  description = "Reddit to RSS daemon with score-based filtering";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs =
    {
      self,
      nixpkgs,
      flake-utils,
    }:
    flake-utils.lib.eachDefaultSystem (
      system:
      let
        pkgs = nixpkgs.legacyPackages.${system};
        hsPkgs = pkgs.haskellPackages;
        siphon = hsPkgs.callCabal2nix "siphon" self { };
      in
      {
        packages.default = pkgs.haskell.lib.justStaticExecutables siphon;

        devShells.default = hsPkgs.shellFor {
          packages = _: [ siphon ];
          nativeBuildInputs = [
            pkgs.cabal-install
            pkgs.hlint
            pkgs.ormolu
            hsPkgs.haskell-language-server
          ];
        };
      }
    );
}
