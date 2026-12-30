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
        emacs = pkgs.emacs-nox.pkgs.withPackages (epkgs: [ epkgs.elfeed ]);
      in
      {
        packages.default = pkgs.haskell.lib.justStaticExecutables siphon;

        checks = {
          default = self.packages.${system}.default;

          elfeed =
            pkgs.runCommand "siphon-elfeed-test"
              { nativeBuildInputs = [ emacs ]; }
              ''
                export HOME=$TMPDIR
                emacs --batch --load ${./test}/elfeed.el --funcall ert-run-tests-batch-and-exit
                touch $out
              '';

          daemon =
            pkgs.runCommand "siphon-daemon-test"
              {
                nativeBuildInputs = [
                  emacs
                  pkgs.curl
                  pkgs.python3
                  pkgs.sqlite
                ];
              }
              ''
                bash ${./test}/daemon.sh ${pkgs.lib.getExe' self.packages.${system}.default "siphon"}
                touch $out
              '';
        };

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
