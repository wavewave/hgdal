{
  description = "hgdal";
  inputs = {
    fficxx.url = "github:wavewave/fficxx/master";
    # Use the versions that fficxx is tested with.
    nixpkgs.follows = "fficxx/nixpkgs";
    flake-utils.follows = "fficxx/flake-utils";
  };
  outputs = { self, nixpkgs, flake-utils, fficxx }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = import nixpkgs { inherit system; };

        haskellOverlay = final: hself: hsuper:
          (import ./default.nix { pkgs = final; } hself hsuper);

        # The package set of fficxx has fficxx, fficxx-runtime and stdcxx.
        hpkgsFor = compiler:
          fficxx.packages.${system}.${compiler}.extend (haskellOverlay pkgs);

        # TODO: use haskell.packages.(ghc).shellFor
        mkShellFor = compiler:
          let
            hsenv = (hpkgsFor compiler).ghcWithPackages (p: [
              p.fficxx
              p.fficxx-runtime
              p.stdcxx
              p.monad-loops
              p.optparse-applicative
              p.dotgen
            ]);
            pyenv = pkgs.python3.withPackages
              (p: [ p.sphinx p.sphinx_rtd_theme p.myst-parser ]);
          in pkgs.mkShell {
            buildInputs = [
              hsenv
              pyenv
              pkgs.cabal-install
              pkgs.gdal
              pkgs.pkg-config
              pkgs.nixfmt
              pkgs.graphviz
              pkgs.ormolu
            ];
            shellHook = ''
              export PS1="\n[hgdal:\w]$ \0"
            '';
          };

        supportedCompilers = [ "ghc9103" "ghc9142" ];

      in {
        packages =
          pkgs.lib.genAttrs supportedCompilers (compiler: hpkgsFor compiler);

        inherit haskellOverlay;

        devShells =
          pkgs.lib.genAttrs supportedCompilers (compiler: mkShellFor compiler);

      });
}
