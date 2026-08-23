{
  description = "An audio book app";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-25.11";
    flake-utils.url = "github:numtide/flake-utils";
    pre-commit-hooks.url = "github:cachix/pre-commit-hooks.nix";
    mkElmDerivation.url = "github:jeslie0/mkElmDerivation";
  };

  outputs = { self, nixpkgs, pre-commit-hooks, flake-utils, mkElmDerivation }:
    flake-utils.lib.eachDefaultSystem (system:
      let
        pkgs = import nixpkgs {
          overlays = [ mkElmDerivation.overlays.default ];
          inherit system;
        };

        devPackages = with pkgs; [
          watchexec # automatically re-run stuff on change
          parallel # run a bunch of processes in one terminal during dev
          nil # manages nix

          # Elm things
          elmPackages.elm-format
          elmPackages.elm-json
          elmPackages.elm-review
          elmPackages.nodejs
        ];

        buildPackages = with pkgs; [
          elmPackages.elm
          terser
          dart-sass
        ];
      in
      rec {
        devShells.default = pkgs.mkShell {
          buildInputs = devPackages ++ buildPackages;
          inherit (checks.pre-commit-check) shellHook;
        };

        checks = {
          pre-commit-check = pre-commit-hooks.lib.${system}.run {
            src = ./.;
            hooks = {
              nixpkgs-fmt.enable = true;
            };
          };
          web = packages.web;
        };

        packages = {
          web = pkgs.mkElmDerivation {
            name = "under-the-elm-tree";
            src = ./.;
            nativeBuildInputs = buildPackages;
            buildPhase =
              ''
                # Generate Elm code from backend
                ${packages.backend}/bin/elm-gen --out=src

                # Build Elm
                elm make src/Main.elm --output=main.js --optimize
                # Optimise it further
                terser main.js --compress 'pure_funcs=[F2,F3,F4,F5,F6,F7,F8,F9,A2,A3,A4,A5,A6,A7,A8,A9],pure_getters,keep_fargs=false,unsafe_comps,unsafe' | terser --mangle --output main.js

                # Build CSS
                sass --style=compressed --no-source-map css/main.scss static/main.css
              '';
            installPhase =
              ''
                mkdir $out
                cp main.js $out
                cp -r static/. $out
              '';
          };

          default = packages.web;
        };
      }
    );
}
