{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-parts = {
      url = "github:hercules-ci/flake-parts";
      inputs.nixpkgs-lib.follows = "nixpkgs";
    };
    git-hooks = {
      url = "github:cachix/git-hooks.nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    inputs@{ flake-parts, ... }:
    flake-parts.lib.mkFlake { inherit inputs; } {
      imports = [ inputs.git-hooks.flakeModule ];
      systems = [
        "x86_64-linux"
        "aarch64-linux"
        "aarch64-darwin"
      ];

      perSystem =
        {
          config,
          pkgs,
          ...
        }:
        let
          inherit (pkgs) lib ocamlPackages;
          # Type-check with dune's dev-profile warnings as errors; no build artifacts.
          ocamlLint = pkgs.writeShellApplication {
            name = "ocaml-lint";
            runtimeInputs = [
              pkgs.coreutils
              ocamlPackages.ocaml
              ocamlPackages.findlib
            ];
            text = ''
              export OCAMLPATH=${
                lib.makeSearchPathOutput "dev" "lib/ocaml/${ocamlPackages.ocaml.version}/site-lib" (
                  lib.closePropagation (
                    with ocamlPackages;
                    [
                      core
                      ppx_jane
                    ]
                  )
                )
              }
              tmp=$(mktemp -d)
              trap 'rm -rf "$tmp"' EXIT
              status=0
              for f in "$@"; do
                ocamlfind ocamlopt -package core,ppx_jane \
                  -strict-sequence -strict-formats -short-paths \
                  -w '@1..3@5..28@30..39@43@46..47@49..57@61..62@67@69@40-41-42-44-45-48-58-59-60-66-70' \
                  -stop-after typing -c "$f" -o "$tmp/m" || status=1
              done
              exit "$status"
            '';
          };
        in
        {
          pre-commit.settings.hooks = {
            # Hygiene
            detect-private-keys.enable = true;
            end-of-file-fixer.enable = true;
            trim-trailing-whitespace.enable = true;
            typos = {
              enable = true;
              excludes = [ ];
            };

            # Commits
            commitizen.enable = true;

            # Nix
            nixfmt.enable = true;
            statix.enable = true;
            deadnix.enable = true;

            # OCaml
            ocamlformat = {
              enable = true;
              name = "ocamlformat";
              package = pkgs.ocamlformat;
              entry = "${lib.getExe pkgs.ocamlformat} --inplace";
              files = "\\.mli?$";
            };
            ocaml-lint = {
              enable = true;
              name = "ocaml-lint";
              package = ocamlLint;
              entry = lib.getExe ocamlLint;
              files = "\\.ml$";
            };
          };

          devShells.default = pkgs.mkShell {
            inherit (config.pre-commit.devShell) shellHook;
            packages =
              with pkgs;
              [
                nixd
                nixfmt
              ]
              ++ (with ocamlPackages; [
                ocaml
                findlib
                core
                ppx_jane
                ocaml-lsp
                dot-merlin-reader
              ])
              ++ config.pre-commit.settings.enabledPackages;
          };
        };
    };
}
