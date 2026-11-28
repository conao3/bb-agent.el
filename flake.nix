{
  description = "Follow and drive bb agent threads";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    flake-parts.url = "github:hercules-ci/flake-parts";
    treefmt-nix.url = "github:numtide/treefmt-nix";
    keg.url = "github:conao3/keg.el";
    vow = {
      url = "github:conao3/vow.el";
      flake = false;
    };
  };

  outputs =
    inputs@{ flake-parts, ... }:
    flake-parts.lib.mkFlake { inherit inputs; } {
      systems = [
        "x86_64-linux"
        "aarch64-darwin"
      ];

      imports = [ inputs.treefmt-nix.flakeModule ];

      perSystem =
        { pkgs, system, ... }:
        let
          emacs = pkgs.emacs31;
          withoutTests =
            src:
            pkgs.lib.cleanSourceWith {
              inherit src;
              filter = path: _: baseNameOf path != "test";
            };
          vow = emacs.pkgs.trivialBuild {
            pname = "vow";
            version = "0.1.0";
            src = withoutTests inputs.vow;
          };
          pkg = emacs.pkgs.trivialBuild {
            pname = "bb-agent";
            version = "0.1.0";
            src = withoutTests ./.;
            packageRequires = [ vow ];
          };
          emacsWithPackage = emacs.pkgs.withPackages (_: [ pkg ]);
        in
        {
          packages.default = pkgs.writeShellApplication {
            name = "bb-agent";
            text = ''exec ${emacsWithPackage}/bin/emacs -Q --eval "(require 'bb-agent)" "$@"'';
          };

          devShells.default = pkgs.mkShell {
            packages = [
              emacs
              pkgs.gnumake
              inputs.keg.packages.${system}.default
            ];
          };

          treefmt.programs.nixfmt.enable = true;
        };
    };
}
