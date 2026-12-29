{
  description = "Miser: An economical implementation of Common lisp.";

  inputs = {
    flake-parts.url = "github:hercules-ci/flake-parts";
    treefmt-nix.url = "github:numtide/treefmt-nix";
    treefmt-nix.inputs.nixpkgs.follows = "nixpkgs";
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    asdf = {
      url = "git+https://gitlab.common-lisp.net/asdf/asdf.git?rev=91dacfd325022892be7e7dd9499bf1ccfa69cd25";
      flake = false;
    };
  };

  outputs =
    inputs@{ flake-parts, ... }:

    flake-parts.lib.mkFlake { inherit inputs; } (
      { withSystem, lib, ... }:
      let
        withSystems = systems: f:
          lib.genAttrs systems (system: withSystem system f);

        miser-for =
          buildPkgs: targetPkgs:
          buildPkgs.lib.makeScope targetPkgs.newScope (self: {
            libffi = self.callPackage ./nix/libffi.nix { };
            miser = self.callPackage ./nix/miser.nix {
              # Ensure sbcl is never built statically.
              sbcl = buildPkgs.sbcl;
            };
            asdf = self.callPackage ./nix/asdf.nix { asdfSrc = inputs.asdf; };
            miser-asdf = self.callPackage ./nix/miser-asdf.nix { };
          });
      in
      {
        systems = [
          "x86_64-linux"
          "aarch64-linux"
          "x86_64-darwin"
          "aarch64-darwin"
        ];
        imports = [ inputs.treefmt-nix.flakeModule ];

        # A temporary measure until the packages are all supported properly.
        # In another flake, when you use cl-nix-lite via flake-parts,
        # configure the cl-nix-lite module like so:
        #   cl-nix-lite = {
        #     enable = true;
        #     setPkgs = true;
        #     packages = inputs.miser.overlays.cl-nix-lite;
        #   };
        flake.overlays.cl-nix-lite = import ./nix/patched-packages.nix;
        perSystem =
          {
            config,
            self',
            inputs',
            pkgs,
            lib,
            system,
            ...
          }:
          {
            treefmt.programs.nixfmt.enable = true;
            treefmt.programs.nixfmt.strict = true;

            packages.miser = (miser-for pkgs pkgs).miser;
            packages.miser-asdf = (miser-for pkgs pkgs).miser-asdf;
          };

        flake.packages = withSystems [ "x86_64-linux" "aarch64-linux" ](
          { pkgs, config, ... }: {
            miser-static = (miser-for pkgs pkgs.pkgsStatic).miser;
            miser-asdf-static = (miser-for pkgs pkgs.pkgsStatic).miser-asdf;
          }
        );
      }
    );
}
