{
  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
    rust-overlay = {
      url = "github:oxalica/rust-overlay";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    # Not following nixpkgs keeps iets cache hits.
    nargs.url = "github:JRMurr/nargs";
  };

  outputs =
    {
      self,
      nixpkgs,
      flake-utils,
      ...
    }@inputs:
    flake-utils.lib.eachDefaultSystem (
      system:
      let
        overlays = [ inputs.rust-overlay.overlays.default ];
        pkgs = import nixpkgs { inherit system overlays; };

        rustToolchain = pkgs.rust-bin.stable.latest.default.override {
          extensions = [
            "rust-src"
            "rust-analyzer"
          ];
        };

        dev = inputs.nargs.lib.mkCli pkgs {
          name = "dev";
          # Relative to the git root, which nargs uses as project root.
          file = "2026/commands.nix";
        };
      in
      {
        formatter = pkgs.nixfmt-rfc-style;
        devShells = {
          default = pkgs.mkShell {
            buildInputs = [
              rustToolchain
              pkgs.aoc-cli
            ];
            # In `packages` so its completions land on XDG_DATA_DIRS.
            packages = [ dev ];
          };
        };
      }
    );
}
