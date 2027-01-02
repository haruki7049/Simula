{
  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixpkgs-unstable";
    haskell-flake.url = "github:srid/haskell-flake";
    flake-parts = {
      url = "github:hercules-ci/flake-parts";
      inputs.nixpkgs-lib.follows = "nixpkgs";
    };
    treefmt-nix = {
      url = "github:numtide/treefmt-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # Haskell inputs
    gdext-hs.url = "github:haruki7049/gdext-hs";
    gdext-hs.flake = false;
  };

  outputs =
    inputs:
    inputs.flake-parts.lib.mkFlake { inherit inputs; } {
      systems = [
        "x86_64-linux"
        "aarch64-linux"
      ];

      imports = [
        inputs.treefmt-nix.flakeModule
        inputs.haskell-flake.flakeModule

        # The parts of this flake; `nix/toolchain.nix` has the Godot, tools and libraries they use
        ./nix/treefmt.nix
        ./nix/haskell.nix
        ./nix/monado.nix
        ./nix/packages.nix
        ./nix/e2e.nix
        ./nix/nixos-module.nix
        ./nix/smoke.nix
      ];
    };
}
