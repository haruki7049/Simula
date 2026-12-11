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
      ];

      perSystem =
        {
          config,
          lib,
          pkgs,
          ...
        }:
        let
          gp = pkgs.godotPackages_4_7;
          GODOT = gp.godot;
          GODOT_TEMPLATE = gp.export-template;

          platform = "linux";
          presetName = "Linux";
          exportPath = "bin/simula";

          nativeBuildInputs = [
            GODOT # Godot game engine
            pkgs.nil # Nix LSP
            pkgs.just # Just task runner
            pkgs.pkg-config
            pkgs.wayland-scanner
          ];

          # The Wayland clients which `just smoke-gpu` starts: one which draws in shared
          # memory, one with Vulkan and one with OpenGL ES
          smokeClients = [
            pkgs.foot
            pkgs.vulkan-tools
            pkgs.mesa-demos
          ];

          # What the end-to-end tests of `cabal test` (simula-e2e) need besides the smoke clients:
          # cage is a compositor without a screen (wlroots, headless backend) which the game runs
          # on, and wl-clipboard has wl-copy and wl-paste, the clients which copy and paste
          e2eTools = [
            pkgs.cage
            pkgs.wl-clipboard
          ];

          # C libraries of hswlroots, and of the images which Simula makes with Vulkan
          buildInputs = [
            pkgs.wlroots_0_20
            pkgs.wayland
            pkgs.wayland-protocols # The XML of xdg_shell
            pkgs.wlr-protocols # The XML of the layer shell
            pkgs.libxkbcommon
            pkgs.pixman
            pkgs.vulkan-headers
            pkgs.vulkan-loader
          ];

          # Gives a package the C libraries and tools of hswlroots
          withCLibraries =
            drv:
            drv.overrideAttrs (old: {
              nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ nativeBuildInputs;
              buildInputs = (old.buildInputs or [ ]) ++ buildInputs;
            });

          # The game, exported with the Godot export templates.
          SIMULA_DRV = pkgs.stdenv.mkDerivation {
            name = "simula";
            src = lib.cleanSource ./.;

            # Fixup would strip or patch the exported binaries and break the signature.
            dontFixup = true;

            nativeBuildInputs = [ GODOT ];

            buildPhase = ''
              runHook preBuild

              export HOME=$(mktemp -d)

              # Where Godot looks for the export templates
              templates=$HOME/.local/share/godot/export_templates
              mkdir -p "$(dirname "$templates")"
              ln -s ${GODOT_TEMPLATE}/share/godot/export_templates "$templates"

              project=$(mktemp -d)
              cp -r $src/godot/. $project
              chmod -R u+w $project
              mkdir -p $project/bin/${platform}
              cp ${config.packages.simula}/lib/ghc-*/lib/libsimula-plugin.* $project/bin/${platform}/

              # Import the project; see the comment of `import` in the Justfile.
              mkdir -p $project/.godot
              echo 'res://simula.gdextension' > $project/.godot/extension_list.cfg
              godot --headless --path $project --import
              mkdir -p export/bin
              godot --headless --path $project --export-release ${presetName} $PWD/export/${exportPath}

              runHook postBuild
            '';

            installPhase = ''
              runHook preInstall

              mkdir -p $out
              cp -r export/. $out

              runHook postInstall
            '';
          };
        in
        {
          treefmt = {
            projectRootFile = ".git/config";

            # Nix
            programs.nixfmt.enable = true;

            # Haskell
            programs.ormolu.enable = true;
            programs.cabal-fmt.enable = true;
            programs.hlint.enable = true;

            # GitHub Actions
            programs.actionlint.enable = true;

            # Markdown
            programs.mdformat.enable = true;
            # Keep the YAML front matter of agent skills (SKILL.md) intact
            programs.mdformat.plugins = ps: [ ps.mdformat-frontmatter ];

            # ShellScript
            programs.shellcheck.enable = true;
            programs.shfmt.enable = true;
          };

          haskellProjects.default = {
            basePackages = pkgs.haskell.packages.ghc912;

            packages.gdext.source = inputs.gdext-hs + /packages/gdext;
            settings.gdext.extraBuildDepends = [ GODOT ];
            settings.gdext.custom =
              drv:
              drv.overrideAttrs (old: {
                preBuild = (old.preBuild or "") + ''
                  export HOME=$(mktemp -d);
                '';
              });
            packages.gdext-codegen.source = inputs.gdext-hs + /packages/gdext-codegen;

            # The C libraries and tools which hswlroots, its tests and simula need at build time
            settings.hswlroots.custom = withCLibraries;
            settings.hswlroots-tests.custom = withCLibraries;
            settings.simula.custom = withCLibraries;

            devShell = {
              enable = true;
              hoogle = true;

              tools = hp: {
                hspec-discover = hp.hspec-discover; # Hspec test discover & runner tool
                hsc2hs = hp.hsc2hs;
                hlint = hp.hlint;
              };

              mkShellArgs = {
                nativeBuildInputs = nativeBuildInputs ++ smokeClients ++ e2eTools;
                # wlroots brings wayland-protocols along, but not wlr-protocols
                buildInputs = [ pkgs.wlr-protocols ];
              };
            };
          };

          packages.default = SIMULA_DRV;
        };
    };
}
