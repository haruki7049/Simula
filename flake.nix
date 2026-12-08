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
        "aarch64-darwin"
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

          platform = if pkgs.stdenv.hostPlatform.isDarwin then "macos" else "linux";
          isDarwin = pkgs.stdenv.hostPlatform.isDarwin;
          presetName = if isDarwin then "macOS" else "Linux";
          exportPath = if isDarwin then "simula.app" else "bin/simula";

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

          # C libraries of hswlroots, and of the images which Simula makes with Vulkan
          buildInputs = [
            pkgs.wlroots_0_20
            pkgs.wayland
            pkgs.wayland-protocols # The XML of xdg_shell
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

            nativeBuildInputs = [
              GODOT
            ]
            # Godot signs the exported bundle with codesign
            ++ lib.optional isDarwin pkgs.darwin.sigtool;

            buildPhase = ''
              runHook preBuild

              export HOME=$(mktemp -d)

              # Where Godot looks for the export templates
              templates=${
                if isDarwin then "$HOME/Library/Application\\ Support/Godot" else "$HOME/.local/share/godot"
              }/export_templates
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
              ${lib.optionalString isDarwin ''
                # Godot calls codesign with flags that sigtool lacks; sign in installPhase instead.
                sed -i 's/^application\/bundle_identifier=.*/&\ncodesign\/codesign=0/' $project/export_presets.cfg
              ''}
              mkdir -p export/bin
              godot --headless --path $project --export-release ${presetName} $PWD/export/${exportPath}

              runHook postBuild
            '';

            installPhase = ''
              runHook preInstall

              mkdir -p $out
              cp -r export/. $out
              ${lib.optionalString isDarwin ''
                # Sign ad hoc, which arm64 macOS requires of every executable and library.
                export CODESIGN_ALLOCATE=${pkgs.cctools}/bin/codesign_allocate
                codesign -f -s - $out/simula.app/Contents/Frameworks/libsimula-plugin.dylib
                codesign -f -s - $out/simula.app
                # Not a symlink: the executable finds its .pck through its own path.
                # Godot of nixpkgs crashes on macOS with the default Metal renderer; see `renderer` in the Justfile.
                printf '#!/bin/sh\nexec %s/simula.app/Contents/MacOS/simula --rendering-driver opengl3 "$@"\n' $out > $out/bin/simula
                chmod +x $out/bin/simula
              ''}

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
                nativeBuildInputs = nativeBuildInputs ++ smokeClients;
              };
            };
          };

          packages.default = SIMULA_DRV;
        };
    };
}
