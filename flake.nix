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

      # The NixOS module which registers Simula as a session of the display managers
      # (ly, LightDM, GDM, SDDM, ...)
      flake.nixosModules.simula =
        {
          config,
          lib,
          pkgs,
          ...
        }:
        let
          cfg = config.programs.simula;
        in
        {
          options.programs.simula = {
            enable = lib.mkEnableOption "Simula, a VR compositor, as a session of the display managers";

            package = lib.mkOption {
              type = lib.types.package;
              default = inputs.self.packages.${pkgs.stdenv.hostPlatform.system}.simula;
              defaultText = lib.literalExpression "inputs.simula.packages.\${pkgs.stdenv.hostPlatform.system}.simula";
              description = "The Simula package to install and to offer as a session.";
            };

            xwayland.enable = lib.mkEnableOption "Xwayland, which Simula starts for X11 clients" // {
              default = true;
            };
          };

          config = lib.mkIf cfg.enable {
            environment.systemPackages = [ cfg.package ];

            # Puts share/wayland-sessions/simula.desktop of the package on the list of sessions
            services.displayManager.sessionPackages = [ cfg.package ];

            # What the Wayland compositors of nixpkgs (programs.sway, programs.hyprland) enable as well
            security.polkit.enable = true;
            programs.dconf.enable = lib.mkDefault true;
            programs.xwayland.enable = lib.mkIf cfg.xwayland.enable (lib.mkDefault true);
          };
        };

      perSystem =
        {
          config,
          lib,
          pkgs,
          ...
        }:
        let
          patches = [
            ./patches/godot-4.7-windowless-headless.patch
          ];

          gp = pkgs.godotPackages_4_7;
          GODOT = gp.godot;
          FIXED_GODOT = GODOT.overrideAttrs (oldAttrs: {
            inherit patches;
          });
          GODOT_TEMPLATE = gp.export-template;
          FIXED_GODOT_TEMPLATE = GODOT_TEMPLATE.overrideAttrs (oldAttrs: {
            inherit patches;
          });

          platform = "linux";
          presetName = pkgs.stdenv.system;
          exportPath = "bin/simula";

          nativeBuildInputs = [
            FIXED_GODOT # Godot game engine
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

          # What `just bench` starts besides them: a browser, which commits its buffers with explicit
          # synchronization as Electron clients (Discord) do
          benchClients = [ pkgs.chromium ];

          # What the end-to-end tests of `cabal test` (simula-e2e) need besides the smoke clients:
          # cage is a compositor without a screen (wlroots, headless backend) which the game runs
          # on, and wl-clipboard has wl-copy and wl-paste, the clients which copy and paste;
          # Xwayland and xmessage are the X server and the X11 client of the tests of X11
          e2eTools = [
            pkgs.cage
            pkgs.wl-clipboard
            pkgs.wev
            # The X server which Simula starts for X11 clients, and a client of it
            pkgs.xwayland
            pkgs.xmessage
            # Copies and pastes as an X11 client
            pkgs.xclip
            # Lists the windows of the X server and their sizes
            pkgs.xwininfo
            # The input method (fcitx5) and the client with a text field (foot) of the tests of input
            # methods, and what types keys into cage for them (`e2e/type_keys.py`: Python, and xkbcli of
            # libxkbcommon, which makes the keymap)
            pkgs.fcitx5
            pkgs.foot
            pkgs.python3
            pkgs.libxkbcommon
          ];

          # What `just test-keys` needs: Python with evdev, which makes a keyboard with uinput
          keyTools = [ (pkgs.python3.withPackages (ps: [ ps.evdev ])) ];

          # C libraries
          buildInputs = [
            pkgs.wlroots_0_20
            pkgs.wayland
            pkgs.wayland-protocols # The XML of xdg_shell
            pkgs.wlr-protocols # The XML of the layer shell
            pkgs.libxkbcommon
            pkgs.pixman
            pkgs.vulkan-headers
            pkgs.vulkan-loader
            pkgs.libinput
            pkgs.seatd
            pkgs.udev
          ];

          # Gives a package the C libraries and tools of hswlroots
          withCLibraries =
            drv:
            drv.overrideAttrs (old: {
              nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ nativeBuildInputs;
              buildInputs = (old.buildInputs or [ ]) ++ buildInputs;
            });

          # The game, exported with the Godot export templates.
          simula = pkgs.stdenv.mkDerivation {
            name = "simula";
            src = lib.cleanSource ./.;

            # Fixup would strip or patch the exported binaries and break the signature.
            dontFixup = true;

            nativeBuildInputs = [ FIXED_GODOT ];

            postPatch = ''
              substituteInPlace godot/simula.desktop \
                --replace-fail "/usr/local/bin" "$out/bin"
            '';

            buildPhase = ''
              runHook preBuild

              export HOME=$(mktemp -d)

              # Where Godot looks for the export templates
              templates=$HOME/.local/share/godot/export_templates
              mkdir -p "$(dirname "$templates")"
              ln -s ${FIXED_GODOT_TEMPLATE}/share/godot/export_templates "$templates"

              project=$(mktemp -d)
              cp -r $src/godot/. $project
              chmod -R u+w $project
              mkdir -p $project/bin/${platform}
              cp ${config.packages.simula-plugin}/lib/ghc-*/lib/libsimula-plugin.* $project/bin/${platform}/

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

              # Install .desktop file to share/applications (as a desktop application)
              mkdir -p $out/share/applications
              cp godot/simula.desktop $out/share/applications

              # Install .desktop (XDG desktop) file to share/wayland-sessions (as a Wayland compositor)
              mkdir -p $out/share/wayland-sessions
              cp godot/simula.desktop $out/share/wayland-sessions

              # Install .target (Systemd target) file to share/systemd/user and lib/systemd/user (as a Wayland compositor)
              mkdir -p $out/lib/systemd/
              mkdir -p $out/share/systemd/user
              cp godot/assets/systemd/simula-session.target $out/share/systemd/user
              ln -s $out/share/systemd/user $out/lib/systemd/user

              runHook postInstall
            '';

            passthru.providedSessions = [ "simula" ];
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

            # Python: ruff-check (which fixes) runs before ruff-format, as ruff recommends
            programs.ruff-check.enable = true;
            programs.ruff-format.enable = true;
            settings.formatter.ruff-check.priority = 1;
            settings.formatter.ruff-format.priority = 2;
          };

          haskellProjects.default = {
            # cabal2nix has no name for the pkg-config module libseat, which seatd provides, nor
            # for gbm, which the benchmark of the pixel copies of hswlroots-tests uses (libgbm)
            basePackages = pkgs.haskell.packages.ghc912.extend (
              _self: _super: {
                libseat = pkgs.seatd;
                gbm = pkgs.libgbm;
              }
            );

            packages.gdext.source = inputs.gdext-hs + /packages/gdext;
            settings.gdext.extraBuildDepends = [ FIXED_GODOT ];
            settings.gdext.custom =
              drv:
              drv.overrideAttrs (old: {
                preBuild = (old.preBuild or "") + ''
                  export HOME=$(mktemp -d);
                '';
              });
            packages.gdext-codegen.source = inputs.gdext-hs + /packages/gdext-codegen;

            # The C libraries and tools which hswlroots, its tests and simula need at build time
            settings.hslibinput.custom = withCLibraries;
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
                nativeBuildInputs = nativeBuildInputs ++ smokeClients ++ benchClients ++ e2eTools ++ keyTools;
                # wlroots brings wayland-protocols along, but not wlr-protocols
                buildInputs = [ pkgs.wlr-protocols ];
              };
            };
          };

          packages = {
            inherit simula;
            default = simula;
          };

          # The module `nixosModules.simula` on NixOS with each display manager: the session
          # which the display manager lists has to be Simula, and its `Exec` has to be the
          # binary of the package. Nothing is started; only the session data is built.
          checks.nixos-module =
            let
              withDisplayManager =
                name: dm:
                let
                  system = inputs.nixpkgs.lib.nixosSystem {
                    modules = [
                      inputs.self.nixosModules.simula
                      dm
                      {
                        nixpkgs.hostPlatform = pkgs.stdenv.hostPlatform.system;
                        programs.simula.enable = true;
                        boot.loader.grub.enable = false;
                        fileSystems."/" = {
                          device = "none";
                          fsType = "tmpfs";
                        };
                        system.stateVersion = "26.05";
                      }
                    ];
                  };
                  desktops = system.config.services.displayManager.sessionData.desktops;
                  package = system.config.programs.simula.package;
                in
                ''
                  echo "checking ${name}"
                  desktop=${desktops}/share/wayland-sessions/simula.desktop
                  test -f "$desktop"
                  grep -Fx "Exec=${package}/bin/simula" "$desktop"
                '';
            in
            pkgs.runCommand "simula-nixos-module" { } ''
              ${withDisplayManager "ly" { services.displayManager.ly.enable = true; }}
              ${withDisplayManager "lightdm" { services.xserver.displayManager.lightdm.enable = true; }}
              touch $out
            '';

          # The end-to-end tests (`simula-e2e`), run by `nix flake check`. The package of simula
          # runs them as well, but its sandbox has neither the plugin nor the project which the
          # game needs, so there they are skipped; here the plugin is the one of the package,
          # and the project is imported as `simula-plugin` does.
          checks.e2e =
            let
              # The executable of the test-suite, which the package builds but does not install
              simulaE2e = pkgs.haskell.lib.compose.overrideCabal (old: {
                doCheck = true;
                postInstall = (old.postInstall or "") + ''
                  install -Dm755 "$(find dist -type f -name simula-e2e -perm -u+x | head -n 1)" $out/bin/simula-e2e
                '';
              }) config.packages.simula-plugin;
            in
            pkgs.runCommand "simula-e2e"
              {
                nativeBuildInputs = [
                  FIXED_GODOT
                  pkgs.vulkan-tools
                  # What builds the clients of the tests (`e2e/DndClient.hsc`, `e2e/X11TypeClient.hsc`):
                  # ghc and hsc2hs, which comes with it, and a C compiler for the stubs of capi
                  pkgs.haskell.packages.ghc912.ghc
                  pkgs.gcc
                  pkgs.pkg-config
                  pkgs.wayland-scanner
                ]
                ++ e2eTools;
                buildInputs = [
                  pkgs.wayland
                  pkgs.wayland-protocols
                  # For the client of the tests of the types of X11 windows (`e2e/X11TypeClient.hsc`)
                  pkgs.libxcb
                ];
                # The Vulkan driver which runs on the CPU; the test looks for it with `vulkaninfo`
                VK_DRIVER_FILES = "${pkgs.mesa}/share/vulkan/icd.d/lvp_icd.${pkgs.stdenv.hostPlatform.uname.processor}.json";
              }
              ''
                export HOME=$(mktemp -d)
                # The sandbox has no locale, and a test copies text which is not ASCII
                export LANG=C.UTF-8

                # The test takes the root of the repository for `../..` of its directory
                root=$(mktemp -d)
                mkdir -p $root/haskell/simula/e2e $root/godot
                cp ${./haskell/simula/e2e/DndClient.hsc} $root/haskell/simula/e2e/DndClient.hsc
                cp ${./haskell/simula/e2e/X11TypeClient.hsc} $root/haskell/simula/e2e/X11TypeClient.hsc
                cp ${./haskell/simula/e2e/type_keys.py} $root/haskell/simula/e2e/type_keys.py
                cp -r ${./godot}/. $root/godot
                chmod -R u+w $root/godot
                mkdir -p $root/godot/bin/${platform} $root/godot/.godot
                cp ${config.packages.simula-plugin}/lib/ghc-*/lib/libsimula-plugin.* $root/godot/bin/${platform}/
                echo 'res://simula.gdextension' > $root/godot/.godot/extension_list.cfg
                godot --headless --path $root/godot --import

                cd $root/haskell/simula
                ${simulaE2e}/bin/simula-e2e
                touch $out
              '';
        };
    };
}
