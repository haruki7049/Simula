{ inputs, ... }:
{
  perSystem =
    { pkgs, ... }:
    let
      toolchain = import ./toolchain.nix { inherit pkgs; };
    in
    {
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
        settings.gdext.extraBuildDepends = [ toolchain.FIXED_GODOT ];
        settings.gdext.custom =
          drv:
          drv.overrideAttrs (old: {
            preBuild = (old.preBuild or "") + ''
              export HOME=$(mktemp -d);
            '';
          });
        packages.gdext-codegen.source = inputs.gdext-hs + /packages/gdext-codegen;

        # The C libraries and tools which hswlroots, its tests and simula need at build time
        settings.hslibinput.custom = toolchain.withCLibraries;
        settings.hswlroots.custom = toolchain.withCLibraries;
        settings.hswlroots-tests.custom = toolchain.withCLibraries;
        settings.simula.custom = toolchain.withCLibraries;

        devShell = {
          enable = true;
          hoogle = true;

          tools = hp: {
            hspec-discover = hp.hspec-discover; # Hspec test discover & runner tool
            hsc2hs = hp.hsc2hs;
            hlint = hp.hlint;
          };

          mkShellArgs = {
            nativeBuildInputs =
              toolchain.nativeBuildInputs
              ++ toolchain.smokeClients
              ++ toolchain.benchClients
              ++ toolchain.e2eTools
              ++ toolchain.keyTools;
            # wlroots brings wayland-protocols along, but not wlr-protocols
            buildInputs = [ pkgs.wlr-protocols ];
          };
        };
      };
    };
}
