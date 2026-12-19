_: {
  perSystem =
    { config, pkgs, ... }:
    let
      toolchain = import ./toolchain.nix { inherit pkgs; };
      inherit (toolchain) FIXED_GODOT e2eTools platform;
    in
    {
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
            cp ${../haskell/simula/e2e/DndClient.hsc} $root/haskell/simula/e2e/DndClient.hsc
            cp ${../haskell/simula/e2e/X11TypeClient.hsc} $root/haskell/simula/e2e/X11TypeClient.hsc
            cp ${../haskell/simula/e2e/type_keys.py} $root/haskell/simula/e2e/type_keys.py
            cp -r ${../godot}/. $root/godot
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
}
