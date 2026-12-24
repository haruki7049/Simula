_: {
  perSystem =
    { config, pkgs, ... }:
    let
      toolchain = import ./toolchain.nix { inherit pkgs; };
      inherit (toolchain) FIXED_GODOT platform;
    in
    {
      # The smoke test (`just smoke`), run by `nix flake check`: the game starts without a headset
      # or a window, builds its scene, and checks it. It needs nothing but Godot and the plugin of
      # the package, so it runs in the sandbox, which has no GPU and no desktop.
      checks.smoke =
        pkgs.runCommand "simula-smoke"
          {
            nativeBuildInputs = [
              FIXED_GODOT
              pkgs.python3
            ];
          }
          ''
            export HOME=$(mktemp -d)

            # `scripts/smoke.py` takes the root of the repository for `..` of its directory
            root=$(mktemp -d)
            mkdir -p $root/scripts $root/godot
            cp ${../scripts/smoke.py} $root/scripts/smoke.py
            cp -r ${../godot}/. $root/godot
            chmod -R u+w $root/godot
            mkdir -p $root/godot/bin/${platform} $root/godot/.godot
            cp ${config.packages.simula-plugin}/lib/ghc-*/lib/libsimula-plugin.* $root/godot/bin/${platform}/
            echo 'res://simula.gdextension' > $root/godot/.godot/extension_list.cfg
            godot --headless --path $root/godot --import

            python3 $root/scripts/smoke.py
            touch $out
          '';
    };
}
