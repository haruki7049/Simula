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
            nativeBuildInputs = [ FIXED_GODOT ];
          }
          ''
            export HOME=$(mktemp -d)

            # `simula-buildscripts smoke` takes the directory it is started in for the root of the
            # repository
            root=$(mktemp -d)
            mkdir -p $root/godot
            cp -r ${../godot}/. $root/godot
            chmod -R u+w $root/godot
            mkdir -p $root/godot/bin/${platform} $root/godot/.godot
            cp ${config.packages.simula-plugin}/lib/ghc-*/lib/libsimula-plugin.* $root/godot/bin/${platform}/
            echo 'res://simula.gdextension' > $root/godot/.godot/extension_list.cfg
            godot --headless --path $root/godot --import

            cd $root
            ${config.packages.simula-buildscripts}/bin/simula-buildscripts smoke
            touch $out
          '';
    };
}
