_: {
  perSystem =
    {
      config,
      lib,
      pkgs,
      ...
    }:
    let
      toolchain = import ./toolchain.nix { inherit pkgs; };
      inherit (toolchain)
        FIXED_GODOT
        FIXED_GODOT_TEMPLATE
        platform
        presetName
        exportPath
        ;

      # The game, exported with the Godot export templates.
      simula = pkgs.stdenv.mkDerivation {
        name = "simula";
        src = lib.cleanSource ../.;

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

          # The service of Monado, next to the game as in the original
          ln -s ${config.packages.simula-monado-service}/bin/simula-monado-service $out/bin/simula-monado-service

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
      packages = {
        inherit simula;
        default = simula;
      };
    };
}
