{ inputs, ... }:

let
  # The NixOS module which registers Simula as a session of the display managers
  # (ly, LightDM, GDM, SDDM, ...)
  simula-module =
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
in

{
  flake.nixosModules.simula = simula-module;
  flake.nixosModules.default = simula-module;

  perSystem =
    { pkgs, ... }:
    {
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
    };
}
