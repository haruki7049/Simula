_: {
  perSystem =
    { pkgs, ... }:
    let
      inherit (pkgs) monado;

      # Starts the service of Monado, which the game talks to through the OpenXR runtime of the
      # same package. It has the name which the original Simula gives it, as
      # `SimulaVR/simula-nixos` wraps a program of that name with `cap_sys_nice`.
      simula-monado-service = pkgs.writeShellScriptBin "simula-monado-service" ''
        # The settings of the original. A variable which is already set is kept.
        export XRT_COMPOSITOR_LOG="''${XRT_COMPOSITOR_LOG:-debug}"
        export XRT_COMPOSITOR_SCALE_PERCENTAGE="''${XRT_COMPOSITOR_SCALE_PERCENTAGE:-100}"
        export U_PACING_APP_MIN_TIME_MS="''${U_PACING_APP_MIN_TIME_MS:-10}"
        export U_PACING_COMP_MIN_TIME_MS="''${U_PACING_COMP_MIN_TIME_MS:-10}"
        # Without it, the service quits when its standard input has something to read, or is closed
        export XRT_NO_STDIN="''${XRT_NO_STDIN:-1}"

        # The game leaves the choice of the runtime to the OpenXR loader, so say where this one is
        echo "simula-monado-service: the OpenXR runtime of this service is" >&2
        echo "  XR_RUNTIME_JSON=${monado}/share/openxr/1/openxr_monado.json" >&2

        exec ${monado}/bin/monado-service "$@"
      '';
    in
    {
      packages = {
        inherit monado simula-monado-service;
      };
    };
}
