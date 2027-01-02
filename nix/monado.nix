_: {
  perSystem =
    { pkgs, ... }:
    {
      # An OpenXR runtime which the game can be run on; see "OpenXR runtimes" in the README
      packages.monado = pkgs.monado;
    };
}
