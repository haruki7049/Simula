# The toolchain of the game and its tests: the patched Godot, the tools which the tests and
# benchmarks start, and the C libraries of hswlroots.
# It is a function of `pkgs`, not a module, as it is used inside `perSystem`.
{ pkgs }:

let
  patches = [
    ../patches/godot-4.7-windowless-headless.patch
  ];

  gp = pkgs.godotPackages_4_7;
  GODOT = gp.godot;
  GODOT_TEMPLATE = gp.export-template;

  nativeBuildInputs = [
    FIXED_GODOT # Godot game engine
    pkgs.nil # Nix LSP
    pkgs.just # Just task runner
    pkgs.pkg-config
    pkgs.wayland-scanner
  ];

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

  FIXED_GODOT = GODOT.overrideAttrs (oldAttrs: {
    inherit patches;
  });
in
{
  inherit FIXED_GODOT nativeBuildInputs buildInputs;

  FIXED_GODOT_TEMPLATE = GODOT_TEMPLATE.overrideAttrs (oldAttrs: {
    inherit patches;
  });

  platform = "linux";
  presetName = pkgs.stdenv.system;
  exportPath = "bin/simula";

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

  # Gives a package the C libraries and tools of hswlroots
  withCLibraries =
    drv:
    drv.overrideAttrs (old: {
      nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ nativeBuildInputs;
      buildInputs = (old.buildInputs or [ ]) ++ buildInputs;
    });
}
