## SimulaVR/Simula fork by @haruki7049

This is a fork repository from [SimulaVR/Simula](https://github.com/SimulaVR/Simula). Check it out for the latest
information.

This fork reimplements Simula on Godot 4 (GDExtension) with [gdext-hs](https://github.com/haruki7049/gdext-hs). The
original implementation targets Godot 3 (GDNative) with `SimulaVR/godot-haskell` and lives on the `master` branch.

### Policy

- Behave as much like the original Simula as possible.
- Use the native OpenXR support of Godot 4 instead of the Godot 3 addons `godot-openxr` and `godot-xr-tools`.
- The directory layout of the original is not kept.
- The Wayland compositor is provided by `haskell/hswlroots`, which is developed separately.
- Verify on a real device (WiVRn and Meta Quest 3), and also keep smoke tests.

### Roadmap

Each phase is developed on its own topic branch.

1. **Foundation**
   - [x] Remove the `tenpo` scaffold.
   - [x] The `Simula` root node, and the build, Nix, Justfile and smoke tests around it.
   - [x] OpenXR initialization, and the desktop `PancakeCamera` for non-VR runs.
     (Original: `Simula.hs`, `VR.hs`, `PancakeCamera.hs`)
1. **VR input** (postponed: the windows are called from the keyboard of the PC for now)
   - [ ] Controller tracking, pointer, grab and telekinesis.
   - [ ] Hand tracking.
     (Original: `SimulaController.hs`, `Input.hs`, `Input/*`, `Pointer.hs`)
1. **Window surface**
   - [x] A surface that shows a window: a viewport drawn like a screen, and a quad that shows it. The content is a
     dummy checkerboard, and the Wayland content replaces it in the next phase.
   - [x] Open a window in front of the player with `N`, and close the newest one with `Delete`, on the physical keyboard
     of the PC. The keys work only while the window of the game has the focus.
   - [x] Verify on a headset that the window is seen in front of the player.
   - Not in this phase: the damage regions and the Wayland surfaces of `CanvasSurface`, and `CanvasAR` (the camera
     passthrough).
     (Original: `CanvasBase.hs`, `CanvasSurface.hs`, `CanvasAR.hs`)
1. **Wayland integration** (blocked until `haskell/hswlroots` is ready)
   - [ ] The compositor server and the view sprite.
     (Original: `SimulaServer.hs`, `SimulaViewSprite.hs`, `Types.hs`)
1. **Other features**
   - [ ] Launcher, settings, keyboard and the rest of the original features. The scope is decided later.
1. **Debug HUDs**
   - [ ] Monado HUD, profile HUD, memory HUD and damaged regions. Whether they are needed (many assume Monado) is
     decided later.
     (Original: `Debug/*`)
