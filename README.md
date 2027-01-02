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
- The headset is operated with the keyboard of the PC alone: the direction of the head works as the mouse. The
  controllers and hand tracking are not used.
- OpenXR runtimes other than WiVRn are to be supported as well (none is verified yet; see Not done).

### Roadmap

The aim is to bring this fork to a level at which it can be merged into SimulaVR/Simula. Whether it is merged is up to
SimulaVR, and the development goes on whatever they decide. The first milestone is that the maintainer can use Simula in
a headset by themselves. Each phase is developed on its own topic branch. The phases which are done come first, and then
the ones which are not.

#### Done

1. **Foundation**

   - [x] Remove the `tenpo` scaffold.
   - [x] The `Simula` root node, and the build, Nix, Justfile and smoke tests around it.
   - [x] OpenXR initialization, and the desktop `PancakeCamera` for non-VR runs.
   - [x] The game is built and exported with Nix (`nix build`), and the exported game runs.
     (Original: `Simula.hs`, `VR.hs`, `PancakeCamera.hs`)

1. **Window surface**

   - [x] A surface that shows a window: a quad in front of the player, which shows the content of the window. It started
     with a dummy checkerboard, which the content of Wayland clients has replaced.
   - [x] Verify on a headset that the window is seen in front of the player.
   - Not in this phase: the damage regions and the Wayland surfaces of `CanvasSurface`, and `CanvasAR` (the camera
     passthrough).
     (Original: `CanvasBase.hs`, `CanvasSurface.hs`, `CanvasAR.hs`)

1. **Wayland integration**

   - [x] The compositor (`Simula.Wayland`): the windows of Wayland clients are shown on quads in the room. The pixels of a
     client in shared memory are copied into Vulkan images on the GPU of Godot, and the DMA-BUFs of a client which draws
     with a GPU are imported as images, so that Godot samples them as `Texture2DRD`.
   - [x] The pointer is the ray which goes straight ahead from the camera, which takes the point of view of the head, and a
     small ball in the room shows where it ends. The keyboard of the PC goes to the window with the focus, which is the
     window the pointer enters (the focus stays where it is when the pointer leaves every window). The mouse of the PC is not
     used.
   - [x] Verify on a headset: that the windows are seen, and that the pointer (the head) and the keyboard work while the
     headset is worn.
   - [x] The popups (menus, tooltips) and the subsurfaces of a window, which are shown on quads of their own in front of
     the quad of the window, where the client puts them. The pointer points at them as at a window, and the window they
     are on has the keyboard focus. A subsurface which its client puts below its parent is
     drawn in front of it all the same, and a popup is not moved to keep it inside of the screen.
   - [x] The layer shell (`wlr-layer-shell`), which launchers such as `fuzzel`, bars and notifications need. There is no
     screen in the room to put them at the edge of, so a layer surface is shown like a window, as large as the client
     asks for (a direction it asks 0 for is as large as the output, 1920x1080). The surfaces of the layers which
     `_followLayers` of the configuration names (`Bottom`, `Top` and `Overlay` by default) follow the head, a little behind
     it, like the visor of a helmet, and go where their anchors say in a view which is `_followView._width` wide and `_followView._height` high (a surface anchored to both sides, which asks for a width of 0, is as wide as the view): a bar anchored to the
     top is at the top of the view, one anchored to the bottom at the bottom. The surfaces of the other layers are put in
     front of the player once, like a window. The margins and the exclusive
     zones have no effect. A layer surface which wants the keyboard gets the focus, which goes back to the window which
     had it before when the surface goes (the binding of `TerminateWindow` closes it).
   - [x] `wp_viewporter`: a client which says how large a surface is with `wp_viewport.set_destination` is shown at that size,
     whatever its buffer is (Firefox does so for what it draws with a GPU, which is four times as large as the window at a
     `_outputScale` of 4). The source rectangle (`set_source`) is not used: the whole buffer is shown. The log says the
     size which a client gave, when it is not what the buffer and its scale make.
   - [x] The keys of the compositor, which are the bindings of `_keyBindings` of the configuration (see below), and the
     key which captures the mouse.
   - [x] While the mouse is captured, the compositor which the game runs under is kept from taking its own shortcuts
     (`keyboard-shortcuts-inhibit`; the game has to be a Wayland client), and the variables which `_hiddenEnvironment` of the
     configuration names are taken out of the environment of the programs which Simula starts, so that a bar does not show
     the workspaces of the Hyprland or the sway which Simula runs under (see "Configuration").
   - Not in this phase: X11 clients (they have a phase of their own, below), and the clipboard (it has a phase of its own, below).
     (Original: `SimulaServer.hs`, `SimulaViewSprite.hs`, `Types.hs`)

   Keys of the compositor, on the physical keyboard of the PC; no client hears of them. The bindings are those of
   `_keyBindings` of the configuration, and they work only while the mouse is captured, so that the keys of a window of
   the desktop are left alone. On the headless display server (a tty, say) there is no desktop, so the mouse is captured from the start and they work at once. A binding is the modifiers (`Modifier.Meta`, `Shift`, `Alt` or `Ctrl`), the name of a key
   (`"KEY_SLASH"`) and an action (`Action.TerminateWindow`); the modifiers and the actions are Dhall unions, so a name
   which does not exist is an error of types. Only the actions which are done can be named:

   | Action | Key by default | Does |
   | --- | --- | --- |
   | `TerminateWindow` | `Super` + `Backspace` | Asks the client of the window with the focus to close it |
   | `Shell` | `Super` + `/` (`foot`, a terminal) | Runs a command of the shell (`sh -c`), like `Action.Shell "firefox -new-window"`, on the compositor and in the working directory; the variables which `_hiddenEnvironment` names are taken out of its environment (see "Configuration") |
   | `Click Button` | `Super` + `Enter` (`Button.Left`), with `Shift` (`Button.Right`) or `Ctrl` (`Button.Middle`) | Presses the button of the pointer, and lets it go at once |
   | `Hold Button` | `Super` + `Space` (`Button.Left`) | Holds the button down, to drag or to select (see `_holdBehavior`) |
   | `Scroll Direction` | `Super` + `PageUp` (`Direction.Up`), `PageDown` (`Direction.Down`) | Turns the wheel by a step; `Direction.Left` and `Direction.Right` scroll sideways |
   | `MoveWindow` | `Super` + `M` | Holds the window under the pointer, which goes where the head points, turned to face you, at the same distance from you (see `_holdBehavior`) |
   | `ScaleWindow Scale` | `Super` + `=` (`Scale.Larger`), `-` (`Scale.Smaller`) | Asks the client of the window under the pointer to draw it a tenth larger or smaller, between a quarter and four times the size it had at the start (see below) |
   | `Quit` | `Super` + `Shift` + `Escape` | Quits Simula at once, with the exit code 0, without asking |

   `ScaleWindow` changes the size which the client is asked to draw its window at (`xdg_toplevel` configure), counted from the
   size of the window at the start, in the units of the surface (pixels divided by the scale of the output). A window is
   shown a millimeter wide for every unit it is wide, whatever its scale is, so it becomes larger in the room by as much as
   its size is changed (a terminal shows more rows and columns; its characters do not grow). A client which
   does not do as it is asked (a dialog of a fixed size, for instance) is shown larger or smaller by the same amount, with the
   units it has. A client which keeps to whole cells is shown in between. The scale which the client is told of (HiDPI) is not
   changed. Popups, subsurfaces and layer surfaces are not moved or scaled. The pointer is the head, so the mouse of the PC does nothing; without a headset,
   the pointer follows the camera which `SIMULA_DEBUG=head-yaw` and its like move.

   The key which captures the mouse, or gives it back, is the same for everyone and is not in the configuration: `Super` +
   `Alt` + `F12`. It works whether the mouse is captured or not (it is captured by default while the headset is worn, and on
   the headless display server).
   The modifier keys themselves still go to the focused client, and a binding must have exactly the modifiers it names.

   While the mouse is captured, the compositor which the game runs under is asked to leave its own shortcuts alone
   (`keyboard-shortcuts-inhibit`), so that `Super` with the mouse is not taken by it (Hyprland moves a window with `Super`
   and the left button, by default). That works only if the game is a Wayland client, which it is when
   the plugin chooses the Wayland display server because a compositor answers (see "Running without a host compositor"
   below); with `--display-driver x11` the game is an X11 client (XWayland), and the log says which it is.

   A captured mouse cannot leave the window of the game, so the window must have the focus of the PC. `SIMULA_DEBUG`
   is the one variable of the environment for debugging: a list of entries which are separated by commas, like `SIMULA_DEBUG=keys,head-yaw`. An entry is a name, or `name=value`; a value cannot hold a comma, so a list in a value is separated by plus signs (`bench-scales=1+2+4`). `keys`
   tells in the log of every key which the engine hands over, and of every key which libinput reads from a seat (on the
   headless display server), to find out what a keyboard or an input method makes of the keys. `button=1.5+4` presses the left button 1.5 seconds after the pointer first enters a window and lets go of it 4 seconds after that, as if its key were held, to try a drag without a keyboard. `head-yaw`, `head-pitch` and `head-walk` move the camera of the window by itself (not while a headset runs), to
   watch what follows the head, and to point with it. `perf` tells in the log, once a second, what the compositor costs: the frames (the average
   and the worst time, and the rate), what the compositor does in a frame, showing a window, the copies of pixels through
   the CPU (the time and the megabytes), and the DMA-BUFs shown without a copy; every line says the scale of the output. `dmabuf=copy`
   makes every DMA-BUF be copied through the CPU, to find out whether the import of the GPU is at fault. The pixels of a window are written by the CPU into images in memory of the system, and the GPU copies what changed into a texture of the window in memory of the GPU, which is what is drawn: a window of a client which is large (a high `_outputScale`) is slow to draw when the GPU has to read it through the bus. `upload=direct` draws the images as they are, to compare. `memory=device` puts the images themselves in the part of the memory of the GPU which the CPU can write, if there is some (a few hundred MiB without a resizable BAR), to compare. `smoke` builds the scene without a headset, checks it and quits (`just smoke`), and `bench` runs the benchmark by itself (see `just bench`). A name which is not known, or a value which is not, is told of in the log. The variables of earlier versions (`SIMULA_DMABUF`, `SIMULA_WINDOW_UPLOAD`, `SIMULA_WINDOW_MEMORY`, `SIMULA_SMOKE`, `SIMULA_BENCH` and `SIMULA_BENCH_*`) are not read any more.

1. **Other features**

   - [x] The configuration file `config.dhall` (see Configuration): it is read from `$XDG_CONFIG_HOME/Simula`, made with
     the defaults when there is none, and has only the fields which have an effect: the key bindings, the working
     directory of the programs which `Shell` runs, the layers which follow the head, the size of the view, what the
     keys which hold do, and the passthrough. The unions it uses (`Modifier`, `Action`, `Button`, `Direction`, `Scale`, `HoldBehavior` and
     `Layer`) are defined by Simula, so the file does not write them.
   - [x] `SIMULA_DEBUG`, the one variable of the environment for debugging (`keys`, `perf`, `button`, `head-yaw`, `head-pitch`,
     `head-walk`, `inject-keys=PATH`, `dmabuf=copy`, `upload=direct`, `memory=device`, `smoke` and `bench`).
     `inject-keys=PATH` hands the keys which the lines of a file give (`<evdev code> <1|0>`, added while the game runs) to the
     compositor as a keyboard would, so that the end-to-end tests type without a seat; `keys` also tells of the keyboard focus.

1. **Head pointer and keyboard operation** (in place of the VR input of the original: the controllers and hand tracking
   are not used)

   - [x] The pointer is the ray which goes straight ahead from the head, in place of the mouse of the PC; the ball shows
     where it ends. The window it enters has the keyboard focus, as in i3wm.
   - [x] Clicks and scrolling as actions of `_keyBindings`: the left, the middle and the right button, and the wheel.
     `Hold` holds a button down, while its key is down or from one press to the next (`_holdBehavior`).
   - [x] Moving and scaling the windows as actions of `_keyBindings`, in place of the gestures of the mouse.
   - [x] Verify by hand on a headset that the pointer, the clicks and the moving and scaling of the windows work.

1. **Clipboard**

   - [x] Copying and pasting between the clients of Simula: the compositor obeys the request of a client to set the
     selection, so what one client copies is pasted by another.
   - [x] Copying and pasting of text between the clients and the PC (the compositor which the game runs under): a copy of
     a client with text is put in the clipboard of the PC through Godot, and the clipboard of the PC is looked at four
     times a second, and a text which it has is offered to the clients as a copy of the compositor. Text only (up to
     4 MiB), not images or files, and only the clipboard, not the primary selection. The PC tells Godot of a copy only
     while the window of the game has the focus of the PC.
   - [x] Verify by hand on a headset that copying and pasting work, between the clients and with the PC.

1. **Resolution and scale**

   - [x] HiDPI: the clients are told the scale of the output (`_outputScale`), so that what they draw is sharp in the headset.
   - [x] The default resolution of a window (`_defaultWindowResolution`): a window starts at that size, which the compositor
     answers the first commit of a toplevel with, in the units of the surface. Without it, the client chooses the size of its
     window (0 by 0). Popups, subsurfaces and layer surfaces are not given it; the windows of X11 clients are, except those which the window manager leaves alone (menus).
   - [x] The default scale of a window (`_defaultWindowScale`): a window is shown that many times larger in the room from the
     start, with the same pixels. The popups and subsurfaces on it are as large as it is. The scale of the keys of
     `ScaleWindow` goes on from there. The output is fixed at 1920x1080.

1. **Running without a host compositor** (Running Simula on a tty, with no desktop under it)

   - [x] The plugin chooses the display server at start, before Godot creates one (`exportExtensionEarly` of `gdext`): the
     Wayland display server if a compositor answers, else X11 if `DISPLAY` is set, else the headless one. It is written to
     `display/display_server/driver.linuxbsd` at every start, and a `--display-driver` on the command line still wins.
   - [x] The Godot of `flake.nix` (and its export template) is patched (`patches/godot-4.7-windowless-headless.patch`), so
     that the headless display server takes `--rendering-driver vulkan` and renders without a window. Where Vulkan does not
     start (a build sandbox without a GPU), it falls back to the dummy renderer and says so. The stock Godot cannot do this,
     so the game on the headless display server needs the Godot of the flake.
   - [x] The keyboards of the seat are read with `haskell/hslibinput` (libinput, which opens its devices through libseat:
     logind, seatd or its own embedded seatd, and finds them with udev), as the headless display server hears of no key
     from the engine. A key goes where a key of the engine goes: through the bindings of the compositor, or, if Godot has
     no name for its code, straight to the window with the focus. If no seat can be opened (a session which another
     compositor holds, a sandbox), the log says so and the game goes on without keys, after a wait of at most 5 seconds.
     `HSLIBINPUT_DEBUG` in the environment turns on the log of libseat and libinput.
   - [x] The mouse is captured from the start on the headless display server, as there is no desktop whose keys the game
     would take, so the key bindings work at once. `Action.Quit` (`Super` + `Shift` + `Escape`) quits the game.
   - [x] Verify by hand on a tty: the game starts there with the headset, the shortcuts and `Quit` work with the keyboard
     of the PC, and `just smoke-gpu`, `just bench` and `just test-keys` pass.
   - Not in this phase: the pointers and the other devices of a seat (only the keys are bound; the pointer is the head, so
     the mouse is not needed), the host clipboard (the headless display server has none), and the game on X11, which has
     not been tried.

1. **X11 clients** (`wlr_xwayland`, in the compositor, and not `xwayland-satellite`)

   - [x] `hswlroots` binds `wlr_xwayland` (`Wlroots.Xwayland`). Simula makes it lazily, so the X server (`Xwayland`, which has to
     be in `PATH`) starts when the first X11 client connects to its socket, and the log says the display (`[XWAYLAND]`). The
     programs which Simula starts (`Shell`) get that `DISPLAY`, in the place of the one Simula runs under.
   - [x] The window of an X11 client is shown like a window of a Wayland client: it gets a quad in front of the player when its
     Wayland surface is associated and mapped (a client which has drawn before it was associated and has nothing more to draw,
     a message box, is mapped at once), and it is not put where its X11 coordinates say. The pointer, the keyboard focus, closing
     it (`TerminateWindow`), moving it (`MoveWindow`) and scaling it (`ScaleWindow`, which asks the X server for another size)
     work as for any window. Its DMA-BUFs and shared memory are imported as for any window.
   - [x] A window which the window manager leaves alone (`override_redirect`: menus, tooltips, drop-down lists) is put like a popup
     on the window it is a transient for, else on the window with the keyboard focus, else on the latest window of an X11 client, at the
     position which its client gave it relative to that window (both are in the coordinates of the X screen). It takes the keyboard
     only if its type says it wants it.
   - [x] `_xwayland` of the configuration (on by default) turns all of this off.
   - [x] End-to-end tests (`just test`): `xmessage` shows a window on the X server of the game under `cage`, and nothing is served
     with `_xwayland = False`. By hand with `xev` under `cage`: the window gets `FocusIn`, `EnterNotify` and `MotionNotify` from the
     pointer, and `dmenu` is put on the window of `xmessage`. Key presses to an X11 window were not tried by hand.
   - [x] The clipboard between X11 clients and the others: the X server is given the seat, so what a Wayland client copies is
     pasted by an X11 client, and what an X11 client copies is pasted by a Wayland client and is carried to the PC like any copy
     (text only, as for the others, and the clipboard only, not the primary selection). The window manager of wlroots takes a copy of
     an X11 client only while a window of an X11 client has the keyboard focus (a window which is shown takes it, as does the one
     the pointer enters); a copy of a client which has none is refused, and is not offered again. `xclip` and `wl-copy` copy and paste
     in the end-to-end tests, in both directions, with text which is not ASCII; the copy with the PC was not tried.
   - [x] Drag and drop. A client starts a drag when the button which it is
     pressed with is held down (the action `Hold`; a `Click` lets go at once, so no drag comes of it), and the seat carries it: the window the pointer enters is offered what is
     dragged, and letting the button go drops it there; the client of the drag is told if it was cancelled. The icon which
     the client gives is shown where the pointer is, turned to face the head, and goes when the drag ends (its hotspot is not
     used, so it is centered on the pointer). While it goes on, the keyboard goes to no client (the keys of the compositor still
     work); letting go of the button where no window takes the drop cancels it. A drag of a Wayland client
     onto a window of an X11 client is handed to the X server by wlroots (XDND); this was not tried by hand.
     The end-to-end test drags a text from a client of its own to its own window and reads it there, with and without an icon;
     the left button is pressed and let go of by the game itself (`button=1+3` of `SIMULA_DEBUG`, counted from the first time
     the pointer is over a window).
   - [x] `_defaultWindowResolution` is applied to the windows of X11 clients which the window manager manages: the X server is
     asked for that size when the window is heard of, before it is shown (the size is in pixels of the X screen, which are the units
     of its surface, as X11 stays at a scale of 1). A window which the window manager leaves alone (a menu) is not given it. A client
     may draw less than the window it is given (`xmessage` does), and a client whose hints fix its size was not tried. The zoom of
     `ScaleWindow` counts from that size.
   - [x] A window which the window manager manages but whose type (`_NET_WM_WINDOW_TYPE`) is a menu, a drop-down or pop-up menu, a
     combo box or a tooltip is a popup like one which it leaves alone: it sits on the window it is a transient for, else on the window
     with the keyboard focus, else on the latest window of an X11 client, at the position its client asks for, and takes the keyboard
     only if its type says it wants it. A dialog, and any other type, is a window in front of the player (a dialog is not put on its
     parent). The type is read when the window is heard of; a type which changes later is not looked at.
   - [ ] Verify on a headset (Quest 3 + WiVRn): not done.
   - Not in this phase: a drag which an X11 client starts (wlroots does not carry it to the others), and HiDPI for X11 clients.
     With `_outputScale` above 1 the X screen has the pixels of the output (3840x2160 at 2, 7680x4320 at 4), and the windows of X11
     clients are still drawn at a scale of 1: as large in the room as at 1, and not sharper (looked at with `xmessage` and `xwininfo`
     on `cage`, not on a headset). `Xwayland` has no option for scaling without a window of its own (`-hidpi` is for rootful only,
     see its manual page, version 24.1.15). What is left is to ask the clients to draw larger themselves (`GDK_SCALE`,
     `QT_SCALE_FACTOR`, `Xft.dpi`), which was not tried.
     (Original: `SimulaServer.hs`, with `xwayland-satellite`)

1. **Input methods** (fcitx5 and the like, for the clients of Simula)

   - [x] `text-input-unstable-v3` (what a client says of its text field), `input-method-unstable-v2` (the input method)
     and `virtual-keyboard-unstable-v1` (how the input method hands back the keys which it does not use) are served
     (`Wlroots.InputMethod`), and the compositor stands between the first two (`Simula.Wayland.InputMethod`): a text field of
     the window with the keyboard focus is told to the input method, which grabs the keys, and the text which it
     commits and the text which it is composing go to the field. There is one input method for the seat. The popup of the
     input method (the list of candidates) is shown on the window of the text field, just under the cursor. The log says `[INPUT METHOD]` when
     an input method comes and goes and when a text field is served.
   - [x] The compositor does not take the keys of an input method: they go to the client first, through the input
     method, as a keyboard does (the keys of the bindings of `_keyBindings` are the compositor's, and do not).
   - [x] How to use it: start the input method as a client of Simula, which is told by `WAYLAND_DISPLAY` (the log says it:
     `Run a client with WAYLAND_DISPLAY=...`; a program which `Shell` starts has it). It is tried with fcitx5 (keys which it
     does not use go back to the client, and the text which its Unicode module commits is put in the text field), by the
     end-to-end tests, which run it with a configuration, a session bus and a display of its own. Whether it can run
     beside the fcitx5 of the desktop which Simula runs under, and which the keys of the PC go to first, is not tried.
   - [ ] Verify by hand on a headset: the popup of the input method (its position and size), a Japanese input method
     (SKK, for one), and the key which switches the input method.
   - [ ] The text input of the clients of X11 (XIM) is not carried; only clients of Wayland with `text-input-v3`.

#### Not done

In the order they are to be made.

1. **Other runtimes and clients**

   - [x] Monado in `flake.nix` (that of nixpkgs), and how to start the game on it: `simula-monado-service`, as in the
     original, and the choice of the runtime is left to the OpenXR loader (see "OpenXR runtimes" below).
   - [ ] Verify on OpenXR runtimes other than WiVRn, such as Monado: the same behavior as with WiVRn. Monado has
     been tried only with its simulated headset (`SIMULATED_ENABLE=1`), on which the game starts an OpenXR session, and not
     with a real one.
   - [ ] Verify with the clients which are used every day (a browser, a terminal and an editor), and add them to
     `just smoke-gpu`.

1. **Daily use**

   - [ ] The starting apps, the remappings, the environments and the sensitivity of the mouse, which are the fields of the
     original that are not in the schema until their features are made.
   - [ ] The launcher and the workspaces: a list of the windows, and the focus moved with the keys.

1. **Migration of the configuration**

   - [ ] How to convert a `config.dhall` of the original to the format of this fork (the key bindings are Dhall unions
     here, so a file of the original is not read as it is).

1. **Source of the pointer**

   - [ ] The source of the pointer (the head, the controllers or the hands) can be swapped, so that hand tracking can be
     added later. The hands themselves are left to those who can verify them.

1. **Distribution**

   - [x] The package installs `simula.desktop` (its `Exec` is the `bin/simula` of the package) to `share/applications` and
     `share/wayland-sessions`, and has `passthru.providedSessions = [ "simula" ]`, so that a display manager lists it as a
     session.
   - [x] `nixosModules.simula` offers it to the display managers (ly, LightDM, ...): `programs.simula.enable = true;` installs
     the package (`programs.simula.package` swaps it) and puts it on `services.displayManager.sessionPackages`. Like
     `programs.sway`, it enables polkit and dconf, and Xwayland (`programs.simula.xwayland.enable`, on by default). The
     check `nixos-module` of `nix flake check` builds the session data of ly and LightDM and looks for `simula.desktop`
     with the `Exec` of the package. No display manager was started with it: logging in is not tried.
   - [ ] Be compatible with what `SimulaVR/simula-nixos` expects of the flake of Simula. Its `modules/simula.nix` was read
     (its `flake.nix` and `hosts/` were not). It uses `simula.packages.${system}.default` and expects:
     - `bin/simula`: the package has it.
     - `bin/simula-monado-service`, which it wraps with `cap_sys_nice+ep`: the package has it. The wrapper was not tried.
     - `--local` on both programs, for `simula.runtime.source = "local"` (it runs `${localDir}/result/bin/simula --local`):
       neither takes it. The default, `package`, does not need it.
   - [ ] Run under the session which that module makes (greetd and `startx`, with Monado, whose socket it waits for): not
     tried. What has been verified is WiVRn, and a tty with no compositor.

1. **Later** (not needed by the first milestone above; the scope is decided later)

   - [ ] Controller tracking, pointer, grab and telekinesis, and hand tracking.
     (Original: `SimulaController.hs`, `Input.hs`, `Input/*`, `Pointer.hs`)
   - [ ] The view of the webcam of the headset, screenshots and recording, and the rest of the original features.
   - [ ] Debug HUDs: Monado HUD, profile HUD, memory HUD and damaged regions. Whether they are needed (many assume Monado)
     is decided later.
     (Original: `Debug/*`)

### OpenXR runtimes

Simula does not choose an OpenXR runtime by itself. As with any OpenXR application, the OpenXR loader (the one in Godot)
takes the first of these which it finds:

1. The file which `XR_RUNTIME_JSON` of the environment names.
1. `openxr/1/active_runtime.json` in `$XDG_CONFIG_HOME` (`~/.config` by default).
1. `openxr/1/active_runtime.json` in the directories of `$XDG_CONFIG_DIRS` (`/etc/xdg` by default), and then in `/etc`.

In each directory, a file for the architecture (`active_runtime.x86_64.json`, say) goes before `active_runtime.json`. The
loader does not look at which runtime is running, so the service of the runtime which it takes has to be running.

To run the game on Monado, start its service, and name its runtime:

```sh
nix build .#simula

# Starts the service, and prints the XR_RUNTIME_JSON of its runtime
./result/bin/simula-monado-service &

XR_RUNTIME_JSON=$(nix build .#monado --no-link --print-out-paths)/share/openxr/1/openxr_monado.json ./result/bin/simula
```

To make Monado the runtime of every OpenXR application of the user, make `~/.config/openxr/1/active_runtime.json` a link
to that `openxr_monado.json` (look first whether the file is there: WiVRn, for one, may have put its own). Simula then needs
no variable.

`simula-monado-service` runs the `monado-service` of nixpkgs with the settings of the original for the log, the scale of the
compositor and the pacing of the frames; a variable of the environment which is already set is kept, and the arguments go
to `monado-service`. Unlike the original, it does not kill a `monado-service` which is running, and it writes its log to
the terminal only.

### Testing

| Command | What it runs | Needs |
| --- | --- | --- |
| `just test` | The unit tests of `simula` (the rules of placement, pointing, input and the images) and of `hswlroots` (the bindings, with a client in a thread of its own against a compositor which the test makes) | Nothing |
| `just test` (`simula-e2e`) | The end-to-end tests: the game runs for real on `cage`, a compositor without a screen (`WLR_BACKENDS=headless`), drawing with the Vulkan driver which runs on the CPU (llvmpipe), and `wl-copy` and `wl-paste` copy and paste between clients of Simula (text, text which is not ASCII, a later copy, and text larger than a pipe), and `xmessage` has its window shown by the X server of the game (`Xwayland`), `xclip` and `wl-copy` copy and paste between an X11 client and a Wayland client, a client of its own (`e2e/DndClient.hsc`, which the test builds with hsc2hs, ghc and the scanner of Wayland) drags a text onto its own window, with and without an icon, and a client of its own (`e2e/X11TypeClient.hsc`, built with hsc2hs, ghc and xcb) opens a managed window of the type of a popup, which goes on the window of another client, and of a dialog, which does not, and fcitx5 serves the text field of `foot`: keys which it does not use come back to the client, and a character which its Unicode module commits is put in the field (`e2e/type_keys.py` types the keys into `cage` with a virtual keyboard), and `wev` has its window at the size which `_defaultWindowResolution` names, and is shown at the scale which `_defaultWindowScale` names (the log says so). The copy with the PC is not tested. A test is skipped, with the reason, when `cage`, `wl-clipboard`, `wev`, llvmpipe (for the X11 tests, `Xwayland`, `xmessage`, `xclip` and `xwininfo`; for the tests of the input method, `fcitx5`, `foot`, `python3` and `xkbcli`), the installed plugin (`just build`) or the imported project (`just import`) is missing | `cage`, `wl-clipboard`, `wev`, `Xwayland`, `xmessage`, `xclip`, `xwininfo`, `fcitx5`, `foot`, `python3`, `xkbcli`, `vulkaninfo`, and llvmpipe (all in the development shell, except the driver, which is in Mesa) |
| `just test-keys` | The keys of a keyboard on the headless display server: a keyboard is made with `uinput`, and presses Super, Shift and Escape, which quits the game; the game has to quit with the exit code 0. It is skipped, with the reason, when `/dev/uinput` cannot be written, Python with `evdev` is missing, or no seat can be opened (a session which a compositor holds, a sandbox) | A tty with no compositor running, write access to `/dev/uinput`, and the patched Godot; not run by CI |
| `just smoke` | The game without a window: the nodes of the headset rig and the desktop camera are built | Nothing |
| `just smoke-gpu` | The game with a real GPU, with real Wayland clients (`foot` in shared memory, `vkcube` and `es2gears_wayland` as DMA-BUFs, and both with the DMA-BUFs copied through the CPU): the windows are shown, the log has no errors, and the pictures differ from those without a window and, for the clients which move, from one another; a window which does not move has to say in the log why not | A GPU, and a desktop (it opens a window of the game), or a tty with the Godot of the flake and `GODOT_ARGS="--rendering-driver vulkan"` |
| `just bench` | What the compositor costs at every scale of the output (`_outputScale` 1, 2 and 4), by itself: the game runs with `bench` in `SIMULA_DEBUG`, starts `foot` (once drawing all the time, once printing and then stopping, to tell the cost of copying a window from the cost of showing it, once showing nothing, to tell what the picture holds from how large the window is, and four of them at once, drawing all the time and printing once, to tell what a few large windows cost together) `vkcube` and Chromium (an application window with a square which turns all the time, in a profile which is thrown away, drawn with the GPU and committed with explicit synchronization, as a client of Electron such as Discord does) and Chromium again with a page which draws in bursts, which is started again every few seconds, as it now and then stops drawing right after it starts (a phase in which a client which moves shows no frame of windows for two seconds in a row makes the benchmark fail), puts their windows near, at the usual distance and far in front of the head, and a table of the frames (the average, the slowest and the 95th and 99th percentile of their length), the GPU time of rendering, the copies, and what the garbage collector took and the game allocated is made of its log. After it, a second table tells what the whole run came to: what the runtime system of Haskell counted (the game is given `-T` by the driver) and what the system says of the process (`/proc`: the seconds of the processor, the page faults, how often it was put aside). It runs with a headset which is connected, and nobody has to do anything while it runs. `bench-scales` (`1+2+4`), `bench-xr=off` (without the headset), `bench-vsync=off` and `bench-project` are read from `SIMULA_DEBUG`, and its other entries go to the game. It is `cabal bench`, which needs the plugin to be installed | A GPU, a desktop or a tty, and `foot` and `vkcube` (`vkcube` draws at the size it is given, whatever the scale is) |

The unit tests also run whenever Nix builds the packages, which `nix flake check` and CI do. The end-to-end tests are skipped
in that build, as its sandbox has no `cage`; `nix flake check` runs them in a check of its own, `e2e`, which has `cage`,
`wl-clipboard`, `wev`, `Xwayland`, `xmessage`, `xclip`, `xwininfo`, `fcitx5`, `foot`, `python3`, the plugin of the package and the imported project. `nix flake check` runs `just smoke` as well, in a check of its own,
`smoke`, which has Godot, the plugin of the package and the imported project. `just smoke-gpu`, `just bench` and `just test-keys` are not run by CI;
`just smoke-gpu` and `just bench` need a GPU, and `just test-keys` a tty. None of them runs a headset: what the headset shows, and
the pointer and the keyboard while it is worn, are tried by hand on a Quest 3 with WiVRn.

### Configuration

Simula reads `config.dhall` from `$XDG_CONFIG_HOME/Simula`, which is `~/.config/Simula` when `XDG_CONFIG_HOME` is not
set (or is not an absolute path). When there is no file, Simula makes it with the defaults, and the directory if need be,
and reads it. It never writes a file which is there. The file is readable by its owner only.

While Simula runs, it looks at the file twice a second (by its modification time, so that an editor which saves through
a temporary file is seen too) and reads it again, in a thread of its own (the `async` package), so that the frames do not wait for Dhall, when it has changed. The key bindings, the working directory, the
follow layers and the view, `_holdBehavior` and the default size and scale of a window are taken at once; a window which
is shown keeps the scale it started with. `_outputScale`, `_xwayland` and `_passthrough` are taken at the start only: the
log says so when they change. A file which cannot be read, or has no content that fits, is told of in the log, and what
runs is kept.

The fields are those of the original Simula which have an effect, with some differences, so a `config.dhall` of the
original is not read as it is; see `haskell/simula/test/data/sample-config.dhall` for a file which is read. The key
bindings are made of Dhall unions (see above): `{ _keyModifiers = [ Modifier.Meta ], _key = "KEY_SLASH", _keyAction = Action.Shell "foot" }`
instead of the two texts of the original. Simula defines the unions `Modifier`, `Action`, `Button`, `Direction`, `Scale`, `HoldBehavior` and `Layer` for the file, so the file does not write them (a file which defines its own keeps them). The fields of the original for features which are not made yet (`_backend`,
`_startingApps`, `_mouseSensitivityScaler`, `_keyRemappings`,
`_environmentDefault` and `_scenes`) are not in the schema; a field is added with its feature, and a file which still has
one of them is not read. `_keyBindings` is the only field the file must have. The others are new:

| Field | Type | Meaning |
| --- | --- | --- |
| `_workingDirectory` | `Optional Text` | Where the programs which Simula starts begin. Without it, or with `None Text`, the home directory |
| `_hiddenEnvironment` | `List Text` | The names of the variables of the environment which the programs which Simula starts do not get. A compositor which Simula runs under tells the programs it starts of itself with variables (`HYPRLAND_INSTANCE_SIGNATURE` for Hyprland, `SWAYSOCK` for sway), and a bar which gets them takes Simula for that compositor and shows its workspaces. Simula does not know which variables they are, so it hides only what is listed, and none without it. The file which Simula makes has a comment with the ones which were seen to leak on Hyprland and sway (`HYPRLAND_INSTANCE_SIGNATURE`, `HYPRLAND_CMD`, `SWAYSOCK`, `I3SOCK`). `WAYLAND_DISPLAY` and `DISPLAY` are always Simula's own. It is taken again when the file is read again |
| `_followView` | `{ _height : Double, _width : Double }` | The view which those surfaces are put in, in degrees from its center; the view of a headset is smaller than its field of view. `_height` is the angle to its top and its bottom, where a bar anchored to an edge is put. `_width` is the same to its left and its right; a layer surface anchored to both sides (which asks for a width of 0) is as wide as that view. Both are between 1 and 80. Without it, `{ _height = 15.0, _width = 25.0 }` (both fields must be given) |
| `_holdBehavior` | `HoldBehavior` | What the keys of `Action.Hold` and `Action.MoveWindow` do: `HoldBehavior.WhileHeld` holds while the key is down, and `HoldBehavior.Toggle` holds from one press of the key to the next. Without it, `WhileHeld` |
| `_passthrough` | `Bool` | Experimental. Shows the room through the cameras of the headset, behind the windows, if the OpenXR runtime takes the alpha blend mode (the background of the view of the headset is made see-through). Without it, `False`, which leaves the room black. The lines of the log which start with `[PASSTHROUGH]` say whether the runtime took it |
| `_outputScale` | `Natural` | Experimental. How many pixels the clients draw for every unit of their windows, the same for every window: `1` as it was, `2` twice as sharp with windows as large in the room as before (`wl_output` scale). A whole number from 1 to 4; another is held to the nearest and told of in the log. The windows of X11 clients are not sharper with it (see the phase "X11 clients"). The output is 1920x1080 units, and that many more pixels by the scale. A window has as many times as many pixels in each direction, so it costs more. Without it, `1`. Tried on a Quest 3 with WiVRn: `4` is much sharper than `1` when a window is close, and the pointer and the clicks land where they should |
| `_defaultWindowResolution` | `Optional { _width : Natural, _height : Natural }` | The size which a window starts at, in the units of its surface (its pixels divided by `_outputScale`), like `Some { _width = 900, _height = 900 }`. A client may take another size later. Both sides are between 1 and 16384; a side which is not leaves the size to the client, and the log says so. The original has it as a pair, `Some { _1 = 900, _2 = 900 }`. Without it, or with `None { _width : Natural, _height : Natural }`, the client chooses the size of its window. The lines of the log which start with `[CONFIG]` say the size |
| `_defaultWindowScale` | `Double` | How many times larger than its size a window is shown in the room from the start, with the same pixels: `1.0` as it is, `2.0` twice as large. A number which is more than 0, with no other limit; another is taken to be `1.0`, and the log says so. Only the windows of clients are scaled, and what is on them (popups, subsurfaces) is as large as they are. Scaling a window with its keys (`ScaleWindow`) goes on from there. Without it, `1.0`. The lines of the log which start with `[CONFIG]` say the scale |
| `_xwayland` | `Bool` | Whether the windows of X11 clients are shown: Simula runs an X server (`Xwayland`, which has to be in `PATH`) for them, started when the first connects, and the programs which Simula starts get its `DISPLAY`. Without it, `True`. The lines of the log which start with `[XWAYLAND]` say whether it is served |
| `_followLayers` | `List Layer` | The layers of the layer shell (`Layer.Background`, `Bottom`, `Top`, `Overlay`) whose surfaces follow the head. Without it, `Bottom`, `Top` and `Overlay` |

The file may leave `_workingDirectory` out. To set it, add it to the record:

```dhall
  , _keyBindings = [ ... ]
  , _workingDirectory = Some "~/work"
```

The path is absolute, or starts with `~` for the home directory. A path which is not, and a directory which is not there,
are told of in the log, and the home directory is used. A file which cannot be read, and a file which cannot be made, are told of in the same way, and the
defaults are used in the place of the file: Simula starts anyway. What the configuration comes to is in the lines of the log which start with
`[CONFIG]`.

Every field has an effect. Of
`_keyBindings`, the actions `TerminateWindow`, `Shell`, `Click`, `Hold`, `Scroll`, `MoveWindow`, `ScaleWindow` and `Quit` are done, and they are the only ones which can be
named; a key which does not exist is told of in the log. An action or a modifier
which does not exist is an error of types, and a file with an error is not read at all: the defaults are used in its
place, as with any file which cannot be read.
