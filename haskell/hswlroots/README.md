# hswlroots

Haskell bindings to [wlroots](https://gitlab.freedesktop.org/wlroots/wlroots)
0.20, the library for building Wayland compositors.

The bindings cover what a compositor needs to show the windows of clients and to
feed input to them, without any display or input devices of its own. That is the
case of a compositor embedded in another program, such as a game: it shows the
buffers of the clients itself, so it has no renderer of wlroots, and its only
output is a virtual one which tells the clients how large the screen is.

| Module | Covers |
| ------------------- | ------------------------------------------------------------------------- |
| `Wlroots.Wayland` | The display, its event loop and sockets, and listeners on signals |
| `Wlroots.Render` | The pixman renderer, which draws with the CPU (not needed without a renderer) |
| `Wlroots.Compositor`| `wl_compositor`, `wl_subcompositor`, `wl_data_device_manager`, surfaces, subsurfaces and the tree of a surface |
| `Wlroots.XdgShell` | `xdg_shell`, its toplevel windows (app id, geometry, hit testing) and popups |
| `Wlroots.Seat` | The seat, the pointer, a keyboard which the compositor itself drives, the cursor which a client asks for, and the selection (the clipboard), with its text read from and offered to the clients |
| `Wlroots.Buffer` | The buffers of the clients: shared memory (copying of pixels and of the damaged box), DMA-BUFs (file descriptors, planes, fences, copying), and locking |
| `Wlroots.Output` | The headless backend, and a virtual output which gives the clients a `wl_output`, with its size and its scale |

Everything else of wlroots (the other backends, the scene graph, and the other
protocols) is not bound yet.

## Using it

Every function works in any `MonadIO`, such as `IO` or the `GodotM` of `gdext`.
A listener runs in the monad of the caller of `listen`, which has to be a
`MonadUnliftIO`.

```haskell
display <- displayCreate
renderer <- pixmanRendererCreate
_ <- rendererInitWlDisplay renderer display
_ <- compositorCreate display 6 renderer
shell <- xdgShellCreate display 6
Just socket <- displayAddSocketAuto display

listener <- xdgShellNewToplevel shell >>= \signal -> listen signal $ \toplevel -> do
  surface <- toplevelSurface toplevel
  -- ...
  pure ()

loop <- displayGetEventLoop display
-- Every frame of the program; the listeners run in here
_ <- eventLoopDispatch loop 0
displayFlushClients display
```

A compositor without a renderer takes the buffers of its clients itself:

```haskell
display <- displayCreate
_ <- compositorCreate display 6 nullPtr
shm <- shmCreate display             -- clients which draw in memory
dmabuf <- linuxDmabufCreate display dev -- clients which draw with a GPU
backend <- headlessBackendCreate display
_ <- backendStart backend
Just output <- outputCreate backend display 1280 720
```

In the listener for the commit of a surface, `surfaceBuffer` gives the buffer. It
is valid only during that signal, so lock it with `bufferLock` to keep it, and
release it with `bufferUnlock` when it has been replaced and is no longer read.

## Design

- A pointer to a struct of wlroots is a plain `Ptr`. Haskell does not own any
  memory of wlroots, so the order of destruction is the one of wlroots: remove
  your listeners first, then destroy the display, then the renderer.
- Signals are heard with `listen`. A `Signal a` says what its data points to, so the
  listener of `xdgShellNewToplevel` gets a `Ptr Toplevel`; a signal which brings
  nothing of use is a `Signal ()`. A listener runs on the thread which calls
  `eventLoopDispatch`, so it may call back into the program freely. An
  exception in a listener is reported and dropped, because it could not cross
  into C. A function which may emit a signal that Haskell hears, such as
  `bufferUnlock`, is a safe foreign call, so that the listener may run inside of it.
- A popup is shown only after the compositor has answered its first commit with
  `popupScheduleConfigure` (see `popupInitialCommit`), as a window is with
  `toplevelSetSize`. Without it the client never draws the popup.
- Remove the listeners on an object before it is destroyed: on the signal of its
  destruction, which comes first. wlroots asserts that a surface has none left
  when it goes.
- The bindings are written in Haskell, with `hsc2hs` for the layout of the structs of wlroots and
  `foreign import capi` for what is a macro or an inline function in C (`.hsc` files in `src/Wlroots`).
  What is not: `cbits/hswlroots.c` has the copies of pixels out of the buffers of the clients (for now), and
  `cbits/shortcuts_inhibit.c` only compiles the code which `wayland-scanner` makes of
  `keyboard-shortcuts-inhibit`. The listeners, the keyboard whose keys the compositor feeds in, the
  first buffer which is kept of a surface, the text which is offered as a copy, the walk over the tree of a
  surface and the client of `keyboard-shortcuts-inhibit` are Haskell, so the functions of C which call
  them are imported `safe`.
- A foreign call which can reach Haskell again, because it emits a signal which a listener hears or
  destroys what has one, is `safe`: an `unsafe` call must not enter Haskell, and the RTS stops with
  `schedule: re-entered unsafely` or hangs. That is every call which changes the state of wlroots
  (the seat, the keyboard, the selection, drags, the destruction of buffers and of surfaces, mapping,
  Xwayland), and `wl_display_roundtrip_queue`. Only constructors of globals, the readers of what is in a
  struct, the calls which schedule an event of their own and plain C functions are `unsafe`.
  Everything which Haskell hands to C as a callback is made once and never freed, or
  (`listen`) freed after the dispatch which ran it.
- A copy of pixels says why it failed, with `bufferTryCopyBgra` and `dmabufTryCopyBgra` (`bufferCopyBgra` and
  `dmabufCopyBgra` only say that it did). The memory of a DMA-BUF which the driver does not let the CPU map, as RADV does
  not for the buffers of Vulkan, is one of the reasons: the error of `mmap` comes with it.
- A DMA-BUF is described by `bufferDmabuf` and is never copied by the bindings:
  the program imports the file descriptors into its own GPU. `dmabufReady`
  tells whether the GPU of the client has finished with it, and
  `dmabufCopyBgra` is a slow copy through the CPU for when an import is not
  possible.
- Destroy the backend with `backendDestroy` before the display.
- wlroots is not thread safe. Use one thread, and call from it everything on the
  same display.
- Its API is unstable, so the package is bound to one version. It is compiled
  with `-DWLR_USE_UNSTABLE`, which wlroots demands.
- The discrete value of a scroll is counted in 1/120 of a wheel step by wlroots.
  `pointerNotifyAxis` takes whole steps and converts them; passing steps
  as they are makes wlroots swallow the event.

## Building

The libraries are found with `pkg-config`: `wlroots-0.20`, `wayland-server`,
`xkbcommon` and `pixman-1`. The development shell of this repository provides
them.

wlroots includes `xdg-shell-protocol.h` from its own headers and expects the user
to provide it. The package has `build-type: Hooks`, and `SetupHooks.hs` generates
the header before the library is built: it runs `wayland-scanner server-header`
on `xdg-shell.xml`, which it finds in the data directory of `wayland-protocols`
through `pkg-config`. The header goes to the autogen directory of the build, and
is not kept in the repository. The hooks need `wayland-scanner` in `PATH` and
`wayland-protocols` for `pkg-config`, which the development shell provides, and
Cabal 3.14 or later (as for `gdext`). The build is skipped while neither
`wayland-scanner` nor `xdg-shell.xml` changes. A `wayland-scanner` or
`wayland-protocols` at another path is not noticed, as the old files stay as they
are: remove the build directory of this package, or run `cabal clean`.

## Tests

`cabal test hswlroots-tests` tests the listeners, the copying of shared memory
and of DMA-BUF buffers (made by a small helper in Haskell, `../hswlroots-tests/test/TestBuffer.hsc`), and starts and
stops whole compositors, with and without a renderer, and with a virtual output,
without clients.

`ClientSpec` runs a Wayland client, a program of Haskell in a thread of its own
(`../hswlroots-tests/test/TestClient.hsc`), against a compositor which the test
makes. The client makes windows, subsurfaces and popups, draws in colors, and notes
what it hears of the pointer and the keyboard. The tests check the app id, the title,
the geometry, the damage and the pixels of a commit, the size and the focus which the
compositor asks for, closing, frame callbacks, subsurfaces, the tree of a surface, hit
testing, popups and popups of popups, the pointer, the cursor which the client asks for,
the keyboard, and the textures of a compositor with a renderer. Without a GPU or a
display. The code of `xdg-shell` for the client, in `../hswlroots-tests/test/cbits`, is
generated by `wayland-scanner client-header` and `private-code` from `xdg-shell.xml`.

`cabal run hswlroots-copy-bench` times the copies of pixels, which are still C, against a version in
Haskell which lives in `../hswlroots-tests/bench` only (the bindings use the C one), and checks that both
write the same bytes.

What real programs do is tried by hand with `hswlroots-probe`, a compositor in
`../hswlroots-tests/probe` which shows nothing and tells what its clients do (app ids,
geometry, subsurfaces, popups, the cursor requests), and clicks on their windows once a
second:

```sh
cabal run hswlroots-probe -- 20
WAYLAND_DISPLAY=wayland-1 foot   # from another terminal; weston-stacking opens popups
```
