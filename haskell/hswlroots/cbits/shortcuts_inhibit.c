/* The code which wayland-scanner makes of keyboard-shortcuts-inhibit, which
 * Wlroots/ShortcutsInhibit.hsc uses: the interfaces (the tables which the protocol is
 * described by) of the client of that protocol. They are compiled here, in this file only,
 * as the scanner makes them as C, and the rest of the client is in Haskell.
 *
 * What the scanner makes (see SetupHooks.hs): the header of the client, and the code. */

#include <wayland-client.h>

#include "keyboard-shortcuts-inhibit-unstable-v1-client-protocol.h"
#include "keyboard-shortcuts-inhibit-unstable-v1-protocol.c"
