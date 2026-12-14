// A client for the end-to-end tests of the popups of X11 windows. It opens a window which the window
// manager manages (not override_redirect) with the type which the first argument names ("popup" for
// _NET_WM_WINDOW_TYPE_POPUP_MENU, "tooltip", "dialog" or "normal"), and stays. Its class is "typeclient".
//
// It is built by the test (see e2e/Main.hs) with the libraries of xcb; nothing else uses it.
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <xcb/xcb.h>

static xcb_atom_t atom(xcb_connection_t *c, const char *name) {
  xcb_intern_atom_reply_t *reply = xcb_intern_atom_reply(c, xcb_intern_atom(c, 0, strlen(name), name), NULL);
  xcb_atom_t found = reply ? reply->atom : XCB_ATOM_NONE;
  free(reply);
  return found;
}

int main(int argc, char **argv) {
  const char *kind = argc > 1 ? argv[1] : "normal";
  const char *type = !strcmp(kind, "popup")     ? "_NET_WM_WINDOW_TYPE_POPUP_MENU"
                     : !strcmp(kind, "tooltip") ? "_NET_WM_WINDOW_TYPE_TOOLTIP"
                     : !strcmp(kind, "dialog")  ? "_NET_WM_WINDOW_TYPE_DIALOG"
                                                : "_NET_WM_WINDOW_TYPE_NORMAL";
  xcb_connection_t *c = xcb_connect(NULL, NULL);
  if (xcb_connection_has_error(c)) return 1;
  xcb_screen_t *screen = xcb_setup_roots_iterator(xcb_get_setup(c)).data;
  xcb_window_t window = xcb_generate_id(c);
  uint32_t values[] = {0xffffff, XCB_EVENT_MASK_EXPOSURE};
  xcb_create_window(c, XCB_COPY_FROM_PARENT, window, screen->root, 60, 40, 120, 80, 0,
                    XCB_WINDOW_CLASS_INPUT_OUTPUT, screen->root_visual, XCB_CW_BACK_PIXEL | XCB_CW_EVENT_MASK, values);
  xcb_atom_t type_atom = atom(c, type);
  xcb_change_property(c, XCB_PROP_MODE_REPLACE, window, atom(c, "_NET_WM_WINDOW_TYPE"), XCB_ATOM_ATOM, 32, 1, &type_atom);
  xcb_change_property(c, XCB_PROP_MODE_REPLACE, window, XCB_ATOM_WM_CLASS, XCB_ATOM_STRING, 8, 22, "typeclient\0typeclient\0");
  xcb_change_property(c, XCB_PROP_MODE_REPLACE, window, XCB_ATOM_WM_NAME, XCB_ATOM_STRING, 8, 10, "typeclient");
  xcb_map_window(c, window);
  xcb_flush(c);
  xcb_generic_event_t *event;
  while ((event = xcb_wait_for_event(c)) != NULL) free(event);
  return 0;
}
