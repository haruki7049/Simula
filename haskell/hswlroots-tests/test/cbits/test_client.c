// A Wayland client for the tests of hswlroots. It runs in a thread of its own,
// because the compositor of the test runs in the thread of the test and the two
// have to talk to each other. The test tells the client what to do with
// client_post, and reads what the client has heard with client_state.
//
// The client only does what the compositor asks of it and what the test says: it
// creates windows, subsurfaces and popups, draws solid colors, and notes the
// events of the pointer and the keyboard.

#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <poll.h>
#include <pthread.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/eventfd.h>
#include <sys/mman.h>
#include <unistd.h>
#include <wayland-client.h>

#include "viewporter-client-protocol.h"
#include "xdg-shell-client-protocol.h"

enum command {
  CMD_WINDOW,
  CMD_SUBSURFACE,
  CMD_POPUP,
  CMD_DAMAGE,
  CMD_CLOSE,
  CMD_DROP_SUBSURFACE,
};

struct command_entry {
  enum command command;
  int args[12];
  char text[2][64];
  struct command_entry *next;
};

// What the test can read. Plain numbers, so that Haskell reads them as an array.
enum {
  STATE_CONFIGURE_WIDTH,
  STATE_CONFIGURE_HEIGHT,
  STATE_ACTIVATED,
  STATE_CLOSE_REQUESTED,
  STATE_POINTER_ENTERED,
  STATE_POINTER_BUTTON,
  STATE_POINTER_BUTTON_STATE,
  STATE_AXIS_EVENTS,
  STATE_KEY,
  STATE_KEY_STATE,
  STATE_KEYBOARD_ENTERED,
  STATE_CONFIGURE_COUNT,
  STATE_POINTER_MOTIONS,
  STATE_POPUP_CONFIGURED,
  STATE_FRAME_DONE,
  STATE_MODS_DEPRESSED,
  STATE_OUTPUT_SCALE,
  STATE_OUTPUT_WIDTH,
  STATE_OUTPUT_HEIGHT,
  STATE_OUTPUT_DONE,
  STATE_COUNT
};

struct popup {
  struct wl_surface *surface;
  struct xdg_surface *xdg_surface;
  struct xdg_popup *popup;
  int width, height, color;
  int attached;
};

struct client {
  struct wl_display *display;
  struct wl_registry *registry;
  struct wl_compositor *compositor;
  struct wl_subcompositor *subcompositor;
  struct wl_shm *shm;
  struct xdg_wm_base *wm_base;
  struct wl_seat *seat;
  struct wl_output *output;
  struct wp_viewporter *viewporter;
  struct wp_viewport *viewport;
  struct wl_pointer *pointer;
  struct wl_keyboard *keyboard;

  struct wl_surface *surface;
  struct xdg_surface *xdg_surface;
  struct xdg_toplevel *toplevel;
  int buffer_width, buffer_height, color, opaque, scale;
  // The size in units which the window is given with wp_viewport, or 0 for none
  int dst_width, dst_height;
  int geometry[4];
  int attached;

  struct wl_buffer *last_buffer;
  struct wl_surface *sub_surface;
  struct wl_subsurface *subsurface;
  struct wl_surface *cursor_surface;
  struct popup popups[2];

  pthread_t thread;
  int wake;
  int quit;
  pthread_mutex_t lock;
  struct command_entry *queue;
  int state[STATE_COUNT];
  double pointer_x, pointer_y, axis_value;
};

// Buffers -------------------------------------------------------------------

// A buffer of one color, in shared memory.
static struct wl_buffer *solid_buffer(struct client *client, int width, int height,
                                      uint32_t color, int opaque) {
  size_t stride = (size_t)width * 4;
  size_t size = stride * height;
  int fd = memfd_create("hswlroots-test-client", MFD_CLOEXEC);
  if (fd < 0 || ftruncate(fd, size) < 0)
    return NULL;
  uint32_t *pixels = mmap(NULL, size, PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
  if (pixels == MAP_FAILED)
    return NULL;
  for (size_t i = 0; i < (size_t)width * height; i++)
    pixels[i] = color;
  munmap(pixels, size);
  struct wl_shm_pool *pool = wl_shm_create_pool(client->shm, fd, size);
  struct wl_buffer *buffer = wl_shm_pool_create_buffer(
      pool, 0, width, height, stride, opaque ? WL_SHM_FORMAT_XRGB8888 : WL_SHM_FORMAT_ARGB8888);
  wl_shm_pool_destroy(pool);
  close(fd);
  return buffer;
}

// A buffer of one color, with a box of another.
static struct wl_buffer *boxed_buffer(struct client *client, int width, int height,
                                      uint32_t color, int bx, int by, int bw, int bh,
                                      uint32_t box_color, int opaque) {
  size_t stride = (size_t)width * 4;
  size_t size = stride * height;
  int fd = memfd_create("hswlroots-test-client", MFD_CLOEXEC);
  if (fd < 0 || ftruncate(fd, size) < 0)
    return NULL;
  uint32_t *pixels = mmap(NULL, size, PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
  if (pixels == MAP_FAILED)
    return NULL;
  for (int y = 0; y < height; y++)
    for (int x = 0; x < width; x++)
      pixels[(size_t)y * width + x] =
          (x >= bx && x < bx + bw && y >= by && y < by + bh) ? box_color : color;
  munmap(pixels, size);
  struct wl_shm_pool *pool = wl_shm_create_pool(client->shm, fd, size);
  struct wl_buffer *buffer = wl_shm_pool_create_buffer(
      pool, 0, width, height, stride, opaque ? WL_SHM_FORMAT_XRGB8888 : WL_SHM_FORMAT_ARGB8888);
  wl_shm_pool_destroy(pool);
  close(fd);
  return buffer;
}

// Events ----------------------------------------------------------------------

static void wm_base_ping(void *data, struct xdg_wm_base *wm_base, uint32_t serial) {
  (void)data;
  xdg_wm_base_pong(wm_base, serial);
}
static const struct xdg_wm_base_listener wm_base_listener = {.ping = wm_base_ping};

// A frame callback tells that the compositor has let the surface draw its next frame.
static void frame_done(void *data, struct wl_callback *callback, uint32_t time) {
  struct client *client = data;
  (void)time;
  pthread_mutex_lock(&client->lock);
  client->state[STATE_FRAME_DONE]++;
  pthread_mutex_unlock(&client->lock);
  wl_callback_destroy(callback);
}
static const struct wl_callback_listener frame_listener = {.done = frame_done};

static void attach_window(struct client *client) {
  struct wl_buffer *buffer = solid_buffer(client, client->buffer_width, client->buffer_height,
                                          (uint32_t)client->color, client->opaque);
  if (client->scale > 1)
    wl_surface_set_buffer_scale(client->surface, client->scale);
  if (client->dst_width > 0 && client->viewporter && !client->viewport) {
    client->viewport = wp_viewporter_get_viewport(client->viewporter, client->surface);
    wp_viewport_set_destination(client->viewport, client->dst_width, client->dst_height);
  }
  wl_surface_attach(client->surface, buffer, 0, 0);
  wl_surface_damage_buffer(client->surface, 0, 0, client->buffer_width, client->buffer_height);
  client->last_buffer = buffer;
  if (client->geometry[2] > 0)
    xdg_surface_set_window_geometry(client->xdg_surface, client->geometry[0], client->geometry[1],
                                    client->geometry[2], client->geometry[3]);
  wl_callback_add_listener(wl_surface_frame(client->surface), &frame_listener, client);
  wl_surface_commit(client->surface);
  client->attached = 1;
}

static void xdg_surface_configure(void *data, struct xdg_surface *surface, uint32_t serial) {
  struct client *client = data;
  xdg_surface_ack_configure(surface, serial);
  pthread_mutex_lock(&client->lock);
  client->state[STATE_CONFIGURE_COUNT]++;
  pthread_mutex_unlock(&client->lock);
  if (!client->attached && client->buffer_width > 0)
    attach_window(client);
}
static const struct xdg_surface_listener xdg_surface_listener = {.configure = xdg_surface_configure};

static void toplevel_configure(void *data, struct xdg_toplevel *toplevel, int32_t width,
                               int32_t height, struct wl_array *states) {
  (void)toplevel;
  struct client *client = data;
  int activated = 0;
  uint32_t *state;
  wl_array_for_each(state, states) if (*state == XDG_TOPLEVEL_STATE_ACTIVATED) activated = 1;
  pthread_mutex_lock(&client->lock);
  client->state[STATE_CONFIGURE_WIDTH] = width;
  client->state[STATE_CONFIGURE_HEIGHT] = height;
  client->state[STATE_ACTIVATED] = activated;
  pthread_mutex_unlock(&client->lock);
}
static void toplevel_close(void *data, struct xdg_toplevel *toplevel) {
  (void)toplevel;
  struct client *client = data;
  pthread_mutex_lock(&client->lock);
  client->state[STATE_CLOSE_REQUESTED] = 1;
  pthread_mutex_unlock(&client->lock);
  // A window which is asked to close, does
  xdg_toplevel_destroy(client->toplevel);
  xdg_surface_destroy(client->xdg_surface);
  wl_surface_destroy(client->surface);
  client->toplevel = NULL;
  client->xdg_surface = NULL;
  client->surface = NULL;
}
static void toplevel_configure_bounds(void *data, struct xdg_toplevel *toplevel, int32_t w, int32_t h) {
  (void)data; (void)toplevel; (void)w; (void)h;
}
static void toplevel_wm_capabilities(void *data, struct xdg_toplevel *toplevel, struct wl_array *c) {
  (void)data; (void)toplevel; (void)c;
}
static const struct xdg_toplevel_listener toplevel_listener = {
    .configure = toplevel_configure,
    .close = toplevel_close,
    .configure_bounds = toplevel_configure_bounds,
    .wm_capabilities = toplevel_wm_capabilities,
};

// A popup is shown once the compositor has configured it.
static void popup_xdg_configure(void *data, struct xdg_surface *surface, uint32_t serial) {
  struct client *client = data;
  xdg_surface_ack_configure(surface, serial);
  for (int i = 0; i < 2; i++) {
    struct popup *popup = &client->popups[i];
    if (popup->xdg_surface == surface && !popup->attached && popup->width > 0) {
      struct wl_buffer *buffer = solid_buffer(client, popup->width, popup->height,
                                              (uint32_t)popup->color, 0);
      wl_surface_attach(popup->surface, buffer, 0, 0);
      wl_surface_damage_buffer(popup->surface, 0, 0, popup->width, popup->height);
      wl_surface_commit(popup->surface);
      popup->attached = 1;
      pthread_mutex_lock(&client->lock);
      client->state[STATE_POPUP_CONFIGURED]++;
      pthread_mutex_unlock(&client->lock);
    }
  }
}
static const struct xdg_surface_listener popup_xdg_listener = {.configure = popup_xdg_configure};

static void popup_configure(void *data, struct xdg_popup *popup, int32_t x, int32_t y, int32_t w, int32_t h) {
  (void)data; (void)popup; (void)x; (void)y; (void)w; (void)h;
}
static void popup_done(void *data, struct xdg_popup *popup) { (void)data; (void)popup; }
static void popup_repositioned(void *data, struct xdg_popup *popup, uint32_t token) {
  (void)data; (void)popup; (void)token;
}
static const struct xdg_popup_listener popup_listener = {
    .configure = popup_configure, .popup_done = popup_done, .repositioned = popup_repositioned};

// The pointer. When it enters a surface, the client asks for a cursor of its own.
static void pointer_enter(void *data, struct wl_pointer *pointer, uint32_t serial,
                          struct wl_surface *surface, wl_fixed_t x, wl_fixed_t y) {
  struct client *client = data;
  (void)surface;
  pthread_mutex_lock(&client->lock);
  client->state[STATE_POINTER_ENTERED] = 1;
  client->pointer_x = wl_fixed_to_double(x);
  client->pointer_y = wl_fixed_to_double(y);
  pthread_mutex_unlock(&client->lock);
  if (!client->cursor_surface) {
    client->cursor_surface = wl_compositor_create_surface(client->compositor);
    struct wl_buffer *buffer = solid_buffer(client, 8, 8, 0xffff00ff, 0);
    wl_surface_attach(client->cursor_surface, buffer, 0, 0);
    wl_surface_commit(client->cursor_surface);
  }
  wl_pointer_set_cursor(pointer, serial, client->cursor_surface, 3, 4);
}
static void pointer_leave(void *data, struct wl_pointer *pointer, uint32_t serial, struct wl_surface *surface) {
  struct client *client = data;
  (void)pointer; (void)serial; (void)surface;
  pthread_mutex_lock(&client->lock);
  client->state[STATE_POINTER_ENTERED] = 0;
  pthread_mutex_unlock(&client->lock);
}
static void pointer_motion(void *data, struct wl_pointer *pointer, uint32_t time, wl_fixed_t x, wl_fixed_t y) {
  struct client *client = data;
  (void)pointer; (void)time;
  pthread_mutex_lock(&client->lock);
  client->pointer_x = wl_fixed_to_double(x);
  client->pointer_y = wl_fixed_to_double(y);
  client->state[STATE_POINTER_MOTIONS]++;
  pthread_mutex_unlock(&client->lock);
}
static void pointer_button(void *data, struct wl_pointer *pointer, uint32_t serial, uint32_t time,
                           uint32_t button, uint32_t state) {
  struct client *client = data;
  (void)pointer; (void)serial; (void)time;
  pthread_mutex_lock(&client->lock);
  client->state[STATE_POINTER_BUTTON] = (int)button;
  client->state[STATE_POINTER_BUTTON_STATE] = (int)state;
  pthread_mutex_unlock(&client->lock);
}
static void pointer_axis(void *data, struct wl_pointer *pointer, uint32_t time, uint32_t axis, wl_fixed_t value) {
  struct client *client = data;
  (void)pointer; (void)time; (void)axis;
  pthread_mutex_lock(&client->lock);
  client->axis_value += wl_fixed_to_double(value);
  client->state[STATE_AXIS_EVENTS]++;
  pthread_mutex_unlock(&client->lock);
}
static void pointer_frame(void *data, struct wl_pointer *pointer) { (void)data; (void)pointer; }
static void pointer_axis_source(void *data, struct wl_pointer *p, uint32_t s) { (void)data; (void)p; (void)s; }
static void pointer_axis_stop(void *data, struct wl_pointer *p, uint32_t t, uint32_t a) { (void)data; (void)p; (void)t; (void)a; }
static void pointer_axis_discrete(void *data, struct wl_pointer *p, uint32_t a, int32_t d) { (void)data; (void)p; (void)a; (void)d; }
static void pointer_axis_value120(void *data, struct wl_pointer *p, uint32_t a, int32_t d) { (void)data; (void)p; (void)a; (void)d; }
static void pointer_axis_relative(void *data, struct wl_pointer *p, uint32_t a, uint32_t r) { (void)data; (void)p; (void)a; (void)r; }
static const struct wl_pointer_listener pointer_listener = {
    .enter = pointer_enter, .leave = pointer_leave, .motion = pointer_motion,
    .button = pointer_button, .axis = pointer_axis, .frame = pointer_frame,
    .axis_source = pointer_axis_source, .axis_stop = pointer_axis_stop,
    .axis_discrete = pointer_axis_discrete, .axis_value120 = pointer_axis_value120,
    .axis_relative_direction = pointer_axis_relative};

static void keyboard_keymap(void *data, struct wl_keyboard *k, uint32_t format, int32_t fd, uint32_t size) {
  (void)data; (void)k; (void)format; (void)size;
  close(fd);
}
static void keyboard_enter(void *data, struct wl_keyboard *k, uint32_t serial, struct wl_surface *s, struct wl_array *keys) {
  struct client *client = data;
  (void)k; (void)serial; (void)s; (void)keys;
  pthread_mutex_lock(&client->lock);
  client->state[STATE_KEYBOARD_ENTERED] = 1;
  pthread_mutex_unlock(&client->lock);
}
static void keyboard_leave(void *data, struct wl_keyboard *k, uint32_t serial, struct wl_surface *s) {
  struct client *client = data;
  (void)k; (void)serial; (void)s;
  pthread_mutex_lock(&client->lock);
  client->state[STATE_KEYBOARD_ENTERED] = 0;
  pthread_mutex_unlock(&client->lock);
}
static void keyboard_key(void *data, struct wl_keyboard *k, uint32_t serial, uint32_t time, uint32_t key, uint32_t state) {
  struct client *client = data;
  (void)k; (void)serial; (void)time;
  pthread_mutex_lock(&client->lock);
  client->state[STATE_KEY] = (int)key;
  client->state[STATE_KEY_STATE] = (int)state;
  pthread_mutex_unlock(&client->lock);
}
static void keyboard_modifiers(void *data, struct wl_keyboard *k, uint32_t serial, uint32_t a, uint32_t b, uint32_t c, uint32_t d) {
  struct client *client = data;
  (void)k; (void)serial; (void)b; (void)c; (void)d;
  pthread_mutex_lock(&client->lock);
  client->state[STATE_MODS_DEPRESSED] = (int)a;
  pthread_mutex_unlock(&client->lock);
}
static void keyboard_repeat(void *data, struct wl_keyboard *k, int32_t rate, int32_t delay) {
  (void)data; (void)k; (void)rate; (void)delay;
}
static const struct wl_keyboard_listener keyboard_listener = {
    .keymap = keyboard_keymap, .enter = keyboard_enter, .leave = keyboard_leave,
    .key = keyboard_key, .modifiers = keyboard_modifiers, .repeat_info = keyboard_repeat};

static void seat_capabilities(void *data, struct wl_seat *seat, uint32_t capabilities) {
  struct client *client = data;
  if ((capabilities & WL_SEAT_CAPABILITY_POINTER) && !client->pointer) {
    client->pointer = wl_seat_get_pointer(seat);
    wl_pointer_add_listener(client->pointer, &pointer_listener, client);
  }
  if ((capabilities & WL_SEAT_CAPABILITY_KEYBOARD) && !client->keyboard) {
    client->keyboard = wl_seat_get_keyboard(seat);
    wl_keyboard_add_listener(client->keyboard, &keyboard_listener, client);
  }
}
static void seat_name(void *data, struct wl_seat *seat, const char *name) { (void)data; (void)seat; (void)name; }
static const struct wl_seat_listener seat_listener = {.capabilities = seat_capabilities, .name = seat_name};

// What the client hears of the output: its scale, and the size of its current mode
// in pixels. The scale is 1 until the output says otherwise.
static void output_geometry(void *data, struct wl_output *output, int32_t x, int32_t y,
                            int32_t pw, int32_t ph, int32_t subpixel, const char *make,
                            const char *model, int32_t transform) {
  (void)data; (void)output; (void)x; (void)y; (void)pw; (void)ph; (void)subpixel;
  (void)make; (void)model; (void)transform;
}
static void output_mode(void *data, struct wl_output *output, uint32_t flags, int32_t width,
                        int32_t height, int32_t refresh) {
  struct client *client = data;
  (void)output; (void)refresh;
  if (!(flags & WL_OUTPUT_MODE_CURRENT))
    return;
  pthread_mutex_lock(&client->lock);
  client->state[STATE_OUTPUT_WIDTH] = width;
  client->state[STATE_OUTPUT_HEIGHT] = height;
  pthread_mutex_unlock(&client->lock);
}
static void output_done(void *data, struct wl_output *output) {
  struct client *client = data;
  (void)output;
  pthread_mutex_lock(&client->lock);
  client->state[STATE_OUTPUT_DONE]++;
  pthread_mutex_unlock(&client->lock);
}
static void output_scale(void *data, struct wl_output *output, int32_t factor) {
  struct client *client = data;
  (void)output;
  pthread_mutex_lock(&client->lock);
  client->state[STATE_OUTPUT_SCALE] = factor;
  pthread_mutex_unlock(&client->lock);
}
static void output_name(void *data, struct wl_output *output, const char *name) {
  (void)data; (void)output; (void)name;
}
static void output_description(void *data, struct wl_output *output, const char *description) {
  (void)data; (void)output; (void)description;
}
static const struct wl_output_listener output_listener = {
    .geometry = output_geometry, .mode = output_mode, .done = output_done,
    .scale = output_scale, .name = output_name, .description = output_description};

static void registry_global(void *data, struct wl_registry *registry, uint32_t name,
                            const char *interface, uint32_t version) {
  struct client *client = data;
  if (strcmp(interface, wl_compositor_interface.name) == 0)
    client->compositor = wl_registry_bind(registry, name, &wl_compositor_interface, 4);
  else if (strcmp(interface, wl_subcompositor_interface.name) == 0)
    client->subcompositor = wl_registry_bind(registry, name, &wl_subcompositor_interface, 1);
  else if (strcmp(interface, wl_shm_interface.name) == 0)
    client->shm = wl_registry_bind(registry, name, &wl_shm_interface, 1);
  else if (strcmp(interface, xdg_wm_base_interface.name) == 0) {
    client->wm_base = wl_registry_bind(registry, name, &xdg_wm_base_interface, 1);
    xdg_wm_base_add_listener(client->wm_base, &wm_base_listener, client);
  } else if (strcmp(interface, wl_seat_interface.name) == 0) {
    client->seat = wl_registry_bind(registry, name, &wl_seat_interface, 5);
    wl_seat_add_listener(client->seat, &seat_listener, client);
  } else if (strcmp(interface, wp_viewporter_interface.name) == 0) {
    client->viewporter = wl_registry_bind(registry, name, &wp_viewporter_interface, 1);
  } else if (strcmp(interface, wl_output_interface.name) == 0 && !client->output) {
    client->output = wl_registry_bind(registry, name, &wl_output_interface, version < 4 ? version : 4);
    wl_output_add_listener(client->output, &output_listener, client);
  }
}
static void registry_remove(void *data, struct wl_registry *registry, uint32_t name) {
  (void)data; (void)registry; (void)name;
}
static const struct wl_registry_listener registry_listener = {
    .global = registry_global, .global_remove = registry_remove};

// Commands ---------------------------------------------------------------------

static void run_window(struct client *client, struct command_entry *c) {
  client->buffer_width = c->args[0];
  client->buffer_height = c->args[1];
  client->geometry[0] = c->args[2];
  client->geometry[1] = c->args[3];
  client->geometry[2] = c->args[4];
  client->geometry[3] = c->args[5];
  client->color = c->args[6];
  client->opaque = c->args[7];
  client->scale = c->args[8];
  client->dst_width = c->args[9];
  client->dst_height = c->args[10];
  client->surface = wl_compositor_create_surface(client->compositor);
  client->xdg_surface = xdg_wm_base_get_xdg_surface(client->wm_base, client->surface);
  xdg_surface_add_listener(client->xdg_surface, &xdg_surface_listener, client);
  client->toplevel = xdg_surface_get_toplevel(client->xdg_surface);
  xdg_toplevel_add_listener(client->toplevel, &toplevel_listener, client);
  if (c->text[0][0])
    xdg_toplevel_set_app_id(client->toplevel, c->text[0]);
  if (c->text[1][0])
    xdg_toplevel_set_title(client->toplevel, c->text[1]);
  // The first commit has no buffer. The window gets one when it has been configured.
  wl_surface_commit(client->surface);
}

static void run_subsurface(struct client *client, struct command_entry *c) {
  struct wl_surface *surface = wl_compositor_create_surface(client->compositor);
  struct wl_subsurface *sub = wl_subcompositor_get_subsurface(client->subcompositor, surface, client->surface);
  client->sub_surface = surface;
  client->subsurface = sub;
  wl_subsurface_set_position(sub, c->args[0], c->args[1]);
  wl_subsurface_set_desync(sub);
  struct wl_buffer *buffer = solid_buffer(client, c->args[2], c->args[3], (uint32_t)c->args[4], 0);
  wl_surface_attach(surface, buffer, 0, 0);
  wl_surface_damage_buffer(surface, 0, 0, c->args[2], c->args[3]);
  wl_surface_commit(surface);
  // The position takes effect with a commit of the parent
  wl_surface_commit(client->surface);
}

static void run_popup(struct client *client, struct command_entry *c) {
  int slot = c->args[9] ? 1 : 0;
  struct popup *popup = &client->popups[slot];
  struct xdg_surface *parent = slot == 1 ? client->popups[0].xdg_surface : client->xdg_surface;
  struct xdg_positioner *positioner = xdg_wm_base_create_positioner(client->wm_base);
  xdg_positioner_set_size(positioner, c->args[4], c->args[5]);
  xdg_positioner_set_anchor_rect(positioner, c->args[0], c->args[1], c->args[2], c->args[3]);
  xdg_positioner_set_offset(positioner, c->args[6], c->args[7]);
  popup->width = c->args[4];
  popup->height = c->args[5];
  popup->color = c->args[8];
  popup->surface = wl_compositor_create_surface(client->compositor);
  popup->xdg_surface = xdg_wm_base_get_xdg_surface(client->wm_base, popup->surface);
  xdg_surface_add_listener(popup->xdg_surface, &popup_xdg_listener, client);
  popup->popup = xdg_surface_get_popup(popup->xdg_surface, parent, positioner);
  xdg_popup_add_listener(popup->popup, &popup_listener, client);
  xdg_positioner_destroy(positioner);
  wl_surface_commit(popup->surface);
}

static void run_damage(struct client *client, struct command_entry *c) {
  struct wl_buffer *buffer = boxed_buffer(client, client->buffer_width, client->buffer_height,
                                          (uint32_t)c->args[4], c->args[0], c->args[1], c->args[2],
                                          c->args[3], (uint32_t)c->args[5], client->opaque);
  wl_surface_attach(client->surface, buffer, 0, 0);
  wl_surface_damage_buffer(client->surface, c->args[0], c->args[1], c->args[2], c->args[3]);
  wl_callback_add_listener(wl_surface_frame(client->surface), &frame_listener, client);
  struct wl_buffer *old = client->last_buffer;
  client->last_buffer = buffer;
  wl_surface_commit(client->surface);
  // The buffer which the new one has replaced is not needed any more
  if (old)
    wl_buffer_destroy(old);
}

static void run_close(struct client *client) {
  if (!client->toplevel)
    return;
  xdg_toplevel_destroy(client->toplevel);
  xdg_surface_destroy(client->xdg_surface);
  wl_surface_destroy(client->surface);
  client->toplevel = NULL;
  client->xdg_surface = NULL;
  client->surface = NULL;
}

static void run_drop_subsurface(struct client *client) {
  if (!client->subsurface)
    return;
  wl_subsurface_destroy(client->subsurface);
  wl_surface_destroy(client->sub_surface);
  client->subsurface = NULL;
  client->sub_surface = NULL;
}

static void run(struct client *client, struct command_entry *c) {
  switch (c->command) {
  case CMD_WINDOW: run_window(client, c); break;
  case CMD_SUBSURFACE: run_subsurface(client, c); break;
  case CMD_POPUP: run_popup(client, c); break;
  case CMD_DAMAGE: run_damage(client, c); break;
  case CMD_CLOSE: run_close(client); break;
  case CMD_DROP_SUBSURFACE: run_drop_subsurface(client); break;
  }
}

// The thread ----------------------------------------------------------------------

static void *thread_main(void *data) {
  struct client *client = data;
  // The globals, then the capabilities of the seat which come with them. The
  // compositor answers from the thread of the test, which is dispatching by now.
  wl_display_roundtrip(client->display);
  wl_display_roundtrip(client->display);
  while (!client->quit) {
    // Standard loop of a client which also waits on a file descriptor of its own
    while (wl_display_prepare_read(client->display) != 0)
      wl_display_dispatch_pending(client->display);
    wl_display_flush(client->display);
    struct pollfd fds[2] = {{.fd = wl_display_get_fd(client->display), .events = POLLIN},
                            {.fd = client->wake, .events = POLLIN}};
    int ready = poll(fds, 2, -1);
    if (ready > 0 && (fds[0].revents & POLLIN))
      wl_display_read_events(client->display);
    else
      wl_display_cancel_read(client->display);
    wl_display_dispatch_pending(client->display);
    if (ready > 0 && (fds[1].revents & POLLIN)) {
      uint64_t count;
      if (read(client->wake, &count, sizeof count) < 0) {}
      for (;;) {
        pthread_mutex_lock(&client->lock);
        struct command_entry *entry = client->queue;
        if (entry)
          client->queue = entry->next;
        pthread_mutex_unlock(&client->lock);
        if (!entry)
          break;
        run(client, entry);
        free(entry);
      }
    }
  }
  return NULL;
}

// Interface for the test ----------------------------------------------------------

// Connects to the display with the name, and starts the thread. Returns NULL if it
// cannot connect.
struct client *client_start(const char *socket) {
  struct client *client = calloc(1, sizeof *client);
  pthread_mutex_init(&client->lock, NULL);
  client->display = wl_display_connect(socket);
  if (!client->display) {
    free(client);
    return NULL;
  }
  client->registry = wl_display_get_registry(client->display);
  wl_registry_add_listener(client->registry, &registry_listener, client);
  // The compositor of the test runs in another thread of the same process, so the
  // round trips have to wait for it in the thread of the client, not here.
  client->wake = eventfd(0, EFD_CLOEXEC);
  if (pthread_create(&client->thread, NULL, thread_main, client) != 0) {
    wl_display_disconnect(client->display);
    free(client);
    return NULL;
  }
  return client;
}

static void post(struct client *client, struct command_entry *entry) {
  pthread_mutex_lock(&client->lock);
  struct command_entry **tail = &client->queue;
  while (*tail)
    tail = &(*tail)->next;
  *tail = entry;
  pthread_mutex_unlock(&client->lock);
  uint64_t one = 1;
  if (write(client->wake, &one, sizeof one) < 0) {}
}

// Queues a command with up to ten numbers and two texts.
void client_post(struct client *client, int command, const int *args, const char *first,
                 const char *second) {
  struct command_entry *entry = calloc(1, sizeof *entry);
  entry->command = (enum command)command;
  memcpy(entry->args, args, sizeof entry->args);
  if (first)
    strncpy(entry->text[0], first, sizeof entry->text[0] - 1);
  if (second)
    strncpy(entry->text[1], second, sizeof entry->text[1] - 1);
  post(client, entry);
}

// Reads what the client has heard: STATE_COUNT numbers, then the position of the
// pointer and the sum of the scrolling.
void client_state(struct client *client, int *numbers, double *values) {
  pthread_mutex_lock(&client->lock);
  memcpy(numbers, client->state, sizeof client->state);
  values[0] = client->pointer_x;
  values[1] = client->pointer_y;
  values[2] = client->axis_value;
  pthread_mutex_unlock(&client->lock);
}

// Stops the thread and disconnects, which destroys everything of the client in the
// compositor.
void client_stop(struct client *client) {
  client->quit = 1;
  uint64_t one = 1;
  if (write(client->wake, &one, sizeof one) < 0) {}
  pthread_join(client->thread, NULL);
  wl_display_disconnect(client->display);
  close(client->wake);
  while (client->queue) {
    struct command_entry *next = client->queue->next;
    free(client->queue);
    client->queue = next;
  }
  free(client);
}
