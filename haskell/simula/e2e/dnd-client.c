// A client for the end-to-end tests of drag and drop. Its window is the source of a drag and its
// target at once: a press of the left button starts a drag of a text (with an icon, if asked for
// by the first argument, "icon"), and the drop on its own window is read. What happens is said
// on the standard output, one line each, which the test looks for:
//
//   READY            the window is up and the seat has a pointer
//   STARTED          a press started a drag
//   ENTERED          the drag entered the window
//   DROPPED <text>   the text which was dropped on the window
//   FINISHED         the source was told that the drop was done
//   CANCELLED        the source was told that the drag was cancelled
//
// It is built by the test (see e2e/Main.hs) with wayland-scanner and the protocols of
// wayland-protocols; nothing else uses it.
#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <linux/input-event-codes.h>
#include <poll.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <unistd.h>
#include <wayland-client.h>

#include "xdg-shell-client-protocol.h"

static struct wl_compositor *compositor;
static struct wl_shm *shm;
static struct xdg_wm_base *wm_base;
static struct wl_seat *seat;
static struct wl_data_device_manager *manager;
static struct wl_data_device *device;
static struct wl_surface *surface;
static struct wl_data_offer *incoming;
static int want_icon;
static int reading = -1;
static char text[4096];
static size_t text_length;
static int done;

static const char *const dragged = "dragged from a Wayland client";

static struct wl_buffer *make_buffer(int width, int height, uint32_t color) {
  int stride = width * 4;
  int size = stride * height;
  int fd = memfd_create("dnd-client", MFD_CLOEXEC);
  if (fd < 0 || ftruncate(fd, size) != 0) exit(2);
  uint32_t *pixels = mmap(NULL, size, PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
  if (pixels == MAP_FAILED) exit(2);
  for (int i = 0; i < width * height; i++) pixels[i] = color;
  struct wl_shm_pool *pool = wl_shm_create_pool(shm, fd, size);
  struct wl_buffer *buffer = wl_shm_pool_create_buffer(pool, 0, width, height, stride, WL_SHM_FORMAT_ARGB8888);
  wl_shm_pool_destroy(pool);
  close(fd);
  return buffer;
}

// The source -----------------------------------------------------------------------

static void source_target(void *d, struct wl_data_source *s, const char *mime) {}
static void source_send(void *d, struct wl_data_source *s, const char *mime, int32_t fd) {
  ssize_t ignored = write(fd, dragged, strlen(dragged));
  (void)ignored;
  close(fd);
}
static void source_cancelled(void *d, struct wl_data_source *s) {
  puts("CANCELLED");
  fflush(stdout);
  wl_data_source_destroy(s);
}
static void source_performed(void *d, struct wl_data_source *s) {}
static void source_finished(void *d, struct wl_data_source *s) {
  puts("FINISHED");
  fflush(stdout);
  wl_data_source_destroy(s);
}
static void source_action(void *d, struct wl_data_source *s, uint32_t action) {}
static const struct wl_data_source_listener source_listener = {
    source_target, source_send, source_cancelled, source_performed, source_finished, source_action};

// The pointer ----------------------------------------------------------------------

static uint32_t last_serial;

static void pointer_enter(void *d, struct wl_pointer *p, uint32_t serial, struct wl_surface *s, wl_fixed_t x, wl_fixed_t y) {
  last_serial = serial;
}
static void pointer_leave(void *d, struct wl_pointer *p, uint32_t serial, struct wl_surface *s) {}
static void pointer_motion(void *d, struct wl_pointer *p, uint32_t time, wl_fixed_t x, wl_fixed_t y) {}
static void pointer_button(void *d, struct wl_pointer *p, uint32_t serial, uint32_t time, uint32_t button, uint32_t state) {
  if (button != BTN_LEFT || state != WL_POINTER_BUTTON_STATE_PRESSED) return;
  struct wl_data_source *source = wl_data_device_manager_create_data_source(manager);
  wl_data_source_offer(source, "text/plain;charset=utf-8");
  wl_data_source_offer(source, "text/plain");
  wl_data_source_add_listener(source, &source_listener, NULL);
  wl_data_source_set_actions(source, WL_DATA_DEVICE_MANAGER_DND_ACTION_COPY);
  struct wl_surface *icon = NULL;
  if (want_icon) {
    icon = wl_compositor_create_surface(compositor);
    struct wl_buffer *buffer = make_buffer(32, 32, 0xffff0000);
    wl_surface_attach(icon, buffer, 0, 0);
    wl_surface_commit(icon);
  }
  wl_data_device_start_drag(device, source, surface, icon, serial);
  puts("STARTED");
  fflush(stdout);
}
static void pointer_axis(void *d, struct wl_pointer *p, uint32_t time, uint32_t axis, wl_fixed_t value) {}
static const struct wl_pointer_listener pointer_listener = {
    pointer_enter, pointer_leave, pointer_motion, pointer_button, pointer_axis, NULL, NULL, NULL, NULL, NULL};

static void seat_capabilities(void *d, struct wl_seat *s, uint32_t capabilities) {
  if (capabilities & WL_SEAT_CAPABILITY_POINTER) {
    wl_pointer_add_listener(wl_seat_get_pointer(s), &pointer_listener, NULL);
    puts("READY");
    fflush(stdout);
  }
}
static void seat_name(void *d, struct wl_seat *s, const char *name) {}
static const struct wl_seat_listener seat_listener = {seat_capabilities, seat_name};

// The target -----------------------------------------------------------------------

static void offer_offer(void *d, struct wl_data_offer *o, const char *mime) {}
static void offer_source_actions(void *d, struct wl_data_offer *o, uint32_t actions) {}
static void offer_action(void *d, struct wl_data_offer *o, uint32_t action) {}
static const struct wl_data_offer_listener offer_listener = {offer_offer, offer_source_actions, offer_action};

static void device_data_offer(void *d, struct wl_data_device *dev, struct wl_data_offer *offer) {
  wl_data_offer_add_listener(offer, &offer_listener, NULL);
}
static void device_enter(void *d, struct wl_data_device *dev, uint32_t serial, struct wl_surface *s, wl_fixed_t x, wl_fixed_t y, struct wl_data_offer *offer) {
  if (offer == NULL) return;
  incoming = offer;
  wl_data_offer_accept(offer, serial, "text/plain;charset=utf-8");
  wl_data_offer_set_actions(offer, WL_DATA_DEVICE_MANAGER_DND_ACTION_COPY, WL_DATA_DEVICE_MANAGER_DND_ACTION_COPY);
  puts("ENTERED");
  fflush(stdout);
}
static void device_leave(void *d, struct wl_data_device *dev) {}
static void device_motion(void *d, struct wl_data_device *dev, uint32_t time, wl_fixed_t x, wl_fixed_t y) {}
static void device_drop(void *d, struct wl_data_device *dev) {
  if (incoming == NULL) return;
  int fds[2];
  if (pipe2(fds, O_CLOEXEC) != 0) exit(2);
  wl_data_offer_receive(incoming, "text/plain;charset=utf-8", fds[1]);
  close(fds[1]);
  reading = fds[0];
}
static void device_selection(void *d, struct wl_data_device *dev, struct wl_data_offer *offer) {}
static const struct wl_data_device_listener device_listener = {
    device_data_offer, device_enter, device_leave, device_motion, device_drop, device_selection};

// The window -----------------------------------------------------------------------

static void wm_ping(void *d, struct xdg_wm_base *b, uint32_t serial) { xdg_wm_base_pong(b, serial); }
static const struct xdg_wm_base_listener wm_listener = {wm_ping};

static struct wl_buffer *window_buffer;
static void surface_configure(void *d, struct xdg_surface *s, uint32_t serial) {
  xdg_surface_ack_configure(s, serial);
  wl_surface_attach(surface, window_buffer, 0, 0);
  wl_surface_commit(surface);
}
static const struct xdg_surface_listener xdg_surface_listener = {surface_configure};
static void toplevel_configure(void *d, struct xdg_toplevel *t, int32_t w, int32_t h, struct wl_array *states) {}
static void toplevel_close(void *d, struct xdg_toplevel *t) { done = 1; }
static const struct xdg_toplevel_listener toplevel_listener = {toplevel_configure, toplevel_close, NULL, NULL};

static void global(void *d, struct wl_registry *r, uint32_t name, const char *interface, uint32_t version) {
  if (!strcmp(interface, "wl_compositor")) compositor = wl_registry_bind(r, name, &wl_compositor_interface, 4);
  else if (!strcmp(interface, "wl_shm")) shm = wl_registry_bind(r, name, &wl_shm_interface, 1);
  else if (!strcmp(interface, "xdg_wm_base")) wm_base = wl_registry_bind(r, name, &xdg_wm_base_interface, 1);
  else if (!strcmp(interface, "wl_seat")) seat = wl_registry_bind(r, name, &wl_seat_interface, 3);
  else if (!strcmp(interface, "wl_data_device_manager")) manager = wl_registry_bind(r, name, &wl_data_device_manager_interface, 3);
}
static void global_remove(void *d, struct wl_registry *r, uint32_t name) {}
static const struct wl_registry_listener registry_listener = {global, global_remove};

int main(int argc, char **argv) {
  want_icon = argc > 1 && !strcmp(argv[1], "icon");
  struct wl_display *display = wl_display_connect(NULL);
  if (display == NULL) return 1;
  wl_registry_add_listener(wl_display_get_registry(display), &registry_listener, NULL);
  wl_display_roundtrip(display);
  if (!compositor || !shm || !wm_base || !seat || !manager) return 1;
  xdg_wm_base_add_listener(wm_base, &wm_listener, NULL);
  wl_seat_add_listener(seat, &seat_listener, NULL);
  device = wl_data_device_manager_get_data_device(manager, seat);
  wl_data_device_add_listener(device, &device_listener, NULL);
  window_buffer = make_buffer(400, 300, 0xff3060c0);
  surface = wl_compositor_create_surface(compositor);
  struct xdg_surface *xdg = xdg_wm_base_get_xdg_surface(wm_base, surface);
  xdg_surface_add_listener(xdg, &xdg_surface_listener, NULL);
  struct xdg_toplevel *toplevel = xdg_surface_get_toplevel(xdg);
  xdg_toplevel_add_listener(toplevel, &toplevel_listener, NULL);
  xdg_toplevel_set_title(toplevel, "dnd-client");
  wl_surface_commit(surface);

  while (!done) {
    wl_display_flush(display);
    while (wl_display_prepare_read(display) != 0) wl_display_dispatch_pending(display);
    struct pollfd fds[2] = {{.fd = wl_display_get_fd(display), .events = POLLIN}, {.fd = reading, .events = POLLIN}};
    if (poll(fds, reading >= 0 ? 2 : 1, 100) < 0 && errno != EINTR) return 1;
    if (fds[0].revents & POLLIN) wl_display_read_events(display);
    else wl_display_cancel_read(display);
    wl_display_dispatch_pending(display);
    if (reading >= 0 && (fds[1].revents & (POLLIN | POLLHUP))) {
      ssize_t n = read(reading, text + text_length, sizeof text - text_length - 1);
      if (n > 0) {
        text_length += (size_t)n;
      } else if (n == 0) {
        text[text_length] = 0;
        printf("DROPPED %s\n", text);
        fflush(stdout);
        close(reading);
        reading = -1;
        wl_data_offer_finish(incoming);
        wl_data_offer_destroy(incoming);
        incoming = NULL;
      }
    }
  }
  return 0;
}
