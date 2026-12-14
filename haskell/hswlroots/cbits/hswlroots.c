// The part of the bindings which Haskell cannot express: listeners on signals,
// and access to the fields of the structs of wlroots.

#include <errno.h>
#include <fcntl.h>
#include <poll.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <sys/mman.h>
#include <unistd.h>
#include <linux/dma-buf.h>
#include <time.h>
#include <xkbcommon/xkbcommon.h>

#include <wlr/backend.h>
#include <wlr/backend/headless.h>
#include <wlr/interfaces/wlr_keyboard.h>
#include <pixman.h>
#include <wlr/render/drm_format_set.h>
#include <wlr/render/pixman.h>
#include <wlr/render/wlr_renderer.h>
#include <wlr/render/wlr_texture.h>
#include <wlr/types/wlr_buffer.h>
#include <wlr/types/wlr_compositor.h>
#include <wlr/types/wlr_data_device.h>
#include <wlr/types/wlr_keyboard.h>
#include <wlr/types/wlr_layer_shell_v1.h>
#include <wlr/types/wlr_linux_dmabuf_v1.h>
#include <wlr/types/wlr_output.h>
#include <wlr/types/wlr_seat.h>
#include <wlr/types/wlr_shm.h>
#include <wlr/types/wlr_subcompositor.h>
#include <wlr/types/wlr_xdg_shell.h>
#include <wlr/xwayland.h>

#include "hswlroots.h"

// Listeners ---------------------------------------------------------------------

typedef void (*hswlr_callback)(void *context, void *data);

struct hswlr_listener {
  struct wl_listener listener;
  hswlr_callback callback;
  void *context;
};

static void hswlr_notify(struct wl_listener *listener, void *data) {
  struct hswlr_listener *self = wl_container_of(listener, self, listener);
  self->callback(self->context, data);
}

struct hswlr_listener *hswlr_listen(struct wl_signal *signal,
                                    hswlr_callback callback, void *context) {
  struct hswlr_listener *self = calloc(1, sizeof *self);
  if (!self)
    return NULL;
  self->listener.notify = hswlr_notify;
  self->callback = callback;
  self->context = context;
  wl_signal_add(signal, &self->listener);
  return self;
}

// Safe to call from inside the callback of the listener itself.
void hswlr_unlisten(struct hswlr_listener *self) {
  wl_list_remove(&self->listener.link);
  free(self);
}

// A signal which is not part of wlroots, for tests.
struct wl_signal *hswlr_signal_new(void) {
  struct wl_signal *signal = calloc(1, sizeof *signal);
  if (signal)
    wl_signal_init(signal);
  return signal;
}

void hswlr_signal_emit(struct wl_signal *signal, void *data) {
  wl_signal_emit(signal, data);
}

void hswlr_signal_free(struct wl_signal *signal) { free(signal); }

// Renderer, compositor and shells -------------------------------------------------

struct wlr_renderer *hswlr_pixman_renderer_create(void) {
  return wlr_pixman_renderer_create();
}

// Surfaces ------------------------------------------------------------------------

struct wl_signal *hswlr_surface_commit(struct wlr_surface *surface) {
  return &surface->events.commit;
}
struct wl_signal *hswlr_surface_map(struct wlr_surface *surface) {
  return &surface->events.map;
}
struct wl_signal *hswlr_surface_unmap(struct wlr_surface *surface) {
  return &surface->events.unmap;
}
struct wl_signal *hswlr_surface_destroy(struct wlr_surface *surface) {
  return &surface->events.destroy;
}
int hswlr_surface_mapped(struct wlr_surface *surface) { return surface->mapped; }

void hswlr_surface_send_frame_done(struct wlr_surface *surface) {
  struct timespec now;
  clock_gettime(CLOCK_MONOTONIC, &now);
  wlr_surface_send_frame_done(surface, &now);
}

// Size of the texture of the surface, or 0 if the surface has none.
int hswlr_surface_texture_size(struct wlr_surface *surface, uint32_t *width,
                               uint32_t *height) {
  struct wlr_texture *texture = wlr_surface_get_texture(surface);
  if (!texture)
    return 0;
  *width = texture->width;
  *height = texture->height;
  return 1;
}

// The scale of the buffer of the surface (wl_surface.set_buffer_scale) as of the
// latest commit: how many pixels of the buffer make one unit of the surface.
int hswlr_surface_scale(struct wlr_surface *surface) { return surface->current.scale; }

// The size of the surface in its own units, as wlroots works it out from the
// latest commit: the buffer divided by its scale.
void hswlr_surface_size(struct wlr_surface *surface, int *width, int *height) {
  *width = surface->current.width;
  *height = surface->current.height;
}

// DRM_FORMAT_ABGR8888, which is the bytes R, G, B, A in memory.
#define HSWLR_FORMAT_ABGR8888 0x34324241u

// Reads the pixels of the surface as RGBA bytes, row after row, `stride` bytes
// apart.
int hswlr_surface_read_rgba(struct wlr_surface *surface, uint8_t *data,
                            uint32_t stride) {
  struct wlr_texture *texture = wlr_surface_get_texture(surface);
  if (!texture)
    return 0;
  struct wlr_texture_read_pixels_options options = {
      .data = data,
      .format = HSWLR_FORMAT_ABGR8888,
      .stride = stride,
  };
  return wlr_texture_read_pixels(texture, &options);
}

// xdg-shell ---------------------------------------------------------------------

struct wl_signal *hswlr_xdg_shell_new_toplevel(struct wlr_xdg_shell *shell) {
  return &shell->events.new_toplevel;
}
struct wl_signal *hswlr_xdg_toplevel_destroy(struct wlr_xdg_toplevel *toplevel) {
  return &toplevel->events.destroy;
}
struct wl_signal *hswlr_xdg_toplevel_set_title(struct wlr_xdg_toplevel *toplevel) {
  return &toplevel->events.set_title;
}
struct wlr_surface *hswlr_xdg_toplevel_surface(struct wlr_xdg_toplevel *toplevel) {
  return toplevel->base->surface;
}
const char *hswlr_xdg_toplevel_title(struct wlr_xdg_toplevel *toplevel) {
  return toplevel->title;
}
// Whether the commit is the first one, which has to be answered with a
// configure event.
int hswlr_xdg_toplevel_initial_commit(struct wlr_xdg_toplevel *toplevel) {
  return toplevel->base->initial_commit;
}

// Seat ----------------------------------------------------------------------------

struct hswlr_keyboard {
  struct wlr_keyboard keyboard;
  struct wlr_seat *seat;
  struct wl_listener key;
  struct wl_listener modifiers;
};

static void hswlr_keyboard_on_key(struct wl_listener *listener, void *data) {
  struct hswlr_keyboard *self = wl_container_of(listener, self, key);
  struct wlr_keyboard_key_event *event = data;
  wlr_seat_set_keyboard(self->seat, &self->keyboard);
  wlr_seat_keyboard_notify_key(self->seat, event->time_msec, event->keycode,
                               event->state);
}

static void hswlr_keyboard_on_modifiers(struct wl_listener *listener, void *data) {
  struct hswlr_keyboard *self = wl_container_of(listener, self, modifiers);
  (void)data;
  wlr_seat_set_keyboard(self->seat, &self->keyboard);
  wlr_seat_keyboard_notify_modifiers(self->seat, &self->keyboard.modifiers);
}

static const struct wlr_keyboard_impl hswlr_keyboard_impl = {
    .name = "hswlroots-keyboard",
};

// A keyboard which the compositor itself drives, with the default keymap.
struct hswlr_keyboard *hswlr_keyboard_create(struct wlr_seat *seat) {
  struct hswlr_keyboard *self = calloc(1, sizeof *self);
  if (!self)
    return NULL;
  struct xkb_context *context = xkb_context_new(XKB_CONTEXT_NO_FLAGS);
  struct xkb_keymap *keymap =
      context ? xkb_keymap_new_from_names(context, NULL, XKB_KEYMAP_COMPILE_NO_FLAGS)
              : NULL;
  if (!keymap) {
    if (context)
      xkb_context_unref(context);
    free(self);
    return NULL;
  }
  wlr_keyboard_init(&self->keyboard, &hswlr_keyboard_impl, hswlr_keyboard_impl.name);
  wlr_keyboard_set_keymap(&self->keyboard, keymap);
  wlr_keyboard_set_repeat_info(&self->keyboard, 25, 600);
  xkb_keymap_unref(keymap);
  xkb_context_unref(context);
  self->seat = seat;
  self->key.notify = hswlr_keyboard_on_key;
  wl_signal_add(&self->keyboard.events.key, &self->key);
  self->modifiers.notify = hswlr_keyboard_on_modifiers;
  wl_signal_add(&self->keyboard.events.modifiers, &self->modifiers);
  wlr_seat_set_keyboard(seat, &self->keyboard);
  return self;
}

void hswlr_keyboard_destroy(struct hswlr_keyboard *self) {
  wl_list_remove(&self->key.link);
  wl_list_remove(&self->modifiers.link);
  wlr_keyboard_finish(&self->keyboard);
  free(self);
}

// Presses or releases the key with the evdev keycode. The seat hears of it
// through the listeners.
void hswlr_keyboard_key(struct hswlr_keyboard *self, uint32_t time_msec,
                        uint32_t keycode, int pressed) {
  struct wlr_keyboard_key_event event = {
      .time_msec = time_msec,
      .keycode = keycode,
      .update_state = true,
      .state = pressed ? WL_KEYBOARD_KEY_STATE_PRESSED : WL_KEYBOARD_KEY_STATE_RELEASED,
  };
  wlr_keyboard_notify_key(&self->keyboard, &event);
}

// Gives the keyboard focus to the surface.
void hswlr_keyboard_enter(struct hswlr_keyboard *self, struct wlr_surface *surface) {
  wlr_seat_set_keyboard(self->seat, &self->keyboard);
  wlr_seat_keyboard_notify_enter(self->seat, surface, self->keyboard.keycodes,
                                 self->keyboard.num_keycodes,
                                 &self->keyboard.modifiers);
}

// Buffers, without a renderer ---------------------------------------------------
//
// A compositor made without a renderer keeps the buffer of a surface as it is.
// The program reads the pixels of a shared memory buffer itself, or imports the
// DMA-BUF into the memory of its own GPU.

#define HSWLR_FORMAT_ARGB8888 0x34325241u
#define HSWLR_FORMAT_XRGB8888 0x34325258u
#define HSWLR_MOD_LINEAR 0ull

// The wl_shm global, with the two formats which every client has to support.
struct wlr_shm *hswlr_shm_create(struct wl_display *display) {
  static const uint32_t formats[] = {HSWLR_FORMAT_ARGB8888, HSWLR_FORMAT_XRGB8888};
  return wlr_shm_create(display, 2, formats, 2);
}

// Keeping the first buffer of a surface -------------------------------------------
//
// Without a renderer, the buffer of a surface lives only while the listeners of its
// commit run. wlroots tells of a subsurface when the commit of its parent adds it,
// which is after the subsurface has committed its first buffer, so a listener put
// on the subsurface then has missed that buffer. So the latest buffer of every
// surface is kept from its creation, until the compositor takes it with
// hswlr_surface_take_kept, which also ends the keeping.

struct hswlr_keeper {
  struct wl_listener commit;
  struct wl_listener destroy;
  struct wlr_surface *surface;
  struct wlr_buffer *kept;
  int taken;
};

static void hswlr_keeper_commit(struct wl_listener *listener, void *data) {
  (void)data;
  struct hswlr_keeper *keeper = wl_container_of(listener, keeper, commit);
  struct wlr_buffer *current = keeper->surface->current.buffer;
  if (current == keeper->kept)
    return;
  struct wlr_buffer *before = keeper->kept;
  keeper->kept = current ? wlr_buffer_lock(current) : NULL;
  if (before)
    wlr_buffer_unlock(before);
}

static void hswlr_keeper_free(struct hswlr_keeper *keeper) {
  wl_list_remove(&keeper->commit.link);
  wl_list_remove(&keeper->destroy.link);
  keeper->surface->data = NULL;
  if (keeper->kept)
    wlr_buffer_unlock(keeper->kept);
  free(keeper);
}

static void hswlr_keeper_destroy(struct wl_listener *listener, void *data) {
  (void)data;
  struct hswlr_keeper *keeper = wl_container_of(listener, keeper, destroy);
  hswlr_keeper_free(keeper);
}

struct hswlr_tracker {
  struct wl_listener new_surface;
  struct wl_listener destroy;
};

static void hswlr_tracker_new_surface(struct wl_listener *listener, void *data) {
  (void)listener;
  struct wlr_surface *surface = data;
  struct hswlr_keeper *keeper = calloc(1, sizeof *keeper);
  if (!keeper)
    return;
  keeper->surface = surface;
  keeper->commit.notify = hswlr_keeper_commit;
  keeper->destroy.notify = hswlr_keeper_destroy;
  wl_signal_add(&surface->events.commit, &keeper->commit);
  wl_signal_add(&surface->events.destroy, &keeper->destroy);
  surface->data = keeper;
}

static void hswlr_tracker_destroy(struct wl_listener *listener, void *data) {
  (void)data;
  struct hswlr_tracker *tracker = wl_container_of(listener, tracker, destroy);
  wl_list_remove(&tracker->new_surface.link);
  wl_list_remove(&tracker->destroy.link);
  free(tracker);
}

// Starts keeping the latest buffer of every surface which the compositor makes.
// Returns 0 on success.
int hswlr_compositor_keep_buffers(struct wlr_compositor *compositor) {
  struct hswlr_tracker *tracker = calloc(1, sizeof *tracker);
  if (!tracker)
    return 1;
  tracker->new_surface.notify = hswlr_tracker_new_surface;
  tracker->destroy.notify = hswlr_tracker_destroy;
  wl_signal_add(&compositor->events.new_surface, &tracker->new_surface);
  wl_signal_add(&compositor->events.destroy, &tracker->destroy);
  return 0;
}

// The buffer which was kept last, locked for the caller, who unlocks it. NULL if
// there is none. The surface is not kept any more after this.
struct wlr_buffer *hswlr_surface_take_kept(struct wlr_surface *surface) {
  struct hswlr_keeper *keeper = surface->data;
  if (!keeper || keeper->taken)
    return NULL;
  keeper->taken = 1;
  // From now on commits are ignored: the listener only compares with the kept one
  wl_list_remove(&keeper->commit.link);
  wl_list_init(&keeper->commit.link);
  struct wlr_buffer *taken = keeper->kept;
  keeper->kept = NULL;
  return taken;
}

// The buffer which the surface shows, or NULL.
struct wlr_buffer *hswlr_surface_buffer(struct wlr_surface *surface) {
  return surface->current.buffer;
}

void hswlr_buffer_size(struct wlr_buffer *buffer, int *width, int *height) {
  *width = buffer->width;
  *height = buffer->height;
}

// The box around what the last commit has damaged, in pixels of the buffer.
// Returns 0 if nothing was damaged.
int hswlr_surface_damage(struct wlr_surface *surface, int *x, int *y, int *width,
                         int *height) {
  if (!pixman_region32_not_empty(&surface->buffer_damage))
    return 0;
  pixman_box32_t *box = pixman_region32_extents(&surface->buffer_damage);
  *x = box->x1;
  *y = box->y1;
  *width = box->x2 - box->x1;
  *height = box->y2 - box->y1;
  return 1;
}

// Whether the pixels of the surface are all opaque.
int hswlr_surface_opaque(struct wlr_surface *surface) {
  pixman_box32_t whole = {0, 0, surface->current.width, surface->current.height};
  return pixman_region32_contains_rectangle(&surface->opaque_region, &whole) ==
         PIXMAN_REGION_IN;
}

// Why a copy has failed, which the copies return: 0 if they have not, and else one of
// these in the lower byte, and the number of errno, if there is one, above it.
#define HSWLR_COPY_UNREADABLE 1 // the buffer cannot be read as memory
#define HSWLR_COPY_MAP 2        // the file descriptor cannot be mapped (errno)
#define HSWLR_COPY_FORMAT 3     // the format is not ARGB8888 or XRGB8888
#define HSWLR_COPY_MEMORY 4     // there is no memory for a row

// Copies a box of pixels, as the bytes B, G, R, A of a little-endian ARGB8888
// pixel, to the same place in the destination. A format without alpha gets an
// opaque one. The box is clipped to the size of the source, whatever the client has
// said. Returns 0, or why it could not.
static int hswlr_copy_box(const uint8_t *data, size_t stride, uint32_t format,
                          int source_width, int source_height, uint8_t *destination,
                          uint32_t destination_stride, int x, int y, int width,
                          int height) {
  if (format != HSWLR_FORMAT_ARGB8888 && format != HSWLR_FORMAT_XRGB8888)
    return HSWLR_COPY_FORMAT;
  if (x < 0) { width += x; x = 0; }
  if (y < 0) { height += y; y = 0; }
  if (x + width > source_width) width = source_width - x;
  if (y + height > source_height) height = source_height - y;
  // The source may be memory of a GPU, which the CPU reads very slowly with loads of
  // one pixel, and the destination is written to and never read. So a row is read
  // by memcpy, which moves it in wide loads, into a buffer in the cache, and the
  // pixels are made opaque there.
  uint32_t *row_buffer = NULL;
  if (format == HSWLR_FORMAT_XRGB8888 && width > 0) {
    row_buffer = malloc((size_t)width * 4);
    if (!row_buffer)
      return HSWLR_COPY_MEMORY;
  }
  for (int row = y; row < y + height; row++) {
    const uint8_t *from = data + (size_t)row * stride + (size_t)x * 4;
    uint8_t *to = destination + (size_t)row * destination_stride + (size_t)x * 4;
    if (format == HSWLR_FORMAT_ARGB8888) {
      memcpy(to, from, (size_t)width * 4);
    } else {
      memcpy(row_buffer, from, (size_t)width * 4);
      uint32_t *target = (uint32_t *)to;
      for (int column = 0; column < width; column++)
        target[column] = row_buffer[column] | 0xff000000u;
    }
  }
  free(row_buffer);
  return 0;
}

// Copies a box of the pixels of a buffer in shared memory. Returns 0, or why it could
// not.
int hswlr_buffer_copy_bgra(struct wlr_buffer *buffer, uint8_t *destination,
                           uint32_t destination_stride, int x, int y, int width,
                           int height) {
  void *data;
  uint32_t format;
  size_t stride;
  if (!wlr_buffer_begin_data_ptr_access(buffer, WLR_BUFFER_DATA_PTR_ACCESS_READ,
                                        &data, &format, &stride))
    return HSWLR_COPY_UNREADABLE;
  int failure = hswlr_copy_box(data, stride, format, buffer->width, buffer->height,
                          destination, destination_stride, x, y, width, height);
  wlr_buffer_end_data_ptr_access(buffer);
  return failure;
}

// Copies a box of the pixels of a linear DMA-BUF by mapping it, which works on any
// GPU whose memory the CPU can reach. The kernel makes the start of the access
// wait for whoever is still drawing on it. Returns 0, or why it could not: a buffer
// which the driver does not let the CPU map is one of the reasons.
int hswlr_dmabuf_copy_bgra(int fd, uint32_t format, uint32_t offset, uint32_t stride,
                           int source_width, int source_height, uint8_t *destination,
                           uint32_t destination_stride, int x, int y, int width,
                           int height) {
  size_t length = (size_t)offset + (size_t)stride * source_height;
  void *map = mmap(NULL, length, PROT_READ, MAP_SHARED, fd, 0);
  if (map == MAP_FAILED)
    return HSWLR_COPY_MAP | (errno << 8);
  struct dma_buf_sync sync = {.flags = DMA_BUF_SYNC_START | DMA_BUF_SYNC_READ};
  // Not every file descriptor is a DMA-BUF, so a failure only means no waiting
  ioctl(fd, DMA_BUF_IOCTL_SYNC, &sync);
  int failure = hswlr_copy_box((const uint8_t *)map + offset, stride, format, source_width,
                          source_height, destination, destination_stride, x, y, width,
                          height);
  sync.flags = DMA_BUF_SYNC_END | DMA_BUF_SYNC_READ;
  ioctl(fd, DMA_BUF_IOCTL_SYNC, &sync);
  munmap(map, length);
  return failure;
}

// Whether whoever draws on the DMA-BUF is done. A buffer which cannot say, or is not
// a DMA-BUF, counts as done.
int hswlr_dmabuf_ready(int fd) {
  struct dma_buf_export_sync_file request = {.flags = DMA_BUF_SYNC_READ, .fd = -1};
  if (ioctl(fd, DMA_BUF_IOCTL_EXPORT_SYNC_FILE, &request) < 0)
    return 1;
  struct pollfd waiting = {.fd = request.fd, .events = POLLIN};
  int result = poll(&waiting, 1, 0);
  close(request.fd);
  return result != 0;
}

// The attributes of a DMA-BUF buffer, as 5 + 3 * 4 numbers: width, height,
// format, modifier, number of planes, and for every plane the file descriptor,
// the offset and the stride. The file descriptors belong to the buffer.
int hswlr_buffer_dmabuf(struct wlr_buffer *buffer, int64_t *out) {
  struct wlr_dmabuf_attributes attributes;
  if (!wlr_buffer_get_dmabuf(buffer, &attributes))
    return 0;
  out[0] = attributes.width;
  out[1] = attributes.height;
  out[2] = attributes.format;
  out[3] = (int64_t)attributes.modifier;
  out[4] = attributes.n_planes;
  for (int i = 0; i < 4; i++) {
    out[5 + 3 * i] = i < attributes.n_planes ? attributes.fd[i] : -1;
    out[6 + 3 * i] = i < attributes.n_planes ? attributes.offset[i] : 0;
    out[7 + 3 * i] = i < attributes.n_planes ? attributes.stride[i] : 0;
  }
  return 1;
}

// Accepts the DMA-BUFs which are one plane of the linear layout, which is what
// the compositor can show.
static bool hswlr_dmabuf_check(struct wlr_dmabuf_attributes *attributes, void *data) {
  (void)data;
  return attributes->n_planes == 1 && attributes->modifier == HSWLR_MOD_LINEAR;
}

// The linux-dmabuf-v1 global, which offers ARGB8888 and XRGB8888 in the linear
// layout, to be allocated on the DRM device with the number `device`.
struct wlr_linux_dmabuf_v1 *hswlr_linux_dmabuf_create(struct wl_display *display,
                                                       uint64_t device) {
  struct wlr_linux_dmabuf_feedback_v1 feedback = {.main_device = (dev_t)device};
  wl_array_init(&feedback.tranches);
  struct wlr_linux_dmabuf_feedback_v1_tranche *tranche =
      wlr_linux_dmabuf_feedback_add_tranche(&feedback);
  if (!tranche)
    return NULL;
  tranche->target_device = (dev_t)device;
  wlr_drm_format_set_add(&tranche->formats, HSWLR_FORMAT_ARGB8888, HSWLR_MOD_LINEAR);
  wlr_drm_format_set_add(&tranche->formats, HSWLR_FORMAT_XRGB8888, HSWLR_MOD_LINEAR);
  struct wlr_linux_dmabuf_v1 *manager =
      wlr_linux_dmabuf_v1_create(display, 4, &feedback);
  wlr_linux_dmabuf_feedback_v1_finish(&feedback);
  if (manager)
    wlr_linux_dmabuf_v1_set_check_dmabuf_callback(manager, hswlr_dmabuf_check, NULL);
  return manager;
}

// The signal of a buffer which is emitted when it is destroyed.
struct wl_signal *hswlr_buffer_destroy(struct wlr_buffer *buffer) {
  return &buffer->events.destroy;
}

// Outputs -----------------------------------------------------------------------
//
// An output gives the clients a wl_output, which many of them refuse to start
// without. Nothing is drawn on it: it only tells the clients how large the screen
// is.

struct wlr_backend *hswlr_headless_backend_create(struct wl_display *display) {
  return wlr_headless_backend_create(wl_display_get_event_loop(display));
}

static int hswlr_output_set_mode(struct wlr_output *output, int width, int height) {
  struct wlr_output_state state;
  wlr_output_state_init(&state);
  wlr_output_state_set_enabled(&state, true);
  wlr_output_state_set_custom_mode(&state, width, height, 60000);
  bool ok = wlr_output_commit_state(output, &state);
  wlr_output_state_finish(&state);
  return ok;
}

// Makes an output of the given size, and the wl_output for it. Returns NULL if it
// cannot be made.
struct wlr_output *hswlr_output_create(struct wlr_backend *backend,
                                       struct wl_display *display, int width, int height) {
  struct wlr_output *output = wlr_headless_add_output(backend, width, height);
  if (!output)
    return NULL;
  if (!hswlr_output_set_mode(output, width, height)) {
    wlr_output_destroy(output);
    return NULL;
  }
  wlr_output_create_global(output, display);
  return output;
}

// Gives the output a scale, which the clients hear of through wl_output. The
// size of the output in pixels stays what it is: it is the clients which draw
// with that many more pixels for every unit of their windows.
int hswlr_output_set_scale(struct wlr_output *output, float scale) {
  struct wlr_output_state state;
  wlr_output_state_init(&state);
  wlr_output_state_set_scale(&state, scale);
  bool ok = wlr_output_commit_state(output, &state);
  wlr_output_state_finish(&state);
  return ok;
}

float hswlr_output_scale(struct wlr_output *output) { return output->scale; }

int hswlr_output_resize(struct wlr_output *output, int width, int height) {
  return hswlr_output_set_mode(output, width, height);
}

// xdg-shell: app id, geometry, hit testing and popups -----------------------------

struct wl_signal *hswlr_xdg_toplevel_set_app_id(struct wlr_xdg_toplevel *toplevel) {
  return &toplevel->events.set_app_id;
}
const char *hswlr_xdg_toplevel_app_id(struct wlr_xdg_toplevel *toplevel) {
  return toplevel->app_id;
}

// The box of the window inside of its surface, which leaves out what a client
// draws around it, such as shadows.
void hswlr_xdg_toplevel_geometry(struct wlr_xdg_toplevel *toplevel, int *x, int *y,
                                 int *width, int *height) {
  struct wlr_box box = toplevel->base->geometry;
  *x = box.x;
  *y = box.y;
  *width = box.width;
  *height = box.height;
}

// The surface of the window, or of one of its subsurfaces, at the position in
// surface coordinates, and the position in the coordinates of that surface.
struct wlr_surface *hswlr_xdg_toplevel_surface_at(struct wlr_xdg_toplevel *toplevel,
                                                  double x, double y, double *sub_x,
                                                  double *sub_y) {
  return wlr_xdg_surface_surface_at(toplevel->base, x, y, sub_x, sub_y);
}

// The same for the popups of the window, and the popups of those.
struct wlr_surface *hswlr_xdg_toplevel_popup_surface_at(struct wlr_xdg_toplevel *toplevel,
                                                        double x, double y,
                                                        double *sub_x, double *sub_y) {
  return wlr_xdg_surface_popup_surface_at(toplevel->base, x, y, sub_x, sub_y);
}

struct wl_signal *hswlr_xdg_toplevel_new_popup(struct wlr_xdg_toplevel *toplevel) {
  return &toplevel->base->events.new_popup;
}

struct wl_signal *hswlr_xdg_popup_new_popup(struct wlr_xdg_popup *popup) {
  return &popup->base->events.new_popup;
}
struct wl_signal *hswlr_xdg_popup_destroy(struct wlr_xdg_popup *popup) {
  return &popup->events.destroy;
}
struct wlr_surface *hswlr_xdg_popup_surface(struct wlr_xdg_popup *popup) {
  return popup->base->surface;
}
// The surface which the popup belongs to. NULL if it has none any more.
struct wlr_surface *hswlr_xdg_popup_parent(struct wlr_xdg_popup *popup) {
  return popup->parent;
}
// Where the popup is, in the coordinates of its parent surface.
void hswlr_xdg_popup_position(struct wlr_xdg_popup *popup, double *x, double *y) {
  wlr_xdg_popup_get_position(popup, x, y);
}
void hswlr_xdg_popup_geometry(struct wlr_xdg_popup *popup, int *x, int *y, int *width,
                              int *height) {
  struct wlr_box box = popup->base->geometry;
  *x = box.x;
  *y = box.y;
  *width = box.width;
  *height = box.height;
}
// Where the surface of the popup is, in the coordinates of the surface of the window
// which it belongs to, however many popups are between them. The position of a popup
// is in the coordinates of its parent surface, so those of the popups above it are
// added.
void hswlr_xdg_popup_surface_origin(struct wlr_xdg_popup *popup, double *x, double *y) {
  wlr_xdg_popup_get_position(popup, x, y);
  struct wlr_xdg_popup *above = wlr_xdg_popup_try_from_wlr_surface(popup->parent);
  while (above) {
    double above_x, above_y;
    wlr_xdg_popup_get_position(above, &above_x, &above_y);
    *x += above_x;
    *y += above_y;
    above = wlr_xdg_popup_try_from_wlr_surface(above->parent);
  }
}
struct wlr_surface *hswlr_xdg_popup_surface_at(struct wlr_xdg_popup *popup, double x,
                                               double y, double *sub_x, double *sub_y) {
  return wlr_xdg_surface_surface_at(popup->base, x, y, sub_x, sub_y);
}
struct wlr_surface *hswlr_xdg_popup_popup_surface_at(struct wlr_xdg_popup *popup,
                                                     double x, double y, double *sub_x,
                                                     double *sub_y) {
  return wlr_xdg_surface_popup_surface_at(popup->base, x, y, sub_x, sub_y);
}

// wlr-layer-shell -----------------------------------------------------------------

struct wlr_layer_shell_v1 *hswlr_layer_shell_create(struct wl_display *display,
                                                    uint32_t version) {
  return wlr_layer_shell_v1_create(display, version);
}
struct wl_signal *hswlr_layer_shell_new_surface(struct wlr_layer_shell_v1 *shell) {
  return &shell->events.new_surface;
}
struct wlr_surface *hswlr_layer_surface_surface(struct wlr_layer_surface_v1 *layer) {
  return layer->surface;
}
struct wl_signal *hswlr_layer_surface_destroy(struct wlr_layer_surface_v1 *layer) {
  return &layer->events.destroy;
}
struct wl_signal *hswlr_layer_surface_new_popup(struct wlr_layer_surface_v1 *layer) {
  return &layer->events.new_popup;
}
int hswlr_layer_surface_initial_commit(struct wlr_layer_surface_v1 *layer) {
  return layer->initial_commit;
}
// The size which the client asks for; 0 in a direction means as much as there is.
void hswlr_layer_surface_desired_size(struct wlr_layer_surface_v1 *layer, uint32_t *width,
                                      uint32_t *height) {
  *width = layer->current.desired_width;
  *height = layer->current.desired_height;
}
// Whether the latest commit has changed the size which the client asks for.
int hswlr_layer_surface_size_changed(struct wlr_layer_surface_v1 *layer) {
  return (layer->current.committed & WLR_LAYER_SURFACE_V1_STATE_DESIRED_SIZE) != 0;
}
// A combination of 1 (top), 2 (bottom), 4 (left) and 8 (right).
uint32_t hswlr_layer_surface_anchor(struct wlr_layer_surface_v1 *layer) {
  return layer->current.anchor;
}
// 0: background, 1: bottom, 2: top, 3: overlay.
int hswlr_layer_surface_layer(struct wlr_layer_surface_v1 *layer) {
  return (int)layer->current.layer;
}
// 0: no keyboard, 1: exclusive, 2: when it is asked for.
int hswlr_layer_surface_keyboard_interactivity(struct wlr_layer_surface_v1 *layer) {
  return (int)layer->current.keyboard_interactive;
}
uint32_t hswlr_layer_surface_configure(struct wlr_layer_surface_v1 *layer, uint32_t width,
                                       uint32_t height) {
  return wlr_layer_surface_v1_configure(layer, width, height);
}
// Tells the client that its surface is closed, and destroys it.
void hswlr_layer_surface_close(struct wlr_layer_surface_v1 *layer) {
  wlr_layer_surface_v1_destroy(layer);
}
const char *hswlr_layer_surface_namespace(struct wlr_layer_surface_v1 *layer) {
  return layer->namespace;
}

// Subsurfaces ---------------------------------------------------------------------

struct wl_signal *hswlr_surface_new_subsurface(struct wlr_surface *surface) {
  return &surface->events.new_subsurface;
}
struct wl_signal *hswlr_subsurface_destroy(struct wlr_subsurface *subsurface) {
  return &subsurface->events.destroy;
}
struct wlr_surface *hswlr_subsurface_surface(struct wlr_subsurface *subsurface) {
  return subsurface->surface;
}
// The position in the coordinates of the parent surface.
void hswlr_subsurface_position(struct wlr_subsurface *subsurface, int *x, int *y) {
  *x = subsurface->current.x;
  *y = subsurface->current.y;
}

struct hswlr_tree {
  size_t count;
  size_t capacity;
  struct wlr_surface **surfaces;
  int *xs;
  int *ys;
};

static void hswlr_tree_visit(struct wlr_surface *surface, int x, int y, void *data) {
  struct hswlr_tree *tree = data;
  if (tree->count < tree->capacity) {
    tree->surfaces[tree->count] = surface;
    tree->xs[tree->count] = x;
    tree->ys[tree->count] = y;
  }
  tree->count++;
}

// The number of the mapped surfaces in the tree of the surface, itself included.
size_t hswlr_surface_tree_count(struct wlr_surface *surface) {
  struct hswlr_tree tree = {0};
  wlr_surface_for_each_surface(surface, hswlr_tree_visit, &tree);
  return tree.count;
}

// Fills the arrays with the mapped surfaces of the tree, from the root to the
// leaves, which is the order of drawing, and their positions relative to the root.
// Returns how many there are, which may be more than `capacity` if the tree has
// grown since it was counted.
size_t hswlr_surface_tree_fill(struct wlr_surface *surface, struct wlr_surface **surfaces,
                               int *xs, int *ys, size_t capacity) {
  struct hswlr_tree tree = {0, capacity, surfaces, xs, ys};
  wlr_surface_for_each_surface(surface, hswlr_tree_visit, &tree);
  return tree.count;
}

// The cursor which a client asks for -------------------------------------------------

struct wl_signal *hswlr_seat_request_set_cursor(struct wlr_seat *seat) {
  return &seat->events.request_set_cursor;
}
// The surface to show as the cursor, or NULL to hide it.
struct wlr_surface *hswlr_cursor_request_surface(
    struct wlr_seat_pointer_request_set_cursor_event *event) {
  return event->surface;
}
void hswlr_cursor_request_hotspot(struct wlr_seat_pointer_request_set_cursor_event *event,
                                  int *x, int *y) {
  *x = event->hotspot_x;
  *y = event->hotspot_y;
}
// Whether the request comes from the client which has the pointer. A request of
// another client is to be ignored.
int hswlr_cursor_request_allowed(struct wlr_seat *seat,
                                 struct wlr_seat_pointer_request_set_cursor_event *event) {
  return event->seat_client == seat->pointer_state.focused_client;
}

// The selection (the clipboard) -----------------------------------------------------

struct wl_signal *hswlr_seat_request_set_selection(struct wlr_seat *seat) {
  return &seat->events.request_set_selection;
}
// Makes the source which a client offered the selection of the seat, as that client
// asked, or clears the selection when it offered none. The serial is the one of the
// request, which wlroots checks against the latest input of the client.
void hswlr_selection_obey(struct wlr_seat *seat,
                          struct wlr_seat_request_set_selection_event *event) {
  wlr_seat_set_selection(seat, event->source, event->serial);
}

// The text of a copy, which the compositor reads out of a client to give the PC, and
// which it offers to the clients when the PC copies.

// The mime type which carries the text of a source, the best of those it offers, or NULL.
static const char *text_mime_of(const struct wlr_data_source *source) {
  const char *chosen = NULL;
  int best = 99;
  char **mime;
  wl_array_for_each(mime, &source->mime_types) {
    int rank = !strcmp(*mime, "text/plain;charset=utf-8") ? 0
             : !strcmp(*mime, "UTF8_STRING")              ? 1
             : !strcmp(*mime, "text/plain")               ? 2
                                                          : 99;
    if (rank < best) {
      best = rank;
      chosen = *mime;
    }
  }
  return chosen;
}

// Asks the source of the copy for its text, and gives the read end of the pipe it will be
// written to, which does not block; or -1 when the copy has no text. The client writes
// when it hears of the request, so the end is read while the frames go by, never waited on.
int hswlr_selection_read_text(struct wlr_seat_request_set_selection_event *event) {
  struct wlr_data_source *source = event->source;
  if (source == NULL) return -1;
  const char *mime = text_mime_of(source);
  if (mime == NULL) return -1;
  int fds[2];
  if (pipe(fds) != 0) return -1;
  fcntl(fds[0], F_SETFD, FD_CLOEXEC);
  fcntl(fds[1], F_SETFD, FD_CLOEXEC);
  fcntl(fds[0], F_SETFL, fcntl(fds[0], F_GETFL) | O_NONBLOCK);
  // The write end is closed by the source once it has been handed over
  wlr_data_source_send(source, mime, fds[1]);
  return fds[0];
}

// What was read: the number of bytes (above 0), 0 at the end, -1 when there is nothing yet,
// and -2 on an error.
long hswlr_read_chunk(int fd, void *buffer, size_t size) {
  ssize_t n = read(fd, buffer, size);
  if (n >= 0) return (long)n;
  return (errno == EAGAIN || errno == EINTR) ? -1 : -2;
}

void hswlr_close_fd(int fd) { close(fd); }

struct text_source {
  struct wlr_data_source base;
  char *text;
  size_t length;
};

static const char *const offered_mimes[] = {"text/plain;charset=utf-8", "text/plain",
                                            "UTF8_STRING", "TEXT", "STRING"};

static void text_source_send(struct wlr_data_source *base, const char *mime, int32_t fd) {
  struct text_source *source = wl_container_of(base, source, base);
  int known = 0;
  for (size_t i = 0; i < sizeof offered_mimes / sizeof *offered_mimes; i++)
    if (!strcmp(mime, offered_mimes[i])) known = 1;
  if (known) {
    // A reader which does not read for a second is given up on, so that it cannot stop the game
    fcntl(fd, F_SETFL, fcntl(fd, F_GETFL) | O_NONBLOCK);
    size_t done = 0;
    while (done < source->length) {
      ssize_t n = write(fd, source->text + done, source->length - done);
      if (n > 0) {
        done += (size_t)n;
        continue;
      }
      if (n < 0 && errno == EINTR) continue;
      if (n < 0 && errno == EAGAIN) {
        struct pollfd p = {.fd = fd, .events = POLLOUT};
        if (poll(&p, 1, 1000) > 0) continue;
      }
      break;
    }
  }
  close(fd);
}

static void text_source_destroy(struct wlr_data_source *base) {
  struct text_source *source = wl_container_of(base, source, base);
  free(source->text);
  free(source);
}

static const struct wlr_data_source_impl text_source_impl = {
    .send = text_source_send,
    .destroy = text_source_destroy,
};

// Makes the text the selection of the seat, as a copy of the compositor. The seat owns the
// source from then on and frees it when the selection is replaced. Returns 0 on success.
int hswlr_selection_offer_text(struct wlr_seat *seat, const char *text, size_t length) {
  struct text_source *source = calloc(1, sizeof *source);
  if (source == NULL) return -1;
  source->text = malloc(length > 0 ? length : 1);
  if (source->text == NULL) {
    free(source);
    return -1;
  }
  memcpy(source->text, text, length);
  source->length = length;
  wlr_data_source_init(&source->base, &text_source_impl);
  for (size_t i = 0; i < sizeof offered_mimes / sizeof *offered_mimes; i++) {
    char **slot = wl_array_add(&source->base.mime_types, sizeof(char *));
    // wlroots frees the names with the source
    if (slot != NULL) *slot = strdup(offered_mimes[i]);
  }
  wlr_seat_set_selection(seat, &source->base, wl_display_next_serial(seat->display));
  return 0;
}

// Drag and drop ------------------------------------------------------------------------

struct wl_signal *hswlr_seat_request_start_drag(struct wlr_seat *seat) {
  return &seat->events.request_start_drag;
}
// Starts the drag which a client asked for, if the request is from the client which holds
// the button it was pressed with (the serial is the one of that press); else the drag is
// refused, and its source is told that it was cancelled. Returns 1 if it started.
int hswlr_drag_obey(struct wlr_seat *seat, struct wlr_seat_request_start_drag_event *event) {
  if (wlr_seat_validate_pointer_grab_serial(seat, event->origin, event->serial)) {
    wlr_seat_start_pointer_drag(seat, event->drag, event->serial);
    return 1;
  }
  if (event->drag->source != NULL) wlr_data_source_destroy(event->drag->source);
  return 0;
}

// The surface of the icon which the client of the drag gave it, or NULL.
struct wlr_surface *hswlr_drag_request_icon(struct wlr_seat_request_start_drag_event *event) {
  return event->drag->icon != NULL ? event->drag->icon->surface : NULL;
}

// Whether a drag is going on.
int hswlr_seat_dragging(struct wlr_seat *seat) { return seat->drag != NULL; }

// Whether the commit being handled is the first one of the popup, which the
// compositor has to answer with a configure event.
int hswlr_xdg_popup_initial_commit(struct wlr_xdg_popup *popup) {
  return popup->base->initial_commit;
}
void hswlr_xdg_popup_schedule_configure(struct wlr_xdg_popup *popup) {
  wlr_xdg_surface_schedule_configure(popup->base);
}

// Xwayland ----------------------------------------------------------------------

struct wlr_xwayland *hswlr_xwayland_create(struct wl_display *display,
                                           struct wlr_compositor *compositor,
                                           int lazy) {
  return wlr_xwayland_create(display, compositor, lazy != 0);
}
void hswlr_xwayland_set_seat(struct wlr_xwayland *xwayland,
                             struct wlr_seat *seat) {
  wlr_xwayland_set_seat(xwayland, seat);
}
const char *hswlr_xwayland_display_name(struct wlr_xwayland *xwayland) {
  return xwayland->display_name;
}
struct wl_signal *hswlr_xwayland_new_surface(struct wlr_xwayland *xwayland) {
  return &xwayland->events.new_surface;
}
struct wl_signal *hswlr_xwayland_ready(struct wlr_xwayland *xwayland) {
  return &xwayland->events.ready;
}

struct wl_signal *hswlr_xwayland_surface_destroy(struct wlr_xwayland_surface *xsurface) {
  return &xsurface->events.destroy;
}
struct wl_signal *hswlr_xwayland_surface_associate(struct wlr_xwayland_surface *xsurface) {
  return &xsurface->events.associate;
}
struct wl_signal *hswlr_xwayland_surface_dissociate(struct wlr_xwayland_surface *xsurface) {
  return &xsurface->events.dissociate;
}
struct wl_signal *hswlr_xwayland_surface_request_configure(struct wlr_xwayland_surface *xsurface) {
  return &xsurface->events.request_configure;
}
struct wl_signal *hswlr_xwayland_surface_set_title(struct wlr_xwayland_surface *xsurface) {
  return &xsurface->events.set_title;
}
struct wl_signal *hswlr_xwayland_surface_set_override_redirect(struct wlr_xwayland_surface *xsurface) {
  return &xsurface->events.set_override_redirect;
}
struct wlr_surface *hswlr_xwayland_surface_surface(struct wlr_xwayland_surface *xsurface) {
  return xsurface->surface;
}
int hswlr_xwayland_surface_override_redirect(struct wlr_xwayland_surface *xsurface) {
  return xsurface->override_redirect;
}
// Whether the window is a popup of another window: one which the window manager leaves alone
// (override_redirect), or one which it manages but whose type says it is a menu, a drop-down list
// or a tooltip.
int hswlr_xwayland_surface_is_popup(struct wlr_xwayland_surface *xsurface) {
  if (xsurface->override_redirect) return 1;
  static const enum wlr_xwayland_net_wm_window_type popups[] = {
      WLR_XWAYLAND_NET_WM_WINDOW_TYPE_MENU,       WLR_XWAYLAND_NET_WM_WINDOW_TYPE_DROPDOWN_MENU,
      WLR_XWAYLAND_NET_WM_WINDOW_TYPE_POPUP_MENU, WLR_XWAYLAND_NET_WM_WINDOW_TYPE_TOOLTIP,
      WLR_XWAYLAND_NET_WM_WINDOW_TYPE_COMBO,
  };
  for (size_t i = 0; i < sizeof popups / sizeof *popups; i++)
    if (wlr_xwayland_surface_has_window_type(xsurface, popups[i])) return 1;
  return 0;
}
int hswlr_xwayland_surface_wants_focus(struct wlr_xwayland_surface *xsurface) {
  if (hswlr_xwayland_surface_is_popup(xsurface))
    return wlr_xwayland_surface_override_redirect_wants_focus(xsurface);
  return 1;
}
void hswlr_xwayland_surface_geometry(struct wlr_xwayland_surface *xsurface,
                                     int *x, int *y, int *width, int *height) {
  *x = xsurface->x;
  *y = xsurface->y;
  *width = xsurface->width;
  *height = xsurface->height;
}
struct wlr_xwayland_surface *hswlr_xwayland_surface_parent(struct wlr_xwayland_surface *xsurface) {
  return xsurface->parent;
}
const char *hswlr_xwayland_surface_title(struct wlr_xwayland_surface *xsurface) {
  return xsurface->title;
}
const char *hswlr_xwayland_surface_class(struct wlr_xwayland_surface *xsurface) {
  return xsurface->class;
}
void hswlr_xwayland_surface_configure(struct wlr_xwayland_surface *xsurface,
                                      int x, int y, int width, int height) {
  wlr_xwayland_surface_configure(xsurface, x, y, width, height);
}
void hswlr_xwayland_surface_activate(struct wlr_xwayland_surface *xsurface, int activated) {
  wlr_xwayland_surface_activate(xsurface, activated != 0);
}
void hswlr_xwayland_surface_offer_focus(struct wlr_xwayland_surface *xsurface) {
  wlr_xwayland_surface_offer_focus(xsurface);
}
void hswlr_xwayland_surface_close(struct wlr_xwayland_surface *xsurface) {
  wlr_xwayland_surface_close(xsurface);
}
void hswlr_xwayland_configure_event(void *data,
                                    struct wlr_xwayland_surface **xsurface,
                                    int *x, int *y, int *width, int *height) {
  struct wlr_xwayland_surface_configure_event *event = data;
  *xsurface = event->surface;
  *x = event->x;
  *y = event->y;
  *width = event->width;
  *height = event->height;
}

// Maps a surface which has a buffer and is not mapped. Xwayland maps a surface only on a commit
// after the window is associated with it, so a window whose client committed first and has
// nothing more to draw (a message box) would stay unmapped.
int hswlr_surface_map_buffered(struct wlr_surface *surface) {
  if (surface->mapped || !wlr_surface_has_buffer(surface))
    return 0;
  wlr_surface_map(surface);
  return 1;
}
