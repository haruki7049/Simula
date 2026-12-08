// A buffer in plain memory, to test what reads buffers.

#define _GNU_SOURCE
#include <stdint.h>
#include <stdlib.h>
#include <wlr/interfaces/wlr_buffer.h>
#include <wlr/types/wlr_buffer.h>

struct test_buffer {
  struct wlr_buffer base;
  uint32_t *pixels;
  uint32_t format;
};

static int destroyed;

static void test_buffer_destroy(struct wlr_buffer *buffer) {
  struct test_buffer *self = (struct test_buffer *)buffer;
  destroyed++;
  free(self->pixels);
  free(self);
}

static bool test_buffer_begin(struct wlr_buffer *buffer, uint32_t flags, void **data,
                              uint32_t *format, size_t *stride) {
  (void)flags;
  struct test_buffer *self = (struct test_buffer *)buffer;
  *data = self->pixels;
  *format = self->format;
  *stride = (size_t)buffer->width * 4;
  return true;
}

static void test_buffer_end(struct wlr_buffer *buffer) { (void)buffer; }

static const struct wlr_buffer_impl test_buffer_impl = {
    .destroy = test_buffer_destroy,
    .begin_data_ptr_access = test_buffer_begin,
    .end_data_ptr_access = test_buffer_end,
};

struct wlr_buffer *test_buffer_create(int width, int height, uint32_t format) {
  struct test_buffer *self = calloc(1, sizeof *self);
  self->pixels = calloc((size_t)width * height, 4);
  self->format = format;
  wlr_buffer_init(&self->base, &test_buffer_impl, width, height);
  return &self->base;
}

// A buffer which cannot be read as memory, like one of a GPU which is not a DMA-BUF either.
static void unreadable_destroy(struct wlr_buffer *buffer) { free(buffer); }

static const struct wlr_buffer_impl unreadable_impl = {.destroy = unreadable_destroy};

struct wlr_buffer *test_buffer_create_unreadable(int width, int height) {
  struct wlr_buffer *buffer = calloc(1, sizeof *buffer);
  wlr_buffer_init(buffer, &unreadable_impl, width, height);
  return buffer;
}

void test_buffer_free_unreadable(struct wlr_buffer *buffer) { wlr_buffer_drop(buffer); }

void test_buffer_set(struct wlr_buffer *buffer, int x, int y, uint32_t pixel) {
  struct test_buffer *self = (struct test_buffer *)buffer;
  self->pixels[(size_t)y * buffer->width + x] = pixel;
}

void test_buffer_free(struct wlr_buffer *buffer) { wlr_buffer_drop(buffer); }

int test_buffer_destroyed_count(void) { return destroyed; }

#include <sys/mman.h>
#include <unistd.h>

// A file descriptor of memory, for what reads a DMA-BUF through its descriptor.
int test_memfd_create(size_t size) {
  int fd = memfd_create("test", 0);
  if (fd >= 0 && ftruncate(fd, size) != 0) {
    close(fd);
    return -1;
  }
  return fd;
}

void test_memfd_set(int fd, size_t offset, uint32_t value) {
  uint32_t *map = mmap(NULL, offset + 4, PROT_READ | PROT_WRITE, MAP_SHARED, fd, 0);
  map[offset / 4] = value;
  munmap(map, offset + 4);
}
