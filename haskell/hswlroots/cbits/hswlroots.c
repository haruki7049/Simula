// The copies of pixels out of the buffers of the clients, which are the one part of the bindings
// which stays in C: the maintainer decided so after measuring a version in Haskell against this one
// (`hswlroots-copy-bench` in hswlroots-tests). Everything else is in the modules of Wlroots, with
// hsc2hs and foreign import capi.

#include <errno.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <sys/mman.h>
#include <linux/dma-buf.h>

#include <wlr/types/wlr_buffer.h>

#include "hswlroots.h"

// DRM_FORMAT_ARGB8888 and DRM_FORMAT_XRGB8888
#define HSWLR_FORMAT_ARGB8888 0x34325241u
#define HSWLR_FORMAT_XRGB8888 0x34325258u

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
