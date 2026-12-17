#ifndef HSWLROOTS_H
#define HSWLROOTS_H

#include <stdint.h>

struct wlr_buffer;

// The copies of pixels (see hswlroots.c). They return 0, or why they could not copy: one of the
// HSWLR_COPY_* numbers in the lower byte, and the number of errno, if there is one, above it.
// Wlroots/Buffer.hsc has the same numbers.
int hswlr_buffer_copy_bgra(struct wlr_buffer *buffer, uint8_t *destination,
                           uint32_t destination_stride, int x, int y, int width,
                           int height);
int hswlr_dmabuf_copy_bgra(int fd, uint32_t format, uint32_t offset, uint32_t stride,
                           int source_width, int source_height, uint8_t *destination,
                           uint32_t destination_stride, int x, int y, int width,
                           int height);

#endif
