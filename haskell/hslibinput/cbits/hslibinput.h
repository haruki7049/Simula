#ifndef HSLIBINPUT_H
#define HSLIBINPUT_H

#include <stdint.h>

// A seat which libseat has opened, and a libinput context on it which opens its
// devices through that seat.
struct hslibinput;

// Opens the seat of the session (the logical seat of libseat if seat_name is NULL).
// Returns NULL, with errno set, if there is none or it does not become active.
struct hslibinput *hslibinput_open(const char *seat_name);

// Closes the devices, the context and the seat.
void hslibinput_close(struct hslibinput *context);

// The file descriptors to wait for before hslibinput_dispatch.
int hslibinput_seat_fd(struct hslibinput *context);
int hslibinput_input_fd(struct hslibinput *context);

// Reads what is waiting on both descriptors. Returns 0, or -errno.
int hslibinput_dispatch(struct hslibinput *context);

// Takes the next key event off the queue and drops the events of other kinds.
// Returns 1 and fills the arguments (key is the code of linux/input-event-codes.h,
// time is in milliseconds), or 0 if the queue is empty.
int hslibinput_next_key(struct hslibinput *context, uint32_t *key, int *pressed, uint32_t *time);

#endif
