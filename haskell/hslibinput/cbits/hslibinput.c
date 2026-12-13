// The part of the bindings which Haskell cannot express: the interface which
// libinput opens its devices through, and the listener of libseat.

#include <errno.h>
#include <poll.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>

#include <libinput.h>
#include <libseat.h>
#include <libudev.h>

#include "hslibinput.h"

// A device which libseat has opened for libinput. libseat closes it by its id, and
// libinput by its file descriptor.
struct device {
  int fd;
  int id;
};

struct hslibinput {
  struct libseat *seat;
  struct udev *udev;
  struct libinput *input;
  int active;
  struct device *devices;
  size_t count;
  size_t capacity;
};

static void enable_seat(struct libseat *seat, void *data) {
  (void)seat;
  struct hslibinput *context = data;
  context->active = 1;
  if (context->input != NULL) {
    libinput_resume(context->input);
  }
}

static void disable_seat(struct libseat *seat, void *data) {
  struct hslibinput *context = data;
  context->active = 0;
  if (context->input != NULL) {
    libinput_suspend(context->input);
  }
  libseat_disable_seat(seat);
}

static const struct libseat_seat_listener seat_listener = {
    .enable_seat = enable_seat,
    .disable_seat = disable_seat,
};

static int open_restricted(const char *path, int flags, void *data) {
  (void)flags; // libseat decides how the device is opened
  struct hslibinput *context = data;
  if (!context->active) {
    return -EBUSY;
  }
  if (context->count == context->capacity) {
    size_t capacity = context->capacity == 0 ? 8 : context->capacity * 2;
    struct device *devices = realloc(context->devices, capacity * sizeof(*devices));
    if (devices == NULL) {
      return -ENOMEM;
    }
    context->devices = devices;
    context->capacity = capacity;
  }
  int fd = -1;
  int id = libseat_open_device(context->seat, path, &fd);
  if (id < 0) {
    return -errno;
  }
  context->devices[context->count].fd = fd;
  context->devices[context->count].id = id;
  context->count++;
  return fd;
}

static void close_restricted(int fd, void *data) {
  struct hslibinput *context = data;
  for (size_t i = 0; i < context->count; i++) {
    if (context->devices[i].fd == fd) {
      libseat_close_device(context->seat, context->devices[i].id);
      context->devices[i] = context->devices[--context->count];
      return;
    }
  }
}

static const struct libinput_interface input_interface = {
    .open_restricted = open_restricted,
    .close_restricted = close_restricted,
};

// How long to wait for libseat to tell that the seat is active
#define ACTIVATION_TIMEOUT_MS 5000

static int wait_for_activation(struct hslibinput *context) {
  int waited = 0;
  while (!context->active) {
    struct pollfd watched = {.fd = libseat_get_fd(context->seat), .events = POLLIN};
    if (watched.fd < 0) {
      return -1;
    }
    int ready = poll(&watched, 1, 100);
    if (ready < 0 && errno != EINTR) {
      return -1;
    }
    if (ready == 0 && (waited += 100) >= ACTIVATION_TIMEOUT_MS) {
      errno = ETIMEDOUT;
      return -1;
    }
    if (ready > 0 && libseat_dispatch(context->seat, 0) < 0) {
      return -1;
    }
  }
  return 0;
}

// The log of libseat goes nowhere unless a handler is set, and the handler is
// global to the process, so it is set only when HSLIBINPUT_DEBUG is.
static void log_seat(enum libseat_log_level level, const char *format, va_list arguments) {
  (void)level;
  fputs("[libseat] ", stderr);
  vfprintf(stderr, format, arguments);
  fputc('\n', stderr);
}

// The same, for the log of libinput, which tells which devices it takes and which it leaves.
static void log_input(struct libinput *input, enum libinput_log_priority priority, const char *format, va_list arguments) {
  (void)input;
  (void)priority;
  fputs("[libinput] ", stderr);
  vfprintf(stderr, format, arguments);
}

struct hslibinput *hslibinput_open(const char *seat_name) {
  if (getenv("HSLIBINPUT_DEBUG") != NULL) {
    libseat_set_log_handler(log_seat);
    libseat_set_log_level(LIBSEAT_LOG_LEVEL_DEBUG);
  }
  struct hslibinput *context = calloc(1, sizeof(*context));
  if (context == NULL) {
    return NULL;
  }
  context->seat = libseat_open_seat(&seat_listener, context);
  if (context->seat == NULL || wait_for_activation(context) < 0) {
    goto failed;
  }
  context->udev = udev_new();
  if (context->udev == NULL) {
    errno = ENOMEM;
    goto failed;
  }
  context->input = libinput_udev_create_context(&input_interface, context, context->udev);
  if (context->input == NULL) {
    errno = ENOMEM;
    goto failed;
  }
  const char *name = seat_name != NULL ? seat_name : libseat_seat_name(context->seat);
  if (getenv("HSLIBINPUT_DEBUG") != NULL) {
    libinput_log_set_handler(context->input, log_input);
    libinput_log_set_priority(context->input, LIBINPUT_LOG_PRIORITY_DEBUG);
  }
  if (libinput_udev_assign_seat(context->input, name) < 0) {
    errno = EINVAL;
    goto failed;
  }
  return context;

failed:;
  int saved = errno;
  hslibinput_close(context);
  errno = saved;
  return NULL;
}

void hslibinput_close(struct hslibinput *context) {
  if (context == NULL) {
    return;
  }
  // Closing the context closes the devices, which needs the seat
  if (context->input != NULL) {
    libinput_unref(context->input);
  }
  if (context->udev != NULL) {
    udev_unref(context->udev);
  }
  if (context->seat != NULL) {
    libseat_close_seat(context->seat);
  }
  free(context->devices);
  free(context);
}

int hslibinput_seat_fd(struct hslibinput *context) { return libseat_get_fd(context->seat); }

int hslibinput_input_fd(struct hslibinput *context) { return libinput_get_fd(context->input); }

int hslibinput_dispatch(struct hslibinput *context) {
  if (libseat_dispatch(context->seat, 0) < 0) {
    return -errno;
  }
  return libinput_dispatch(context->input);
}

int hslibinput_next_key(struct hslibinput *context, uint32_t *key, int *pressed, uint32_t *time) {
  struct libinput_event *event;
  while ((event = libinput_get_event(context->input)) != NULL) {
    if (libinput_event_get_type(event) == LIBINPUT_EVENT_KEYBOARD_KEY) {
      struct libinput_event_keyboard *keyboard = libinput_event_get_keyboard_event(event);
      *key = libinput_event_keyboard_get_key(keyboard);
      *pressed = libinput_event_keyboard_get_key_state(keyboard) == LIBINPUT_KEY_STATE_PRESSED;
      *time = libinput_event_keyboard_get_time(keyboard);
      libinput_event_destroy(event);
      return 1;
    }
    libinput_event_destroy(event);
  }
  return 0;
}
