// The part of the bindings which Haskell cannot express: the log handlers of libseat and
// libinput, which take a va_list. Everything else is in Libinput.hsc.

#include <stdarg.h>
#include <stdio.h>

#include <libinput.h>
#include <libseat.h>

#include "hslibinput.h"

// The log of libseat goes nowhere unless a handler is set, and the handler is
// global to the process, so Libinput.open sets it only when HSLIBINPUT_DEBUG is.
void hslibinput_log_seat(enum libseat_log_level level, const char *format, va_list arguments) {
  (void)level;
  fputs("[libseat] ", stderr);
  vfprintf(stderr, format, arguments);
  fputc('\n', stderr);
}

// The same, for the log of libinput, which tells which devices it takes and which it leaves.
void hslibinput_log_input(struct libinput *input, enum libinput_log_priority priority, const char *format, va_list arguments) {
  (void)input;
  (void)priority;
  fputs("[libinput] ", stderr);
  vfprintf(stderr, format, arguments);
}
