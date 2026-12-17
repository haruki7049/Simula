#ifndef HSLIBINPUT_H
#define HSLIBINPUT_H

#include <stdarg.h>

#include <libinput.h>
#include <libseat.h>

// The log handlers which Libinput.open gives to libseat and libinput when HSLIBINPUT_DEBUG
// is set. They are in C because they take a va_list, which Haskell cannot read.
void hslibinput_log_seat(enum libseat_log_level level, const char *format, va_list arguments);
void hslibinput_log_input(struct libinput *input, enum libinput_log_priority priority,
                          const char *format, va_list arguments);

#endif
