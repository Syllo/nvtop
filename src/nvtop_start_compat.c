/* SPDX-License-Identifier: GPL-3.0-or-later */

/* Constructor callbacks for the custom entry point (nvtop_start.S).
 *
 * With -nostartfiles the platform's __libc_csu_init is gone, and the init
 * argument passed to __libc_start_main drives ELF constructor execution on
 * glibc releases older than 2.34: passing NULL there silently skips every
 * constructor, which left nvtop's vendor registration (a constructor) never
 * running on such machines. This file provides the callbacks instead,
 * walking the linker-provided .preinit_array/.init_array/.fini_array
 * boundaries exactly as __libc_csu_init does.
 */
#include <stddef.h>

extern void (*__preinit_array_start[])(void);
extern void (*__preinit_array_end[])(void);
extern void (*__init_array_start[])(void);
extern void (*__init_array_end[])(void);
extern void (*__fini_array_start[])(void);
extern void (*__fini_array_end[])(void);

void nvtop_call_constructors(void) {
  for (size_t i = 0; i < (size_t)(__preinit_array_end - __preinit_array_start); ++i)
    __preinit_array_start[i]();
  for (size_t i = 0; i < (size_t)(__init_array_end - __init_array_start); ++i)
    __init_array_start[i]();
}

/* Runs main's return path: registered as the fini callback so that
 * __libc_start_main calls it after main returns. */
static void nvtop_call_destructors(void) {
  for (size_t i = 0; i < (size_t)(__fini_array_end - __fini_array_start); ++i)
    __fini_array_end[i]();
}

void nvtop_program_fini(void) { nvtop_call_destructors(); }
