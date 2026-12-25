/*
 *
 * Copyright (C) 2022 Maxime Schmitt <maxime.schmitt91@gmail.com>
 *
 * This file is part of Nvtop.
 *
 * Nvtop is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * Nvtop is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with nvtop.  If not, see <http://www.gnu.org/licenses/>.
 *
 */

#ifndef NVTOP_COMMON_H__
#define NVTOP_COMMON_H__

#include <stdbool.h>

#if !defined(HAS_REALLOCARRAY)

#include <errno.h>
#include <stdlib.h>

#undef reallocarray

// Reallocarray from musl libc (https://git.musl-libc.org/cgit/musl/tree/src/malloc/reallocarray.c)
static void *nvtop_reallocarray__(void *ptr, size_t nmemb, size_t size) {
  if (size && nmemb > -1 / size) {
    errno = ENOMEM;
    return NULL;
  }
  return realloc(ptr, nmemb * size);
}
#define reallocarray(ptr, nmemb, size) nvtop_reallocarray__(ptr, nmemb, size)

#endif // !defined(HAS_REALLOCARRAY)

// Increment for the number of tracked processes
// 16 has been experimentally selected for being small while avoiding multiple allocations in most common cases
#define COMMON_PROCESS_LINEAR_REALLOC_INC 16

#define MAX_LINES_PER_PLOT 4

// Upper bound of a process CPU time or elapsed time, in milliseconds (~31,700
// years). This keeps the values in the range of the double conversions of the
// snapshot and of the CPU TIME and ELAPSED columns.
#define NVTOP_PROCESS_TIME_MAX_MILLISECONDS 1000000000000000ULL
#define NVTOP_PROCESS_TIME_MAX_SECONDS (NVTOP_PROCESS_TIME_MAX_MILLISECONDS / 1000.0)

// How plot lines are rendered. Braille uses Unicode braille patterns for a
// 2x4 sub-cell resolution; line is the legacy ncurses/ACS renderer.
enum nvtop_plot_style {
  nvtop_plot_style_braille = 0,
  nvtop_plot_style_line,
  nvtop_plot_style_count,
};

// How the utilization meters are rendered. Graphical uses the colored track and
// sub-cell blocks; legacy uses the original bracketed pipe characters.
enum nvtop_meter_style {
  nvtop_meter_style_graphical = 0,
  nvtop_meter_style_legacy,
  nvtop_meter_style_count,
};

// Utilization from which the fill of a graphical meter turns yellow, then red,
// in percent. A disabled level is never reached.
struct nvtop_meter_levels {
  bool yellow, red;
  unsigned yellow_from, red_from;
};

/*
 * Temperatures are kept in degrees Celsius and only converted for display.
 * (9 / 5 = 1.8, and adding 2 before dividing by 5 rounds to the nearest degree
 * without going through floating point.)
 */
static inline unsigned int celsius_to_fahrenheit(unsigned int celsius) { return (celsius * 9 + 2) / 5 + 32; }

// Helper macro to stringify an integer
#define QUOTE(x) #x
#define EXPAND_AND_QUOTE(x) QUOTE(x)

#endif // NVTOP_COMMON_H__
