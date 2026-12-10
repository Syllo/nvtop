/*
 *
 * Copyright (C) 2017-2022 Maxime Schmitt <maxime.schmitt91@gmail.com>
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

#include "nvtop/common.h"
#include "nvtop/extract_gpuinfo_common.h"
#include "nvtop/interface.h"
#include "nvtop/interface_common.h"
#include "nvtop/interface_internal_common.h"
#include "nvtop/interface_layout_selection.h"
#include "nvtop/interface_options.h"
#include "nvtop/interface_ring_buffer.h"
#include "nvtop/interface_setup_win.h"
#include "nvtop/meter.h"
#include "nvtop/pcie_utilization.h"
#include "nvtop/plot.h"
#include "nvtop/time.h"

#include <assert.h>
#include <inttypes.h>
#include <ncurses.h>
#include <signal.h>
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <tgmath.h>
#include <unistd.h>
#include <wchar.h>

// A device box is at least wide enough for this many extra info fields per row (see device_length())
#define EXTRA_INFO_PER_ROW 4

// device_ecc is sized for "ECC 999/99": corrected is capped at 3 digits, uncorrected at 2.
// device_clock holds "GPU 1410MHz" followed by the GPU temperature, right-aligned in the
// last TEMP_FIELD_WIDTH columns; device_mem_clock gets the same room for the memory
// temperature when a monitored device reports one.
#define TEMP_FIELD_WIDTH 6 // " 100°C"
#define MEM_CLOCK_FIELD_WIDTH 12
static unsigned int sizeof_device_field[device_field_count] = {
    [device_name] = 11,          [device_fan_speed] = 11,       [device_power] = 15,
    [device_ecc] = 10,           [device_clock] = 11 + TEMP_FIELD_WIDTH, [device_mem_clock] = MEM_CLOCK_FIELD_WIDTH,
    [device_pcie] = 46,          [device_nvlink_errors] = 33,   [device_extra_info] = 15,
};

// True if any monitored device has NVLink hardware support (even if 0 links active).
// Controls whether to allocate the nvlink_info window for displaying "NVL3 0x" etc.
static bool any_device_has_nvlink = false;
// True if any monitored device has NVLink with active links (linkCount > 0).
// Controls layout adjustments (shrinking fan field) and the nvlink_errors
// window allocation.
static bool any_device_has_nvlink_active = false;

// When NVLink has ACTIVE links, shrink fan field from 11 to 8 to make room on line 2.
// Only done when there are actual links to show throughput for — 0-link "NVL3 0x"
// display does not require any padding reduction.
static void nvtop_adjust_field_sizes_for_nvlink(void) {
  if (any_device_has_nvlink_active) {
    sizeof_device_field[device_fan_speed] = 8; // "FAN %3u%%" (was 11 with padding)
  } else {
    sizeof_device_field[device_fan_speed] = 11; // Restore default padding
  }
}

// The NVLink and ECC answers of the backend of a device, or those read back
// with it from a snapshot
static unsigned device_nvlink_info(struct gpu_info *device, struct nvlink_info *info) {
  if (device->imported) {
    *info = device->imported->nvlink;
    return info->num_links;
  }
  return nvtop_get_nvlink_info(device, info);
}

static bool device_nvlink_error_counts(struct gpu_info *device, unsigned long long *errors,
                                       unsigned long long *corrections, unsigned long long *ecc) {
  if (device->imported) {
    *errors = device->imported->nvlink_flit_errors;
    *corrections = device->imported->nvlink_crc_errors;
    *ecc = device->imported->nvlink_ecc_errors;
    return device->imported->nvlink_errors_valid;
  }
  return nvtop_get_nvlink_error_counts(device, errors, corrections, ecc);
}

static bool device_ecc_support(struct gpu_info *device) {
  return device->imported ? device->imported->ecc_supported : nvtop_get_ecc_support(device);
}

bool nvtop_probe_nvlink_list(struct list_head *devices) {
  // Skip re-probing if we already know at least one device has NVLink.
  // NVLink support is a static hardware property that does not change at runtime.
  if (any_device_has_nvlink)
    return true;

  bool has_nvlink = false;
  bool has_nvlink_active = false;

  struct gpu_info *gpu;
  list_for_each_entry(gpu, devices, list) {
    struct nvlink_info nvl = {0};
    // nvtop_get_nvlink_info returns num_links (could be 0 for "supported but no bridge").
    // Check nvl.supported separately to catch the 0-link case.
    device_nvlink_info(gpu, &nvl);
    if (nvl.supported) {
      has_nvlink = true;
      if (nvl.num_links > 0)
        has_nvlink_active = true;
    }
  }

  any_device_has_nvlink = has_nvlink;
  any_device_has_nvlink_active = has_nvlink_active;

  return has_nvlink;
}

// True if any monitored device exposes memory ECC error counters (professional/
// datacenter GPUs). Controls whether the ECC field reserves panel width at all.
static bool any_device_has_ecc = false;

bool nvtop_probe_ecc_list(struct list_head *devices) {
  // Skip re-probing if we already know at least one device supports ECC.
  // ECC support is a static hardware property that does not change at runtime.
  if (any_device_has_ecc)
    return true;

  bool has_ecc = false;

  struct gpu_info *gpu;
  list_for_each_entry(gpu, devices, list) {
    if (device_ecc_support(gpu)) {
      has_ecc = true;
      break;
    }
  }

  any_device_has_ecc = has_ecc;
  return has_ecc;
}

// True if any monitored device reports a device memory temperature. The memory clock
// field is then widened to show it after the clock, as in "MEM 1215MHz  38°C".
static bool any_device_has_mem_temp = false;

bool nvtop_probe_mem_temp_list(struct list_head *devices) {
  // Memory temperature support is a static hardware property: skip re-probing once found.
  if (any_device_has_mem_temp)
    return true;

  struct gpu_info *gpu;
  list_for_each_entry(gpu, devices, list) {
    if (gpu->static_info.mem_temp_sensor) {
      any_device_has_mem_temp = true;
      break;
    }
  }
  sizeof_device_field[device_mem_clock] = MEM_CLOCK_FIELD_WIDTH + (any_device_has_mem_temp ? TEMP_FIELD_WIDTH : 0);
  return any_device_has_mem_temp;
}

// Hostname shown at the right end of the shortcut bar, '@' prefixed. Resolved once, on first draw.
// NVTOP_HOSTNAME overrides it; setting it empty hides the hostname altogether.
static char nvtop_hostname[257];
static bool nvtop_hostname_resolved = false;
// The label changed since the shortcut bar was last drawn
static bool nvtop_hostname_changed = false;

void interface_set_shortcut_bar_label(const char *label) {
  snprintf(nvtop_hostname, sizeof(nvtop_hostname), "%s", label);
  nvtop_hostname_resolved = true;
  nvtop_hostname_changed = true;
}

void draw_shortcut_bar_hostname(WINDOW *win) {
  if (!nvtop_hostname_resolved) {
    const char *hostname_override = getenv("NVTOP_HOSTNAME");
    nvtop_hostname[0] = '@';
    if (hostname_override)
      snprintf(nvtop_hostname + 1, sizeof(nvtop_hostname) - 1, "%s", hostname_override);
    else if (gethostname(nvtop_hostname + 1, sizeof(nvtop_hostname) - 1) != 0)
      nvtop_hostname[1] = '\0';
    // gethostname is allowed to truncate without terminating the string
    nvtop_hostname[sizeof(nvtop_hostname) - 1] = '\0';
    // A lone '@' is no hostname
    if (nvtop_hostname[1] == '\0')
      nvtop_hostname[0] = '\0';
    nvtop_hostname_resolved = true;
  }
  if (nvtop_hostname[0] == '\0')
    return;
  int rows, cols;
  getmaxyx(win, rows, cols);
  (void)rows;
  int cur_row, cur_col;
  getyx(win, cur_row, cur_col);
  (void)cur_row;
  // One blank column before the right border, which also keeps the write off the bottom-right
  // cell, where ncurses has to resort to an insert-character to avoid wrapping.
  int start_col = cols - (int)strlen(nvtop_hostname) - 1;
  // Keep two blank columns after the shortcuts, and drop the hostname rather than overwrite them
  if (start_col - 2 < cur_col)
    return;
  wattr_set(win, A_NORMAL, magenta_color, NULL);
  mvwprintw(win, 0, start_col, "%s", nvtop_hostname);
  wstandend(win);
}

static unsigned int sizeof_process_field[process_field_count] = {
    [process_pid] = 7,       [process_user] = 4,          [process_gpu_id] = 3,   [process_type] = 8,
    [process_gpu_rate] = 4,  [process_enc_rate] = 4,      [process_dec_rate] = 4,
    [process_memory] = 14, // 9 for mem 5 for %
    [process_cpu_usage] = 6, [process_cpu_mem_usage] = 9, [process_command] = 0,
};

// NVLink window geometry on device line 2. The window is appended after power
// (and ECC, when present); its width is derived from the PCIe field width.
// Shared by alloc_device_window() and device_length() so the allocated window
// and the reserved panel width can never drift apart.
static unsigned int nvlink_line2_start(unsigned int spacer) {
  unsigned int start = spacer * 5 + sizeof_device_field[device_clock] + sizeof_device_field[device_mem_clock] +
                       sizeof_device_field[device_fan_speed] + sizeof_device_field[device_power];
  if (any_device_has_ecc)
    start += sizeof_device_field[device_ecc];
  return start;
}

static unsigned int nvlink_line2_width(unsigned int spacer) {
  return sizeof_device_field[device_pcie] - sizeof_device_field[device_power] - spacer * 3;
}

// The SR-IOV block of a device header has one cell per function, the PF's own
// work first, each cell sriov_cell_spacing apart:
//   full:    [VF1  GPU<meter> MEM<meter> VID  4%]
//   compact: [VF1   23%  1.0Gi]
// A compact cell has a fixed width; a full one shares the header width with
// the other cells of its row, down to a minimum.
static const unsigned sriov_cell_spacing = 1;
static const unsigned sriov_compact_cell_cols = 18; // [, label, util, memory, ]
static const unsigned sriov_full_cell_min_cols = 41;
static const unsigned sriov_label_cols = 4;      // "PF", "VF63"
static const unsigned sriov_full_head_cols = 6;  // "[VF63 "
static const unsigned sriov_full_tail_cols = 10; // " VID 100%]"

static unsigned sriov_cells_per_row(enum nvtop_sriov_details mode, unsigned header_cols) {
  unsigned cell_cols = mode == nvtop_sriov_details_full ? sriov_full_cell_min_cols : sriov_compact_cell_cols;
  return (header_cols + sriov_cell_spacing) / (cell_cols + sriov_cell_spacing);
}

// Rows the SR-IOV block takes in each header for the given mode: those of the
// device with the most functions. 0 when no device lists VFs, UINT_MAX when a
// cell does not fit in a header.
static unsigned sriov_block_rows(const struct nvtop_interface *interface, enum nvtop_sriov_details mode,
                                 unsigned header_cols) {
  unsigned most_functions = 0;
  for (unsigned i = 0; i < interface->monitored_dev_count; ++i)
    most_functions = max(most_functions, interface->options.gpu_specific_opts[i].linkedGpu->sriov_function_count);
  if (!most_functions || mode == nvtop_sriov_details_off)
    return 0;
  unsigned per_row = sriov_cells_per_row(mode, header_cols);
  if (!per_row)
    return UINT_MAX;
  return (most_functions + per_row - 1) / per_row;
}

static void free_sriov_block(struct device_window *dwin) {
  for (unsigned i = 0; dwin->sriov_cell_meters && i < dwin->sriov_cell_count; ++i) {
    if (dwin->sriov_cell_meters[i].gpu)
      delwin(dwin->sriov_cell_meters[i].gpu);
    if (dwin->sriov_cell_meters[i].mem)
      delwin(dwin->sriov_cell_meters[i].mem);
  }
  free(dwin->sriov_cell_meters);
  dwin->sriov_cell_meters = NULL;
  if (dwin->sriov_block)
    delwin(dwin->sriov_block);
  dwin->sriov_block = NULL;
  dwin->sriov_cell_count = 0;
}

// The meters of a full cell split what its label and video value leave
static void sriov_full_meter_cols(unsigned cell_cols, unsigned *gpu_cols, unsigned *mem_cols) {
  unsigned meters = cell_cols - sriov_full_head_cols - sriov_full_tail_cols - 1;
  *mem_cols = meters / 2;
  *gpu_cols = meters - *mem_cols;
}

static bool alloc_sriov_block(unsigned start_row, unsigned start_col, unsigned totalcol, enum nvtop_sriov_details mode,
                              unsigned rows, unsigned function_count, struct device_window *dwin) {
  dwin->sriov_cell_count = 0;
  dwin->sriov_cell_meters = NULL;
  dwin->sriov_block = NULL;
  if (mode == nvtop_sriov_details_off || !rows || !function_count)
    return true;
  dwin->sriov_cells_per_row = sriov_cells_per_row(mode, totalcol);
  if (!dwin->sriov_cells_per_row)
    return true;
  dwin->sriov_cell_cols =
      mode == nvtop_sriov_details_full
          ? (totalcol - (dwin->sriov_cells_per_row - 1) * sriov_cell_spacing) / dwin->sriov_cells_per_row
          : sriov_compact_cell_cols;
  dwin->sriov_block = newwin(rows, totalcol, start_row, start_col);
  if (!dwin->sriov_block)
    return false;
  dwin->sriov_cell_count = min(function_count, rows * dwin->sriov_cells_per_row);
  if (mode != nvtop_sriov_details_full)
    return true;
  dwin->sriov_cell_meters = calloc(dwin->sriov_cell_count, sizeof(*dwin->sriov_cell_meters));
  if (!dwin->sriov_cell_meters)
    return false;
  unsigned gpu_cols, mem_cols;
  sriov_full_meter_cols(dwin->sriov_cell_cols, &gpu_cols, &mem_cols);
  for (unsigned i = 0; i < dwin->sriov_cell_count; ++i) {
    int row = (int)(i / dwin->sriov_cells_per_row);
    int col = (int)((i % dwin->sriov_cells_per_row) * (dwin->sriov_cell_cols + sriov_cell_spacing));
    // Within the block, which draws the rest of the cell around them
    dwin->sriov_cell_meters[i].gpu = derwin(dwin->sriov_block, 1, gpu_cols, row, col + sriov_full_head_cols);
    dwin->sriov_cell_meters[i].mem =
        derwin(dwin->sriov_block, 1, mem_cols, row, col + sriov_full_head_cols + gpu_cols + 1);
    if (!dwin->sriov_cell_meters[i].gpu || !dwin->sriov_cell_meters[i].mem)
      return false;
  }
  return true;
}

static void alloc_device_window(unsigned int start_row, unsigned int start_col, unsigned int totalcol,
                                const nvtop_interface_option *options, unsigned int extra_info_rows,
                                enum nvtop_sriov_details sriov_mode, unsigned sriov_rows, unsigned sriov_function_count,
                                struct device_window *dwin) {

  const unsigned int spacer = 1;

  // Not every info slot gets a window, so the unused ones have to read as
  // absent rather than as leftovers of the previous layout
  memset(dwin->extra_info, 0, sizeof(dwin->extra_info));

  // Line 1 = Name | PCIe info

  dwin->name_win = newwin(1, sizeof_device_field[device_name], start_row, start_col);
  if (dwin->name_win == NULL)
    goto alloc_error;
  dwin->pcie_info =
      newwin(1, sizeof_device_field[device_pcie], start_row, start_col + spacer + sizeof_device_field[device_name]);
  if (dwin->pcie_info == NULL)
    goto alloc_error;

  // Line 2 = GPU clk + temp | MEM clk + temp | Fan | Power | ECC | NVLink
  dwin->gpu_clock_info = newwin(1, sizeof_device_field[device_clock], start_row + 1, start_col);
  if (dwin->gpu_clock_info == NULL)
    goto alloc_error;
  dwin->mem_clock_info = newwin(1, sizeof_device_field[device_mem_clock], start_row + 1,
                                start_col + spacer + sizeof_device_field[device_clock]);
  if (dwin->mem_clock_info == NULL)
    goto alloc_error;
  dwin->fan_speed = newwin(1, sizeof_device_field[device_fan_speed], start_row + 1,
                           start_col + spacer * 2 + sizeof_device_field[device_clock] +
                               sizeof_device_field[device_mem_clock]);
  if (dwin->fan_speed == NULL)
    goto alloc_error;
  dwin->power_info =
      newwin(1, sizeof_device_field[device_power], start_row + 1,
             start_col + spacer * 3 + sizeof_device_field[device_clock] + sizeof_device_field[device_mem_clock] +
                 sizeof_device_field[device_fan_speed]);
  if (dwin->power_info == NULL)
    goto alloc_error;
  // ECC errors appended to power_info on the same row (start_row + 1), only when
  // at least one monitored GPU exposes ECC counters.
  if (any_device_has_ecc) {
    dwin->ecc_info = newwin(1, sizeof_device_field[device_ecc], start_row + 1,
                            start_col + spacer * 4 + sizeof_device_field[device_clock] +
                                sizeof_device_field[device_mem_clock] + sizeof_device_field[device_fan_speed] +
                                sizeof_device_field[device_power]);
    if (dwin->ecc_info == NULL)
      goto alloc_error;
  } else {
    dwin->ecc_info = NULL;
  }

  // NVLink appended after power (and ECC when present) on the same row (start_row + 1)
  if (any_device_has_nvlink) {
    dwin->nvlink_info = newwin(1, nvlink_line2_width(spacer), start_row + 1, start_col + nvlink_line2_start(spacer));
    if (dwin->nvlink_info == NULL)
      goto alloc_error;
  } else {
    dwin->nvlink_info = NULL;
  }

  // Line 3 = GPU used | MEM used | Auxiliary utilization bars

  int remaining_cols = totalcol - 3 * spacer;
  int size_gpu, size_mem, size_encode, size_decode;
  int quot, rem;
  quot = remaining_cols / 3;
  rem = remaining_cols % 3;
  size_gpu = size_mem = size_encode = quot;
  switch (rem) {
  case 2:
    if (size_encode % 2 == 1)
      size_encode += 1;
    else
      size_mem += 1;
    /* Falls through */
  case 1:
    size_gpu += 1;
    break;
  }

  if (size_encode % 2 == 1) {
    size_mem += 1;
    size_encode -= 1;
  }

  if (size_encode / 2 < 14) {
    size_encode += 2;
    size_gpu -= 1;
    size_mem -= 1;
  }

  size_decode = size_encode / 2;
  if (size_encode % 2 == 1)
    size_encode += 1;
  size_encode /= 2;

  dwin->gpu_util_enc_dec = newwin(1, size_gpu, start_row + 2, start_col);
  if (dwin->gpu_util_enc_dec == NULL)
    goto alloc_error;
  dwin->mem_util_enc_dec = newwin(1, size_mem, start_row + 2, start_col + spacer + size_gpu);
  if (dwin->mem_util_enc_dec == NULL)
    goto alloc_error;
  dwin->encode_util = newwin(1, size_encode, start_row + 2, start_col + spacer * 2 + size_gpu + size_mem);
  if (dwin->encode_util == NULL)
    goto alloc_error;
  dwin->decode_util = newwin(1, size_decode, start_row + 2, start_col + spacer * 3 + size_gpu + size_mem + size_encode);
  if (dwin->decode_util == NULL)
    goto alloc_error;
  dwin->encdec_util = newwin(1, size_encode * 2, start_row + 2, start_col + spacer * 2 + size_gpu + size_mem);
  if (dwin->encdec_util == NULL)
    goto alloc_error;
  // For auto-hide encode / decode window
  dwin->gpu_util_no_enc_or_dec = newwin(1, size_gpu + size_encode / 2 + 1, start_row + 2, start_col);
  if (dwin->gpu_util_no_enc_or_dec == NULL)
    goto alloc_error;
  dwin->mem_util_no_enc_or_dec =
      newwin(1, size_mem + size_encode / 2, start_row + 2, start_col + spacer + size_gpu + size_encode / 2 + 1);
  if (dwin->mem_util_no_enc_or_dec == NULL)
    goto alloc_error;
  dwin->gpu_util_no_enc_and_dec = newwin(1, size_gpu + size_encode + 1, start_row + 2, start_col);
  if (dwin->gpu_util_no_enc_and_dec == NULL)
    goto alloc_error;
  dwin->mem_util_no_enc_and_dec =
      newwin(1, size_mem + size_encode + 1, start_row + 2, start_col + spacer + size_gpu + size_encode + 1);
  if (dwin->mem_util_no_enc_and_dec == NULL)
    goto alloc_error;
  dwin->enc_was_visible = false;
  dwin->dec_was_visible = false;

  // Extra GPU info bar. The reserved rows start right after the utilization
  // bar. When present, the NVLink error counters take the first one and the
  // generic grid of clock domains and static specs fills the rows below. Only
  // the cells the reserved rows have room for get a window; the rest stay NULL.
  const bool nvlink_errors_row = options->has_gpu_info_bar && any_device_has_nvlink_active;
  const unsigned int info_bar_row = start_row + 3;
  if (nvlink_errors_row) {
    dwin->nvlink_errors = newwin(1, sizeof_device_field[device_nvlink_errors], info_bar_row, start_col);
    if (dwin->nvlink_errors == NULL)
      goto alloc_error;
  } else {
    dwin->nvlink_errors = NULL;
  }

  const unsigned int nvlink_row_count = nvlink_errors_row ? 1u : 0u;
  const unsigned int grid_rows = extra_info_rows > nvlink_row_count ? extra_info_rows - nvlink_row_count : 0u;
  const unsigned int grid_start = info_bar_row + nvlink_row_count;
  const unsigned int extra_info_shown = min(grid_rows * EXTRA_INFO_PER_ROW, (unsigned int)MAX_EXTRA_INFO_ITEMS);
  for (unsigned int i = 0; i < extra_info_shown; ++i) {
    dwin->extra_info[i] =
        newwin(1, sizeof_device_field[device_extra_info], grid_start + i / EXTRA_INFO_PER_ROW,
               start_col + (i % EXTRA_INFO_PER_ROW) * (sizeof_device_field[device_extra_info] + spacer));
    if (dwin->extra_info[i] == NULL)
      goto alloc_error;
  }

  if (!alloc_sriov_block(info_bar_row + extra_info_rows, start_col, totalcol, sriov_mode, sriov_rows,
                         sriov_function_count, dwin))
    goto alloc_error;

  return;
alloc_error:
  endwin();
  fprintf(stderr, "Error: Not enough columns to draw device information\n");
  exit(EXIT_FAILURE);
}

static void free_device_windows(struct device_window *dwin) {
  WINDOW **windows[] = {&dwin->name_win,
                        &dwin->gpu_util_enc_dec,
                        &dwin->mem_util_enc_dec,
                        &dwin->gpu_util_no_enc_or_dec,
                        &dwin->mem_util_no_enc_or_dec,
                        &dwin->gpu_util_no_enc_and_dec,
                        &dwin->mem_util_no_enc_and_dec,
                        &dwin->encode_util,
                        &dwin->decode_util,
                        &dwin->encdec_util,
                        &dwin->gpu_clock_info,
                        &dwin->mem_clock_info,
                        &dwin->power_info,
                        &dwin->ecc_info,
                        &dwin->fan_speed,
                        &dwin->pcie_info,
                        &dwin->nvlink_info,
                        &dwin->nvlink_errors};
  for (unsigned i = 0; i < ARRAY_SIZE(windows); ++i) {
    if (*windows[i])
      delwin(*windows[i]);
    *windows[i] = NULL;
  }
  for (unsigned i = 0; i < MAX_EXTRA_INFO_ITEMS; ++i) {
    if (dwin->extra_info[i])
      delwin(dwin->extra_info[i]);
    dwin->extra_info[i] = NULL;
  }
  free_sriov_block(dwin);
}

static void alloc_process_with_option(struct nvtop_interface *interface, unsigned posX, unsigned posY, unsigned sizeX,
                                      unsigned sizeY) {
  if (sizeY > 0) {
    interface->process.process_win = newwin(sizeY, sizeX, posY, posX);
    interface->process.process_with_option_win =
        newwin(sizeY, sizeX - option_window_size, posY, posX + option_window_size);
  } else {
    interface->process.process_win = NULL;
    interface->process.process_with_option_win = NULL;
  }
  interface->process.selected_row = 0;
  interface->process.selected_pid = -1;
  interface->process.offset_column = 0;
  interface->process.offset = 0;

  interface->process.option_window.option_win = newwin(sizeY, option_window_size, posY, posX);

  // Keep editing the existing filter query when a resize rebuilds the windows.
  if (interface->process.option_window.state != nvtop_option_state_filter)
    interface->process.option_window.state = nvtop_option_state_hidden;
  interface->process.option_window.previous_state = nvtop_option_state_sort_by;
  interface->process.option_window.offset = 0;
  interface->process.option_window.selected_row = 0;
  interface->process.option_window.last_key_was_number = false;
  interface->process.option_window.input_number = 0;
}

// Keep titles inside the top border, including when a device name is wider
// than its chart. A one-row subwindow clips text by terminal cells.
static void draw_plot_device_title(struct plot_window *plot, unsigned box_x, unsigned cols,
                                   const nvtop_interface_option *options) {
  unsigned title_cols = cols > 4 ? cols - 4 : 0;
  if (!title_cols)
    return;
  // The spare cell distinguishes an exact fit from a truncated title.
  WINDOW *title = derwin(plot->win, 1, title_cols + 1, 0, box_x + 3);
  if (!title)
    return;
  int result = OK;
  for (unsigned i = 0; i < plot->num_devices_to_plot && result != ERR; ++i) {
    unsigned id = plot->devices_ids[i];
    const struct gpu_info *device = options->gpu_specific_opts[id].linkedGpu;
    result = wprintw(title, "%s%u", i ? ", " : "", id);
    if (result != ERR && device && GPUINFO_STATIC_FIELD_VALID(&device->static_info, device_name))
      result = wprintw(title, ": %s", device->static_info.device_name);
  }
  unsigned used_cols = (unsigned)getcurx(title);
  bool truncated = result == ERR || used_cols > title_cols;
  delwin(title);
  if (truncated) {
    used_cols = title_cols;
    unsigned dots = min(3u, used_cols);
    mvwhline(plot->win, 0, box_x + 3 + used_cols - dots, '.', dots);
  }
  mvwaddch(plot->win, 0, box_x + 2, ' ');
  mvwaddch(plot->win, 0, box_x + 3 + used_cols, ' ');
}

static void initialize_gpu_mem_plot(struct plot_window *plot, struct window_position *position,
                                    nvtop_interface_option *options) {
  unsigned box_x = 3;
  unsigned top = 1;
  unsigned rows = position->sizeY - 1 - top;
  unsigned cols = position->sizeX - box_x - 2;
  plot->plot_window = newwin(rows, cols, position->posY + top, position->posX + box_x + 1);
  draw_rectangle(plot->win, box_x, 0, cols + 2, rows + 2);
  if (options->hide_device_headers)
    draw_plot_device_title(plot, box_x, cols, options);
  mvwprintw(plot->win, top + rows * 3 / 4, 0, " 25");
  mvwprintw(plot->win, top + rows / 4, 0, " 75");
  mvwprintw(plot->win, top + rows / 2, 0, " 50");
  mvwprintw(plot->win, top, 0, "100");
  mvwprintw(plot->win, top + rows - 1, 0, "  0");
  unsigned column_divisor = 0;
  for (unsigned i = 0; i < plot->num_devices_to_plot; ++i) {
    unsigned dev_id = plot->devices_ids[i];
    column_divisor += plot_count_draw_info(options->gpu_specific_opts[dev_id].to_draw);
  }
  // The layout never creates a plot without metrics.
  assert(column_divisor > 0);

  // Both renderers advance one column per metric per update, so the plot
  // width is shared between the metrics displayed in this plot. The oldest
  // group may be clipped, so the time axis only counts the groups that fit
  // entirely.
  unsigned long long axis_samples = cols / column_divisor;
  // Sized for the most samples per line any number of lines takes, for the
  // most lines: the renderers draw the newest samples they need.
  size_t max_samples = 0;
  for (unsigned lines = 1; lines <= MAX_LINES_PER_PLOT; ++lines)
    if (nvtop_plot_braille_samples(cols, lines) > max_samples)
      max_samples = nvtop_plot_braille_samples(cols, lines);
  plot->num_data = max_samples * MAX_LINES_PER_PLOT;
  plot->data = calloc(plot->num_data, sizeof(*plot->data));
  bool braille_ok = nvtop_braille_plot_init(&plot->braille, rows, cols);
  if (!plot->data || !braille_ok) {
    endwin();
    perror("Cannot allocate memory: ");
    exit(EXIT_FAILURE);
  }

  uint64_t axis_ms = (uint64_t)options->update_interval * axis_samples;
  nvtop_plot_draw_time_axis(plot->win, box_x + 1, cols, axis_ms, options->plot_left_to_right);
  wnoutrefresh(plot->win);
}

static void alloc_plot_window(unsigned devices_count, struct window_position *plot_positions,
                              unsigned map_device_to_plot[devices_count], struct nvtop_interface *interface) {
  if (!interface->num_plots) {
    interface->plots = NULL;
    return;
  }
  interface->plots = malloc(interface->num_plots * sizeof(*interface->plots));
  for (size_t i = 0; i < interface->num_plots; ++i) {
    interface->plots[i].num_devices_to_plot = 0;
    for (unsigned dev_id = 0; dev_id < devices_count; ++dev_id) {
      if (map_device_to_plot[dev_id] == i) {
        interface->plots[i].devices_ids[interface->plots[i].num_devices_to_plot] = dev_id;
        interface->plots[i].num_devices_to_plot++;
      }
    }
    interface->plots[i].win =
        newwin(plot_positions[i].sizeY, plot_positions[i].sizeX, plot_positions[i].posY, plot_positions[i].posX);
    initialize_gpu_mem_plot(&interface->plots[i], &plot_positions[i], &interface->options);
  }
}

static unsigned device_length(void) {
  const unsigned int spacer = 1;

  unsigned line1 = sizeof_device_field[device_name] + sizeof_device_field[device_pcie] + 1;

  // Line 2 base: clock, mem_clock, fan, power + spacers (3 spacers + 1 = 4)
  // ECC is only counted when a monitored GPU actually supports it, so consumer
  // systems keep the original narrower panel width.
  unsigned line2 = sizeof_device_field[device_clock] + sizeof_device_field[device_mem_clock] +
                   sizeof_device_field[device_fan_speed] + sizeof_device_field[device_power] + 4;
  if (any_device_has_ecc)
    line2 += sizeof_device_field[device_ecc] + 1;

  // The NVLink window is appended to line 2 and must be part of the panel width,
  // otherwise it overlaps the next device header when several devices share a row.
  if (any_device_has_nvlink)
    line2 = max(line2, nvlink_line2_start(spacer) + nvlink_line2_width(spacer) + 1);

  // The extra info grid (-i / -X) is drawn below line 2 and must fit the panel too
  unsigned extra_info = EXTRA_INFO_PER_ROW * sizeof_device_field[device_extra_info] + (EXTRA_INFO_PER_ROW - 1) * spacer;

  return max(max(line1, line2), extra_info);
}

static pid_t nvtop_pid;

// Where the windows go, for given device header rows
struct interface_layout {
  struct window_position *device_positions; // One per monitored device
  unsigned *map_device_to_plot;             // One per monitored device
  struct window_position *plot_positions;   // MAX_CHARTS
  unsigned num_plots;
  struct window_position process_position, setup_position;
};

static void compute_interface_layout(const struct nvtop_interface *dwin, unsigned device_rows, unsigned rows,
                                     unsigned cols, const nvtop_interface_gpu_opts *layout_gpu_opts,
                                     process_field_displayed process_fields, struct interface_layout *layout) {
  if (dwin->options.group_headers_with_plots)
    compute_sizes_from_layout_grouped(dwin->monitored_dev_count, device_rows, device_length(), rows, cols,
                                      layout_gpu_opts, process_fields, layout->device_positions, &layout->num_plots,
                                      layout->plot_positions, layout->map_device_to_plot, &layout->process_position,
                                      &layout->setup_position, dwin->options.hide_processes_list);
  else
    compute_sizes_from_layout(dwin->monitored_dev_count, device_rows, device_length(), rows, cols, layout_gpu_opts,
                              process_fields, layout->device_positions, &layout->num_plots, layout->plot_positions,
                              layout->map_device_to_plot, &layout->process_position, &layout->setup_position,
                              dwin->options.hide_processes_list);
}

// Whether the rows of the SR-IOV functions leave enough room to the rest of
// the interface: the headers still fit on screen, no chart is lost, the charts
// keep the height they have without them up to a comfortable one, and so does
// the process list, up to a few processes. The functions go before the charts
// shrink further, as the process list also shows their values.
static bool sriov_layout_keeps_room(const struct interface_layout *without, const struct interface_layout *with,
                                    unsigned devices_count, unsigned rows) {
  static const unsigned comfortable_plot_rows = 11, few_processes_rows = 6;
  for (unsigned i = 0; i < devices_count; ++i)
    if (with->device_positions[i].posY + with->device_positions[i].sizeY > rows)
      return false;
  if (with->num_plots != without->num_plots)
    return false;
  for (unsigned i = 0; i < with->num_plots; ++i)
    if (with->plot_positions[i].sizeY < min(without->plot_positions[i].sizeY, comfortable_plot_rows))
      return false;
  return with->process_position.sizeY >= min(without->process_position.sizeY, few_processes_rows);
}

// Copies the positions into the arrays of dst
static void copy_interface_layout(struct interface_layout *dst, const struct interface_layout *src,
                                  unsigned devices_count) {
  memcpy(dst->device_positions, src->device_positions, devices_count * sizeof(*dst->device_positions));
  memcpy(dst->map_device_to_plot, src->map_device_to_plot, devices_count * sizeof(*dst->map_device_to_plot));
  memcpy(dst->plot_positions, src->plot_positions, MAX_CHARTS * sizeof(*dst->plot_positions));
  dst->num_plots = src->num_plots;
  dst->process_position = src->process_position;
  dst->setup_position = src->setup_position;
}

// The rows the SR-IOV cells need in the headers of a layout: those of the
// device that needs the most at the width the layout gives its header.
// UINT_MAX when a cell does not fit in one of them.
static unsigned sriov_layout_rows(const struct nvtop_interface *interface, enum nvtop_sriov_details mode,
                                  const struct interface_layout *layout) {
  unsigned needed = 0;
  for (unsigned i = 0; i < interface->monitored_dev_count; ++i) {
    unsigned functions = interface->options.gpu_specific_opts[i].linkedGpu->sriov_function_count;
    if (!functions)
      continue;
    unsigned per_row = sriov_cells_per_row(mode, layout->device_positions[i].sizeX);
    if (!per_row)
      return UINT_MAX;
    needed = max(needed, (functions + per_row - 1) / per_row);
  }
  return needed;
}

static void initialize_all_windows(struct nvtop_interface *dwin) {
  int rows, cols;
  getmaxyx(stdscr, rows, cols);

  unsigned int devices_count = dwin->monitored_dev_count;

  struct window_position device_positions[devices_count];
  unsigned map_device_to_plot[devices_count];
  struct window_position process_position;
  struct window_position plot_positions[MAX_CHARTS];
  struct window_position setup_position;

  // NVLink layout adjustments must happen before panel dimensions are computed.
  // any_device_has_nvlink_active is set by the probe that runs before this function.
  nvtop_adjust_field_sizes_for_nvlink();

  dwin->applied_options = dwin->options;
  memcpy(dwin->applied_gpu_opts, dwin->options.gpu_specific_opts,
         dwin->total_dev_count * sizeof(*dwin->applied_gpu_opts));
  dwin->applied_options.gpu_specific_opts = dwin->applied_gpu_opts;

  unsigned int device_rows = dwin->options.hide_device_headers ? 0 : 3 + dwin->extra_info_rows;
  nvtop_interface_gpu_opts layout_gpu_opts[devices_count];
  memcpy(layout_gpu_opts, dwin->options.gpu_specific_opts, sizeof(layout_gpu_opts));
  if (dwin->options.hide_plots)
    for (unsigned i = 0; i < devices_count; ++i)
      layout_gpu_opts[i].to_draw = 0;
  process_field_displayed process_fields =
      dwin->options.hide_processes_list ? 0 : dwin->options.process_fields_displayed;
  struct interface_layout layout = {
      .device_positions = device_positions, .map_device_to_plot = map_device_to_plot, .plot_positions = plot_positions};
  compute_interface_layout(dwin, device_rows, rows - 1, cols, layout_gpu_opts, process_fields, &layout);

  // The SR-IOV functions take rows below each header: show the most the
  // terminal has room for, up to the chosen option
  dwin->sriov_details_shown = nvtop_sriov_details_off;
  dwin->sriov_rows = 0;
  if (device_rows) {
    struct window_position sriov_device_positions[devices_count];
    unsigned sriov_map_device_to_plot[devices_count];
    struct window_position sriov_plot_positions[MAX_CHARTS];
    for (enum nvtop_sriov_details mode = dwin->options.sriov_details; mode < nvtop_sriov_details_off; ++mode) {
      unsigned sriov_rows = sriov_block_rows(dwin, mode, device_length());
      if (!sriov_rows)
        break;
      if (sriov_rows == UINT_MAX)
        continue;
      struct interface_layout with_sriov = {.device_positions = sriov_device_positions,
                                            .map_device_to_plot = sriov_map_device_to_plot,
                                            .plot_positions = sriov_plot_positions};
      compute_interface_layout(dwin, device_rows + sriov_rows, rows - 1, cols, layout_gpu_opts, process_fields,
                               &with_sriov);
      // The layout may stretch the headers wider than their natural width,
      // which fits more cells in a row. Take fewer rows as long as the layout
      // with fewer rows still has room for the cells.
      struct window_position fewer_device_positions[devices_count];
      unsigned fewer_map_device_to_plot[devices_count];
      struct window_position fewer_plot_positions[MAX_CHARTS];
      struct interface_layout with_fewer = {.device_positions = fewer_device_positions,
                                            .map_device_to_plot = fewer_map_device_to_plot,
                                            .plot_positions = fewer_plot_positions};
      for (unsigned fewer_rows; (fewer_rows = sriov_layout_rows(dwin, mode, &with_sriov)) < sriov_rows;) {
        compute_interface_layout(dwin, device_rows + fewer_rows, rows - 1, cols, layout_gpu_opts, process_fields,
                                 &with_fewer);
        if (sriov_layout_rows(dwin, mode, &with_fewer) > fewer_rows)
          break;
        copy_interface_layout(&with_sriov, &with_fewer, devices_count);
        sriov_rows = fewer_rows;
      }
      if (!sriov_layout_keeps_room(&layout, &with_sriov, devices_count, rows - 1))
        continue;
      copy_interface_layout(&layout, &with_sriov, devices_count);
      dwin->sriov_details_shown = mode;
      dwin->sriov_rows = sriov_rows;
      break;
    }
  }
  dwin->num_plots = layout.num_plots;
  process_position = layout.process_position;
  setup_position = layout.setup_position;

  alloc_plot_window(devices_count, plot_positions, map_device_to_plot, dwin);

  if (!dwin->options.hide_device_headers)
    for (unsigned int i = 0; i < devices_count; ++i) {
      alloc_device_window(device_positions[i].posY, device_positions[i].posX, device_positions[i].sizeX, &dwin->options,
                          dwin->extra_info_rows, dwin->sriov_details_shown, dwin->sriov_rows,
                          dwin->options.gpu_specific_opts[i].linkedGpu->sriov_function_count, &dwin->devices_win[i]);
    }

  alloc_process_with_option(dwin, process_position.posX, process_position.posY, process_position.sizeX,
                            process_position.sizeY);

  dwin->shortcut_window = newwin(1, cols, rows - 1, 0);

  alloc_setup_window(&setup_position, &dwin->setup_win);
  nvtop_pid = getpid();
}

static void delete_all_windows(struct nvtop_interface *dwin) {
  for (unsigned int i = 0; i < dwin->monitored_dev_count; ++i) {
    free_device_windows(&dwin->devices_win[i]);
  }
  delwin(dwin->process.process_win);
  delwin(dwin->process.process_with_option_win);
  dwin->process.process_win = NULL;
  dwin->process.process_with_option_win = NULL;
  delwin(dwin->shortcut_window);
  delwin(dwin->process.option_window.option_win);
  for (size_t i = 0; i < dwin->num_plots; ++i) {
    delwin(dwin->plots[i].win);
    delwin(dwin->plots[i].plot_window);
    free(dwin->plots[i].data);
    nvtop_braille_plot_free(&dwin->plots[i].braille);
  }
  free_setup_window(&dwin->setup_win);
  free(dwin->plots);
}

static const NCURSES_COLOR_T plot_terminal_colors[] = {COLOR_RED,  COLOR_CYAN,    COLOR_GREEN, COLOR_YELLOW,
                                                       COLOR_BLUE, COLOR_MAGENTA, COLOR_WHITE};

static void initialize_colors(const unsigned char plot_color_idx[MAX_LINES_PER_PLOT]) {
  start_color();
  short background_color;
#ifdef NCURSES_VERSION
  if (use_default_colors() == OK)
    background_color = -1;
  else
    background_color = COLOR_BLACK;
#else
  background_color = COLOR_BLACK;
#endif
  init_pair(cyan_color, COLOR_CYAN, background_color);
  init_pair(red_color, COLOR_RED, background_color);
  init_pair(green_color, COLOR_GREEN, background_color);
  init_pair(yellow_color, COLOR_YELLOW, background_color);
  init_pair(blue_color, COLOR_BLUE, background_color);
  init_pair(magenta_color, COLOR_MAGENTA, background_color);
  nvtop_meter_init_colors();
  static const short gpu_plot_pairs[MAX_LINES_PER_PLOT] = {
      gpu_util_plot_color, gpu_mem_plot_color, gpu_plot_color_3, gpu_plot_color_4};
  for (unsigned s = 0; s < MAX_LINES_PER_PLOT; ++s)
    init_pair(gpu_plot_pairs[s], plot_terminal_colors[plot_color_idx[s]], background_color);
}

// Short SR-IOV note printed after the name in a device header, e.g. " PF+4VF"
static int sriov_header_suffix(const struct nvtop_interface *interface, unsigned dev_id, char *buf, size_t len) {
  const struct gpu_info *gpu = interface->options.gpu_specific_opts[dev_id].linkedGpu;
  buf[0] = '\0';
  if (gpu->sriov_function_count)
    return snprintf(buf, len, " PF+%uVF", gpu->sriov_function_count - 1);
  return 0;
}

struct nvtop_interface *initialize_curses(unsigned total_devices, unsigned devices_count, unsigned largest_device_name,
                                          nvtop_interface_option options) {
  struct nvtop_interface *interface = calloc(1, sizeof(*interface));
  interface->options = options;
  interface->devices_win = calloc(devices_count, sizeof(*interface->devices_win));
  interface->applied_gpu_opts = calloc(total_devices, sizeof(*interface->applied_gpu_opts));
  interface->total_dev_count = total_devices;
  interface->monitored_dev_count = devices_count;
  // The SR-IOV note follows the name; only widen the field when a device has one
  unsigned largest_sriov_suffix = 0;
  for (unsigned i = 0; i < devices_count; ++i) {
    char suffix[32];
    unsigned suffix_len = (unsigned)sriov_header_suffix(interface, i, suffix, sizeof(suffix));
    largest_sriov_suffix = suffix_len > largest_sriov_suffix ? suffix_len : largest_sriov_suffix;
  }
  sizeof_device_field[device_name] = largest_device_name + 11 + largest_sriov_suffix;
  initscr();
  refresh();
  if (interface->options.use_color && has_colors() == TRUE) {
    initialize_colors(options.gpu_plot_color_idx);
    interface->colors_initialized = true;
  }
  cbreak();
  noecho();
  keypad(stdscr, TRUE);
  curs_set(0);

  // Hide decode and encode if not active for some time
  if (interface->options.encode_decode_hiding_timer > 0.) {
    nvtop_time time_now, some_time_in_past;
    some_time_in_past =
        nvtop_hmns_to_time(0, (unsigned int)(interface->options.encode_decode_hiding_timer / 60.) + 1, 0);

    nvtop_get_current_time(&time_now);
    some_time_in_past = nvtop_substract_time(time_now, some_time_in_past);
    for (size_t i = 0; i < devices_count; ++i) {
      interface->devices_win[i].last_encode_seen = some_time_in_past;
      interface->devices_win[i].last_decode_seen = some_time_in_past;
    }
  }

  interface_alloc_ring_buffer(devices_count, 4, 10 * 60 * 1000, &interface->saved_data_ring);
  initialize_all_windows(interface);
  return interface;
}

void apply_plot_colors(const unsigned char plot_color_idx[MAX_LINES_PER_PLOT]) {
  initialize_colors(plot_color_idx);
}

void clean_ncurses(struct nvtop_interface *interface) {
  endwin();
  delete_all_windows(interface);
  free(interface->options.gpu_specific_opts);
  free(interface->options.config_file_location);
  free(interface->devices_win);
  free(interface->applied_gpu_opts);
  interface_free_ring_buffer(&interface->saved_data_ring);
  free(interface);
}

static const char *memory_prefix[] = {" B", "Ki", "Mi", "Gi", "Ti", "Pi"};

static void format_bytes(char *buffer, size_t size, uint64_t bytes) {
  double value = bytes;
  size_t unit = 0;
  while (unit < sizeof(memory_prefix) / sizeof(*memory_prefix) - 1 && value >= 1000.) {
    value /= 1024.;
    ++unit;
  }
  const char *suffix = unit ? "B" : "";

  if (unit == 0 || value >= 100.)
    snprintf(buffer, size, "%.0f%s%s", value, memory_prefix[unit], suffix);
  else if (value >= 10.)
    snprintf(buffer, size, "%.1f%s%s", value, memory_prefix[unit], suffix);
  else
    snprintf(buffer, size, "%.2f%s%s", value, memory_prefix[unit], suffix);
}

/*
 * Temperatures are kept in degrees Celsius and only converted for display.
 * (9 / 5 = 1.8, and adding 2 before dividing by 5 rounds to the nearest degree
 * without going through floating point.)
 */
static unsigned int celsius_to_fahrenheit(unsigned int celsius) { return (celsius * 9 + 2) / 5 + 32; }

// Prints the temperature right-aligned in the last TEMP_FIELD_WIDTH columns of win:
// green, yellow within 5°C of the threshold and red past it. A threshold of 0
// (unknown) always draws green.
static void draw_temp(WINDOW *win, unsigned int temp, unsigned int threshold, bool celsius);

// Picks the GPU temperature to show: the hotspot or the die/edge temperature as selected,
// or whichever of the two the device reports when it lacks the other. Returns false when
// it reports neither. *threshold is the slowdown temperature to compare *temp against,
// 0 when unknown. A hotspot without a threshold of its own is offset by the edge-to-hotspot
// gap, so its color still tracks the edge temperature against the edge slowdown threshold.
static bool gpu_temperature_to_show(const struct gpu_info *device, bool prefer_hotspot, unsigned *temp,
                                    unsigned *threshold) {
  const struct gpuinfo_static_info *static_info = &device->static_info;
  const struct gpuinfo_dynamic_info *dynamic_info = &device->dynamic_info;
  bool has_edge = GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, gpu_temp);
  bool has_hotspot = GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, gpu_hotspot_temp);
  unsigned edge_threshold = GPUINFO_STATIC_FIELD_VALID(static_info, temperature_slowdown_threshold)
                                ? static_info->temperature_slowdown_threshold
                                : 0;

  if (has_hotspot && (prefer_hotspot || !has_edge)) {
    *temp = dynamic_info->gpu_hotspot_temp;
    if (GPUINFO_STATIC_FIELD_VALID(static_info, temperature_hotspot_slowdown_threshold))
      *threshold = static_info->temperature_hotspot_slowdown_threshold;
    else if (has_edge && edge_threshold && *temp >= dynamic_info->gpu_temp)
      *threshold = edge_threshold + (*temp - dynamic_info->gpu_temp);
    else
      *threshold = 0;
    return true;
  }
  if (has_edge) {
    *temp = dynamic_info->gpu_temp;
    *threshold = edge_threshold;
    return true;
  }
  return false;
}

static void draw_temp(WINDOW *win, unsigned int temp, unsigned int threshold, bool celsius) {
  if (threshold && temp >= threshold)
    wcolor_set(win, red_color, NULL);
  else if (threshold && temp + 5 >= threshold)
    wcolor_set(win, yellow_color, NULL);
  else
    wcolor_set(win, green_color, NULL);
  mvwprintw(win, 0, getmaxx(win) - TEMP_FIELD_WIDTH, " %3u", celsius ? temp : celsius_to_fahrenheit(temp));
  wstandend(win);
  waddch(win, ACS_DEGREE);
  waddch(win, celsius ? 'C' : 'F');
}

// A throughput in KiB/s, scaled up to PiB/s: the PCIe and NVLink throughputs.
// Takes unsigned long long to avoid 32-bit truncation on high-throughput hardware.
static void print_data_at_scale(WINDOW *win, unsigned long long value) {
  int prefix_off;
  double val_d = value;
  // Starts at KiB, up to the largest prefix there is
  for (prefix_off = 1; prefix_off + 1 < (int)ARRAY_SIZE(memory_prefix) && val_d >= 1000.; ++prefix_off) {
    val_d = val_d / 1024.;
  }
  if (val_d >= 100.) {
    wprintw(win, "%.1f", val_d);
  } else {
    if (val_d >= 10.) {
      wprintw(win, "%.2f", val_d);
    } else {
      wprintw(win, "%.3f", val_d);
    }
  }
  wprintw(win, " %sB/s", memory_prefix[prefix_off]);
}

// A power in watts, from milliwatts: with a tenth below 10 W, where whole watts say little (e.g. an NPU drawing 1.4 W),
// else in whole watts, truncated
static void format_power(char *buff, size_t size, unsigned milliwatts) {
  if (milliwatts < 10000)
    snprintf(buff, size, "%u.%u", milliwatts / 1000, milliwatts % 1000 / 100);
  else
    snprintf(buff, size, "%u", milliwatts / 1000);
}

static void draw_memory_clock_info(WINDOW *window, const struct gpu_info *device, bool celsius) {
  werase(window);
  const char *label =
      GPUINFO_STATIC_FIELD_VALID(&device->static_info, memory_type) ? device->static_info.memory_type : "MEM";
  if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, mem_clock_speed))
    mvwprintw(window, 0, 0, "%s %uMHz", label, device->dynamic_info.mem_clock_speed);
  else if (device->runtime_state == gpu_runtime_state_running &&
           GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, mem_clock_speed_max))
    mvwprintw(window, 0, 0, "%s %uMHz", label, device->dynamic_info.mem_clock_speed_max);
  else
    mvwprintw(window, 0, 0, "%s N/A MHz", label);
  mvwchgat(window, 0, 0, 3, 0, cyan_color, NULL);
  // Only devices that report it show a memory temperature; the others keep the
  // reserved columns blank so the fields line up across device panels.
  if (getmaxx(window) >= MEM_CLOCK_FIELD_WIDTH + TEMP_FIELD_WIDTH &&
      GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, mem_temp))
    draw_temp(window, device->dynamic_info.mem_temp,
              GPUINFO_STATIC_FIELD_VALID(&device->static_info, temperature_mem_max_threshold)
                  ? device->static_info.temperature_mem_max_threshold
                  : 0,
              celsius);
  wnoutrefresh(window);
}

static void draw_power_info(WINDOW *window, const struct gpu_info *device) {
  werase(window);
  char power[16], power_max[16];
  format_power(power, sizeof(power), device->dynamic_info.power_draw);
  format_power(power_max, sizeof(power_max), device->dynamic_info.power_draw_max);
  if (device->runtime_state == gpu_runtime_state_suspended)
    mvwprintw(window, 0, 0, "POW suspended");
  else if (device->runtime_state == gpu_runtime_state_suspending)
    mvwprintw(window, 0, 0, "POW suspending");
  else if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, power_draw) &&
           GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, power_draw_max))
    mvwprintw(window, 0, 0, "POW %3s / %3s W", power, power_max);
  else if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, power_draw))
    mvwprintw(window, 0, 0, "POW %3s W", power);
  else if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, power_draw_max))
    mvwprintw(window, 0, 0, "POW N/A / %3s W", power_max);
  else
    mvwprintw(window, 0, 0, "POW N/A W");
  mvwchgat(window, 0, 0, 3, 0, cyan_color, NULL);
  wnoutrefresh(window);
}

static inline void werase_and_wnoutrefresh(WINDOW *w) {
  werase(w);
  wnoutrefresh(w);
}

static bool cleaned_enc_window(struct device_window *dev, double encode_decode_hiding_timer, nvtop_time tnow) {
  if (encode_decode_hiding_timer > 0. && nvtop_difftime(dev->last_encode_seen, tnow) > encode_decode_hiding_timer) {
    if (dev->enc_was_visible) {
      dev->enc_was_visible = false;
      if (dev->dec_was_visible) {
        werase_and_wnoutrefresh(dev->gpu_util_enc_dec);
        werase_and_wnoutrefresh(dev->mem_util_enc_dec);
      } else {
        werase_and_wnoutrefresh(dev->gpu_util_no_enc_or_dec);
        werase_and_wnoutrefresh(dev->mem_util_no_enc_or_dec);
      }
    }
    return true;
  } else {
    return false;
  }
}

static bool cleaned_dec_window(struct device_window *dev, double encode_decode_hiding_timer, nvtop_time tnow) {
  if (encode_decode_hiding_timer > 0. && nvtop_difftime(dev->last_decode_seen, tnow) > encode_decode_hiding_timer) {
    if (dev->dec_was_visible) {
      dev->dec_was_visible = false;
      if (dev->enc_was_visible) {
        werase_and_wnoutrefresh(dev->gpu_util_enc_dec);
        werase_and_wnoutrefresh(dev->mem_util_enc_dec);
      } else {
        werase_and_wnoutrefresh(dev->gpu_util_no_enc_or_dec);
        werase_and_wnoutrefresh(dev->mem_util_no_enc_or_dec);
      }
    }
    return true;
  } else {
    return false;
  }
}

static void encode_decode_show_select(struct device_window *dev, bool encode_valid, bool decode_valid,
                                      unsigned encode_rate, unsigned decode_rate, double encode_decode_hiding_timer,
                                      bool encode_decode_shared, bool *display_encode, bool *display_decode) {
  nvtop_time tnow;
  nvtop_get_current_time(&tnow);
  if (encode_valid && encode_rate > 0) {
    *display_encode = true;
    dev->last_encode_seen = tnow;
    if (!dev->enc_was_visible) {
      dev->enc_was_visible = true;
      if (!dev->dec_was_visible) {
        werase_and_wnoutrefresh(dev->gpu_util_no_enc_and_dec);
        werase_and_wnoutrefresh(dev->mem_util_no_enc_and_dec);
      } else {
        werase_and_wnoutrefresh(dev->gpu_util_no_enc_or_dec);
        werase_and_wnoutrefresh(dev->mem_util_no_enc_or_dec);
      }
    }
  } else {
    *display_encode = !cleaned_enc_window(dev, encode_decode_hiding_timer, tnow);
  }
  // If shared, rely on decode
  *display_encode = *display_encode && !encode_decode_shared;
  if (decode_valid && decode_rate > 0) {
    *display_decode = true;
    dev->last_decode_seen = tnow;
    if (!dev->dec_was_visible) {
      dev->dec_was_visible = true;
      if (!dev->enc_was_visible) {
        werase_and_wnoutrefresh(dev->gpu_util_no_enc_and_dec);
        werase_and_wnoutrefresh(dev->mem_util_no_enc_and_dec);
      } else {
        werase_and_wnoutrefresh(dev->gpu_util_no_enc_or_dec);
        werase_and_wnoutrefresh(dev->mem_util_no_enc_or_dec);
      }
    }
  } else {
    *display_decode = !cleaned_dec_window(dev, encode_decode_hiding_timer, tnow);
  }
}

// A cell of the extra GPU info bar. Fields carry no assumption about what they
// represent: a short name and an already-formatted value, with the unit folded
// in when there is one (e.g. "1980MHz" or a plain "128"). A dedicated unit
// field can be split out later if a consumer needs the number on its own.
#define EXTRA_INFO_NAME_LEN 8
#define EXTRA_INFO_VALUE_LEN 16

struct extra_info_item {
  char name[EXTRA_INFO_NAME_LEN];
  char value[EXTRA_INFO_VALUE_LEN];
};

static void add_extra_info_item(struct extra_info_item *items, unsigned *count, unsigned max_items, const char *name,
                                unsigned number, const char *unit) {
  if (*count >= max_items)
    return;
  struct extra_info_item *item = &items[*count];
  snprintf(item->name, sizeof(item->name), "%s", name);
  snprintf(item->value, sizeof(item->value), "%u%s", number, unit);
  (*count)++;
}

// Builds, in display order, the fields the extra GPU info bar shows for one
// device: the dynamic primary clock domains when -i is on, then the static
// specs and the secondary clock domains when -X is on. Fields the driver does
// not report are simply not appended, so a device with nothing to show costs no
// row at all.
static unsigned collect_extra_info(const struct gpu_info *device, const nvtop_interface_option *options,
                                   struct extra_info_item *items, unsigned max_items) {
  unsigned count = 0;
  const struct gpuinfo_dynamic_info *dynamic_info = &device->dynamic_info;
  const struct gpuinfo_static_info *static_info = &device->static_info;

  if (options->has_gpu_info_bar && IS_VALID(gpuinfo_extra_clocks_valid, dynamic_info->valid)) {
    for (unsigned i = 0; i < dynamic_info->extra_clock_count; ++i) {
      if (dynamic_info->extra_clocks[i].secondary)
        continue;
      add_extra_info_item(items, &count, max_items, dynamic_info->extra_clocks[i].name,
                          dynamic_info->extra_clocks[i].speed, "MHz");
    }
  }

  if (options->has_all_info_bar) {
    if (GPUINFO_STATIC_FIELD_VALID(static_info, n_shared_cores))
      add_extra_info_item(items, &count, max_items, "NSHC", static_info->n_shared_cores, "");
    if (GPUINFO_STATIC_FIELD_VALID(static_info, l2cache_size))
      add_extra_info_item(items, &count, max_items, "L2CF", static_info->l2cache_size, "");
    if (GPUINFO_STATIC_FIELD_VALID(static_info, n_exec_engines))
      add_extra_info_item(items, &count, max_items, "NEXC", static_info->n_exec_engines, "");
    if (IS_VALID(gpuinfo_extra_clocks_valid, dynamic_info->valid)) {
      for (unsigned i = 0; i < dynamic_info->extra_clock_count; ++i) {
        if (!dynamic_info->extra_clocks[i].secondary)
          continue;
        add_extra_info_item(items, &count, max_items, dynamic_info->extra_clocks[i].name,
                            dynamic_info->extra_clocks[i].speed, "MHz");
      }
    }
  }

  return count;
}

// How many fields a device reports is only known once it has been refreshed at
// least once, which happens after the windows are first laid out, so the
// reserved rows are revisited on every draw. A device that reports none costs
// no row at all, which is the usual case outside NVIDIA.
static void update_extra_info_rows(struct list_head *devices, struct nvtop_interface *interface) {
  unsigned rows_needed = 0;
  const unsigned char option_sig = (interface->options.has_gpu_info_bar ? 1u : 0u) |
                                   (interface->options.has_all_info_bar ? 2u : 0u) |
                                   (interface->options.hide_device_headers ? 4u : 0u);
  const bool options_changed = option_sig != interface->extra_info_option_sig;

  if (!interface->options.hide_device_headers &&
      (interface->options.has_gpu_info_bar || interface->options.has_all_info_bar)) {
    struct extra_info_item items[MAX_EXTRA_INFO_ITEMS];
    struct gpu_info *device;
    unsigned most_fields = 0;
    list_for_each_entry(device, devices, list) {
      unsigned visible = collect_extra_info(device, &interface->options, items, MAX_EXTRA_INFO_ITEMS);
      most_fields = max(most_fields, visible);
    }
    rows_needed = (most_fields + EXTRA_INFO_PER_ROW - 1) / EXTRA_INFO_PER_ROW;
    // The NVLink error counters, when shown, take a dedicated full-width row
    // above the generic grid.
    if (interface->options.has_gpu_info_bar && any_device_has_nvlink_active)
      rows_needed += 1;
    // A driver that fails one read should not make the whole interface jump:
    // while the options stay the same rows only ever grow. An option change is
    // allowed to give rows back.
    if (!options_changed)
      rows_needed = max(rows_needed, interface->extra_info_rows);
  }

  if (rows_needed == interface->extra_info_rows && !options_changed && !interface->relayout_pending)
    return;

  // Laying the windows out again closes the setup window, so a change made from
  // there only takes effect once the user is done with it
  if (interface->setup_win.visible)
    return;

  interface->extra_info_rows = rows_needed;
  interface->extra_info_option_sig = option_sig;
  interface->relayout_pending = false;
  erase();
  refresh();
  delete_all_windows(interface);
  initialize_all_windows(interface);
}

static struct gpu_info *get_device_by_id(struct list_head *devices, unsigned id) {
  struct gpu_info *device;
  unsigned i = 0;
  list_for_each_entry(device, devices, list) {
    if (i++ == id)
      return device;
  }
  return NULL;
}

// Value of a meter averaging several engines, as the encode, decode or
// utilization ones: the rate, followed by the busiest engine when the backend
// measures it, with a shorter label, or not at all, when it does not fit
static void busiest_engine_meter_value(char *buff, size_t size, WINDOW *win, const char *prelude, bool legacy,
                                       unsigned rate, bool busiest_valid, unsigned busiest) {
  int value_space = nvtop_meter_value_space(win, prelude, legacy);
  snprintf(buff, size, "%u%%", rate);
  if (!busiest_valid)
    return;
  snprintf(buff, size, "%u%%(busiest %u%%)", rate, busiest);
  if ((int)strlen(buff) > value_space)
    snprintf(buff, size, "%u%%(max %u%%)", rate, busiest);
  if ((int)strlen(buff) > value_space)
    snprintf(buff, size, "%u%%", rate);
}

// The label of an SR-IOV function in the device header
static void sriov_function_label(char *label, size_t size, unsigned function) {
  if (function)
    snprintf(label, size, "VF%u", function);
  else
    snprintf(label, size, "PF");
}

// Memory in at most 6 characters, in the units of the memory meter (e.g. 2.08Gi)
static void format_sriov_memory(char *buffer, size_t size, uint64_t bytes) {
  double value = bytes;
  size_t unit = 0;
  while (unit < sizeof(memory_prefix) / sizeof(*memory_prefix) - 1 && value >= 1000.) {
    value /= 1024.;
    ++unit;
  }
  // The precision goes by the rounded value: 9.996 prints as 10.0, not 10.00
  if (unit == 0 || value >= 99.95)
    snprintf(buffer, size, "%.0f%s", value, memory_prefix[unit]);
  else if (value >= 9.995)
    snprintf(buffer, size, "%.1f%s", value, memory_prefix[unit]);
  else
    snprintf(buffer, size, "%.2f%s", value, memory_prefix[unit]);
}

// A value the device does not report, dimmed so it does not read as a zero
static void print_sriov_unknown(WINDOW *win, int cols) {
  wattron(win, A_DIM);
  wprintw(win, "%*s", cols, "--");
  wattroff(win, A_DIM);
}

static void draw_sriov_block(struct device_window *dev, const struct gpu_info *device, enum nvtop_sriov_details mode,
                             bool legacy_meters, struct nvtop_meter_glyphs glyphs, struct nvtop_meter_levels levels) {
  WINDOW *win = dev->sriov_block;
  if (!win)
    return;
  werase(win);
  for (unsigned fn = 0; fn < dev->sriov_cell_count && fn < device->sriov_function_count; ++fn) {
    const struct gpu_sriov_function *function = &device->sriov_functions[fn];
    int row = (int)(fn / dev->sriov_cells_per_row);
    int col = (int)((fn % dev->sriov_cells_per_row) * (dev->sriov_cell_cols + sriov_cell_spacing));
    char label[16], memory[16];
    sriov_function_label(label, sizeof(label), fn);
    if (function->memory_valid)
      format_sriov_memory(memory, sizeof(memory), function->used_memory);
    mvwaddch(win, row, col, '[');
    wcolor_set(win, cyan_color, NULL);
    wprintw(win, "%-*s", (int)sriov_label_cols, label);
    wstandend(win);
    waddch(win, ' ');
    if (mode == nvtop_sriov_details_full) {
      // The meters are windows within the block, drawn over it
      char value[16] = "--";
      if (function->gpu_util_valid)
        snprintf(value, sizeof(value), "%u%%", function->gpu_util_rate);
      nvtop_meter_draw(dev->sriov_cell_meters[fn].gpu, "GPU", function->gpu_util_valid ? function->gpu_util_rate : 0,
                       false, 0, value, legacy_meters, glyphs, levels);
      unsigned mem_rate = function->memory_valid && function->total_memory
                              ? (unsigned)(function->used_memory * 100 / function->total_memory)
                              : 0;
      nvtop_meter_draw(dev->sriov_cell_meters[fn].mem, "MEM", mem_rate, false, 0,
                       function->memory_valid ? memory : "--", legacy_meters, glyphs, levels);
      unsigned gpu_cols, mem_cols;
      sriov_full_meter_cols(dev->sriov_cell_cols, &gpu_cols, &mem_cols);
      wmove(win, row, col + (int)(sriov_full_head_cols + gpu_cols + 1 + mem_cols));
      wcolor_set(win, cyan_color, NULL);
      wprintw(win, " VID");
      wstandend(win);
      // Intel shares its video engines: the decode rate is that of the video
      if (function->decoder_valid)
        wprintw(win, " %3u%%", function->decoder_rate);
      else
        print_sriov_unknown(win, 5);
      waddch(win, ']');
    } else {
      if (function->gpu_util_valid)
        wprintw(win, "%3u%%", function->gpu_util_rate);
      else
        print_sriov_unknown(win, 4);
      waddch(win, ' ');
      if (function->memory_valid)
        wprintw(win, "%6s", memory);
      else
        print_sriov_unknown(win, 6);
      waddch(win, ']');
    }
  }
  wnoutrefresh(win);
}

static void draw_devices(struct list_head *devices, struct nvtop_interface *interface) {
  struct gpu_info *device;
  unsigned dev_id = 0;
  bool legacy_meters = !interface_supports_graphical_meters(interface);
  struct nvtop_meter_glyphs meter_glyphs = nvtop_meter_available_glyphs();
  struct nvtop_meter_levels meter_levels = interface->options.meter_levels;

  list_for_each_entry(device, devices, list) {
    struct device_window *dev = &interface->devices_win[dev_id];

    if (!dev->name_win) {
      dev_id++;
      continue;
    }

    // Headers can sit below earlier devices' charts. While setup is open,
    // only refresh the headers above the menu's overlay.
    if (interface->setup_win.visible && getbegy(dev->name_win) >= getbegy(interface->setup_win.clean_space)) {
      // Still record the encoder and decoder activity, which decides whether
      // their meters show once setup closes.
      nvtop_time tnow;
      nvtop_get_current_time(&tnow);
      if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, encoder_rate) && device->dynamic_info.encoder_rate > 0)
        dev->last_encode_seen = tnow;
      if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, decoder_rate) && device->dynamic_info.decoder_rate > 0)
        dev->last_decode_seen = tnow;
      dev_id++;
      continue;
    }

    wcolor_set(dev->name_win, cyan_color, NULL);
    mvwprintw(dev->name_win, 0, 0, "Device %-2u", dev_id);
    wstandend(dev->name_win);
    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, device_name))
      wprintw(dev->name_win, "[%s]", device->static_info.device_name);
    else
      wprintw(dev->name_win, "[N/A]");
    char sriov_suffix[32];
    if (sriov_header_suffix(interface, dev_id, sriov_suffix, sizeof(sriov_suffix)) > 0) {
      wcolor_set(dev->name_win, magenta_color, NULL);
      wprintw(dev->name_win, "%s", sriov_suffix);
      wstandend(dev->name_win);
    }
    wnoutrefresh(dev->name_win);
    const bool hvx_hmx = device->static_info.auxiliary_utilization == gpuinfo_auxiliary_utilization_hvx_hmx;
    const bool shared = !hvx_hmx && device->static_info.encode_decode_shared;
    const bool first_valid = hvx_hmx ? GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, hvx_util_rate)
                                     : GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, encoder_rate);
    const bool second_valid = hvx_hmx ? GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, hmx_util_rate)
                                      : GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, decoder_rate);
    const unsigned first_rate =
        first_valid ? (hvx_hmx ? device->dynamic_info.hvx_util_rate : device->dynamic_info.encoder_rate) : 0;
    const unsigned second_rate =
        second_valid ? (hvx_hmx ? device->dynamic_info.hmx_util_rate : device->dynamic_info.decoder_rate) : 0;
    bool display_first = false;
    bool display_second = false;
    if (hvx_hmx) {
      // Keep compute utilization visible at idle and when telemetry is missing.
      display_first = display_second = true;
    } else {
      encode_decode_show_select(dev, first_valid, second_valid, first_rate, second_rate,
                                interface->options.encode_decode_hiding_timer, shared, &display_first, &display_second);
    }

    WINDOW *gpu_util_win;
    WINDOW *mem_util_win;
    WINDOW *first_win = dev->encode_util;
    WINDOW *second_win = dev->decode_util;
    if ((display_first && display_second) || (display_second && shared)) {
      gpu_util_win = dev->gpu_util_enc_dec;
      mem_util_win = dev->mem_util_enc_dec;
      if (shared)
        second_win = dev->encdec_util;
    } else {
      if (display_first || display_second) {
        // If encode only, place at decode location
        first_win = dev->decode_util;
        gpu_util_win = dev->gpu_util_no_enc_or_dec;
        mem_util_win = dev->mem_util_no_enc_or_dec;
      } else {
        gpu_util_win = dev->gpu_util_no_enc_and_dec;
        mem_util_win = dev->mem_util_no_enc_and_dec;
      }
    }
    char buff[1024];
    if (display_first) {
      const char *label = hvx_hmx ? "HVX" : "ENC";
      if (hvx_hmx && !first_valid)
        snprintf(buff, sizeof(buff), "N/A");
      else
        busiest_engine_meter_value(buff, sizeof(buff), first_win, label, legacy_meters, first_rate,
                                   !hvx_hmx &&
                                       GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, encoder_busiest_engine_rate),
                                   device->dynamic_info.encoder_busiest_engine_rate);
      nvtop_meter_draw(first_win, label, first_rate, false, 0, buff, legacy_meters, meter_glyphs, meter_levels);
    }
    if (display_second) {
      // A shared meter shows the decoder values, like decoder_rate
      const char *label = hvx_hmx ? "HMX" : (shared ? "ENC/DEC" : "DEC");
      if (hvx_hmx && !second_valid)
        snprintf(buff, sizeof(buff), "N/A");
      else
        busiest_engine_meter_value(buff, sizeof(buff), second_win, label, legacy_meters, second_rate,
                                   !hvx_hmx &&
                                       GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, decoder_busiest_engine_rate),
                                   device->dynamic_info.decoder_busiest_engine_rate);
      nvtop_meter_draw(second_win, label, second_rate, false, 0, buff, legacy_meters, meter_glyphs, meter_levels);
    }
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, gpu_util_rate)) {
      if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, gpu_util_busiest_engine_rate)) {
        // The average of several engines hides a single busy one: the value gives the busiest
        busiest_engine_meter_value(buff, sizeof(buff), gpu_util_win, DEVICE_UNIT_NAME(device), legacy_meters,
                                   device->dynamic_info.gpu_util_rate, true,
                                   device->dynamic_info.gpu_util_busiest_engine_rate);
        bool effective = GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, effective_load_rate);
        nvtop_meter_draw(gpu_util_win, DEVICE_UNIT_NAME(device), device->dynamic_info.gpu_util_rate,
                         effective && interface->options.meter_effective_load,
                         effective ? device->dynamic_info.effective_load_rate : 0, buff, legacy_meters, meter_glyphs,
                         meter_levels);
      } else if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, effective_load_rate)) {
        int value_space = nvtop_meter_value_space(gpu_util_win, DEVICE_UNIT_NAME(device), legacy_meters);
        snprintf(buff, 1024, "%u%%(eff %u%%)", device->dynamic_info.gpu_util_rate,
                 device->dynamic_info.effective_load_rate);
        if ((int)strlen(buff) > value_space)
          snprintf(buff, 1024, "%u%%", device->dynamic_info.gpu_util_rate);
        // Without the overlay, the value still gives the effective load.
        nvtop_meter_draw(gpu_util_win, DEVICE_UNIT_NAME(device), device->dynamic_info.gpu_util_rate,
                         interface->options.meter_effective_load, device->dynamic_info.effective_load_rate, buff,
                         legacy_meters, meter_glyphs, meter_levels);
      } else {
        snprintf(buff, 1024, "%u%%", device->dynamic_info.gpu_util_rate);
        nvtop_meter_draw(gpu_util_win, DEVICE_UNIT_NAME(device), device->dynamic_info.gpu_util_rate, false, 0, buff,
                         legacy_meters, meter_glyphs, meter_levels);
      }
    } else {
      snprintf(buff, 1024, "N/A");
      nvtop_meter_draw(gpu_util_win, DEVICE_UNIT_NAME(device), 0, false, 0, buff, legacy_meters, meter_glyphs,
                       meter_levels);
    }

    struct gpuinfo_memory_display memory_info =
        gpuinfo_get_memory_display(device, interface->options.gpu_specific_opts[dev_id].show_system_memory);
    const char *memory_label = memory_info.system_memory ? "RAM" : "MEM";
    if (memory_info.total_memory_valid && memory_info.used_memory_valid) {
      double total_mem = memory_info.total_memory;
      double used_mem = memory_info.used_memory;
      double total_prefixed = total_mem, used_prefixed = used_mem;
      size_t prefix_off;
      for (prefix_off = 0; prefix_off < 5 && total_prefixed >= 1000.; ++prefix_off) {
        total_prefixed /= 1024.;
        used_prefixed /= 1024.;
      }
      int value_space = nvtop_meter_value_space(mem_util_win, memory_label, legacy_meters);
      snprintf(buff, 1024, "%.3f%s/%.3f%s", used_prefixed, memory_prefix[prefix_off], total_prefixed,
               memory_prefix[prefix_off]);
      unsigned int mem_percentage = total_mem > 0 ? (unsigned int)(100. * used_mem / total_mem) : 0;
      if ((int)strlen(buff) > value_space)
        snprintf(buff, 1024, "%.1f%s/%.1f%s", used_prefixed, memory_prefix[prefix_off], total_prefixed,
                 memory_prefix[prefix_off]);
      if ((int)strlen(buff) > value_space)
        snprintf(buff, 1024, "%u%%", mem_percentage);
      nvtop_meter_draw(mem_util_win, memory_label, mem_percentage, false, 0, buff, legacy_meters, meter_glyphs,
                       meter_levels);
    } else if (memory_info.total_memory_valid) {
      double total_mem = memory_info.total_memory;
      double total_prefixed = total_mem;
      size_t prefix_off;
      for (prefix_off = 0; prefix_off < 5 && total_prefixed >= 1000.; ++prefix_off) {
        total_prefixed /= 1024.;
      }
      int value_space = nvtop_meter_value_space(mem_util_win, memory_label, legacy_meters);
      snprintf(buff, 1024, "N/A/%.3f%s", total_prefixed, memory_prefix[prefix_off]);
      if ((int)strlen(buff) > value_space)
        snprintf(buff, 1024, "N/A/%.1f%s", total_prefixed, memory_prefix[prefix_off]);
      if ((int)strlen(buff) > value_space)
        snprintf(buff, 1024, "N/A");
      nvtop_meter_draw(mem_util_win, memory_label, 0, false, 0, buff, legacy_meters, meter_glyphs, meter_levels);
    } else {
      snprintf(buff, 1024, "N/A");
      nvtop_meter_draw(mem_util_win, memory_label, 0, false, 0, buff, legacy_meters, meter_glyphs, meter_levels);
    }

    // FAN
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, fan_speed)) {
      if (any_device_has_nvlink_active) {
        mvwprintw(dev->fan_speed, 0, 0, "FAN %3u%%",
                  device->dynamic_info.fan_speed > 100 ? 100 : device->dynamic_info.fan_speed);
        mvwchgat(dev->fan_speed, 0, 0, 3, 0, cyan_color, NULL);
      } else {
        mvwprintw(dev->fan_speed, 0, 0, " FAN %3u%%  ",
                  device->dynamic_info.fan_speed > 100 ? 100 : device->dynamic_info.fan_speed);
        mvwchgat(dev->fan_speed, 0, 1, 3, 0, cyan_color, NULL);
      }
    } else if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, fan_rpm)) {
      // A real tachometer reading is more useful than the "SYS-FAN"
      // placeholder, which is only a fallback for integrated GPUs with no
      // fan reporting (this also matches the snapshot output).
      if (any_device_has_nvlink_active) {
        mvwprintw(dev->fan_speed, 0, 0, "FAN%3uR",
                  device->dynamic_info.fan_rpm > 999 ? 999 : device->dynamic_info.fan_rpm);
        mvwchgat(dev->fan_speed, 0, 0, 3, 0, cyan_color, NULL);
      } else {
        mvwprintw(dev->fan_speed, 0, 0, "FAN %4uRPM",
                  device->dynamic_info.fan_rpm > 9999 ? 9999 : device->dynamic_info.fan_rpm);
        mvwchgat(dev->fan_speed, 0, 0, 3, 0, cyan_color, NULL);
      }
    } else if (device->static_info.integrated_graphics) {
      // Indicate system cooling when no fan measurement is reported.
      if (any_device_has_nvlink_active) {
        mvwprintw(dev->fan_speed, 0, 0, "SYS-FAN");
        mvwchgat(dev->fan_speed, 0, 0, 7, 0, cyan_color, NULL);
      } else {
        mvwprintw(dev->fan_speed, 0, 0, "  SYS-FAN  ");
        mvwchgat(dev->fan_speed, 0, 2, 7, 0, cyan_color, NULL);
      }
    } else {
      if (any_device_has_nvlink_active) {
        mvwprintw(dev->fan_speed, 0, 0, "FAN N/A");
        mvwchgat(dev->fan_speed, 0, 0, 3, 0, cyan_color, NULL);
      } else {
        mvwprintw(dev->fan_speed, 0, 0, "  FAN N/A  ");
        mvwchgat(dev->fan_speed, 0, 2, 3, 0, cyan_color, NULL);
      }
    }
    wnoutrefresh(dev->fan_speed);

    // GPU CLOCK
    werase(dev->gpu_clock_info);
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, gpu_clock_speed))
      mvwprintw(dev->gpu_clock_info, 0, 0, "%.3s %uMHz", DEVICE_UNIT_NAME(device),
                device->dynamic_info.gpu_clock_speed);
    else
      mvwprintw(dev->gpu_clock_info, 0, 0, "%.3s N/A MHz", DEVICE_UNIT_NAME(device));

    mvwchgat(dev->gpu_clock_info, 0, 0, 3, 0, cyan_color, NULL);
    const bool celsius = !interface->options.temperature_in_fahrenheit;
    unsigned gpu_temp, gpu_temp_threshold;
    if (gpu_temperature_to_show(device, interface->options.show_hotspot_temperature, &gpu_temp,
                                &gpu_temp_threshold)) {
      draw_temp(dev->gpu_clock_info, gpu_temp, gpu_temp_threshold, celsius);
    } else {
      mvwprintw(dev->gpu_clock_info, 0, getmaxx(dev->gpu_clock_info) - TEMP_FIELD_WIDTH, " N/A");
      waddch(dev->gpu_clock_info, ACS_DEGREE);
      waddch(dev->gpu_clock_info, celsius ? 'C' : 'F');
    }
    wnoutrefresh(dev->gpu_clock_info);

    // MEM CLOCK
    draw_memory_clock_info(dev->mem_clock_info, device, celsius);

    // POWER
    draw_power_info(dev->power_info, device);

    // ECC errors (professional/datacenter cards only; window absent otherwise)
    if (dev->ecc_info != NULL) {
      werase(dev->ecc_info);
      if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, ecc_corrected) ||
          GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, ecc_uncorrected)) {
        unsigned long long corrected =
            GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, ecc_corrected) ? device->dynamic_info.ecc_corrected : 0;
        unsigned long long uncorrected = GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, ecc_uncorrected)
                                             ? device->dynamic_info.ecc_uncorrected
                                             : 0;
        // Capped to match the device_ecc field width: 3 digits corrected, 2 uncorrected
        mvwprintw(dev->ecc_info, 0, 0, "ECC %3llu/%2llu", corrected > 999 ? 999 : corrected,
                  uncorrected > 99 ? 99 : uncorrected);
        mvwchgat(dev->ecc_info, 0, 0, 3, 0, cyan_color, NULL);
        // Highlight a non-zero uncorrected count in red: it signals a hardware fault
        if (uncorrected > 0)
          mvwchgat(dev->ecc_info, 0, 4, -1, 0, red_color, NULL);
      }
      wnoutrefresh(dev->ecc_info);
    }

    // NVLink info (on same row as power_info, after ECC)
    if (dev->nvlink_info != NULL) {
      werase(dev->nvlink_info);
      struct nvlink_info nvl_info = {0};
      device_nvlink_info(device, &nvl_info);
      if (nvl_info.supported) {
        wcolor_set(dev->nvlink_info, cyan_color, NULL);
        wprintw(dev->nvlink_info, "NVL");
        wcolor_set(dev->nvlink_info, magenta_color, NULL);
        if (nvl_info.version > 0)
          wprintw(dev->nvlink_info, "%u", nvl_info.version);
        else
          wprintw(dev->nvlink_info, "?");
        wstandend(dev->nvlink_info);

        if (nvl_info.num_links > 0) {
          // Active links: show link count and throughput
          if (nvl_info.num_links < 10)
            wprintw(dev->nvlink_info, " %ux ", nvl_info.num_links);
          else
            wprintw(dev->nvlink_info, "%ux ", nvl_info.num_links);

          if (nvl_info.has_throughput) {
            unsigned long long total_kib = nvl_info.aggregate_tx + nvl_info.aggregate_rx;
            print_data_at_scale(dev->nvlink_info, total_kib);
          }
        } else {
          // No active links (no bridge connected) — show "0x"
          wprintw(dev->nvlink_info, " 0x");
        }
      }
      wnoutrefresh(dev->nvlink_info);
    }

    // PCIe gen/width is shown on every platform; on Apple the RX/TX part is
    // replaced with the chassis slot label (AAPL,slot-name, e.g. "Slot-1")
    // and the die index for multi-die cards.
    werase(dev->pcie_info);
    if (device->static_info.c2c_attachment) {
      // The device is attached over NVLink-C2C instead of PCIe, so reporting a
      // PCIe generation and width would describe a link it does not use. NVML
      // exposes no byte throughput counter for C2C either, so only the link
      // count is shown, styled like the PCIe link it replaces.
      wcolor_set(dev->pcie_info, cyan_color, NULL);
      mvwprintw(dev->pcie_info, 0, 0, "C2C ");
      wcolor_set(dev->pcie_info, magenta_color, NULL);
      wprintw(dev->pcie_info, "LINK ");
      wstandend(dev->pcie_info);
      if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, c2c_link_count))
        wprintw(dev->pcie_info, "%ux", device->static_info.c2c_link_count);
      else
        wprintw(dev->pcie_info, "N/A");
    } else if (device->static_info.integrated_graphics) {
      wcolor_set(dev->pcie_info, cyan_color, NULL);
      mvwprintw(dev->pcie_info, 0, 0, "Integrated %s", DEVICE_UNIT_NAME(device));
    } else {
      wcolor_set(dev->pcie_info, cyan_color, NULL);
      mvwprintw(dev->pcie_info, 0, 0, "PCIe ");
      wcolor_set(dev->pcie_info, magenta_color, NULL);
      wprintw(dev->pcie_info, "GEN ");
      wstandend(dev->pcie_info);
      if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, pcie_link_gen) &&
          GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, pcie_link_width))
        wprintw(dev->pcie_info, "%u@%2ux", device->dynamic_info.pcie_link_gen, device->dynamic_info.pcie_link_width);
      else
        wprintw(dev->pcie_info, "N/A");
    }

#if defined(__APPLE__)
    // On Apple, replace the always-N/A RX/TX display with the chassis
    // slot + (for multi-die cards) die index. Integrated GPUs have no slot.
    // The label is budgeted against the remaining window columns so a long
    // AAPL,slot-name cannot clip the /dieN disambiguator.
    if (!device->static_info.integrated_graphics && GPUINFO_STATIC_FIELD_VALID(&device->static_info, apple_slot)) {
      wcolor_set(dev->pcie_info, magenta_color, NULL);
      wprintw(dev->pcie_info, " slot: ");
      wstandend(dev->pcie_info);

      char die_suffix[16] = "";
      int die_width = 0;
      if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, mpx_die_index)) {
        die_width = snprintf(die_suffix, sizeof(die_suffix), "/die%u", device->static_info.mpx_die_index);
        if (die_width < 0 || (size_t)die_width >= sizeof(die_suffix)) {
          die_suffix[0] = '\0';
          die_width = 0;
        }
      }
      const int available = getmaxx(dev->pcie_info) - getcurx(dev->pcie_info) - die_width;
      if (available > 0)
        wprintw(dev->pcie_info, "%.*s", available, device->static_info.apple_slot);
      wprintw(dev->pcie_info, "%s", die_suffix);
    }
#else
    if (!device->static_info.c2c_attachment) {
      // Some devices only report the throughput of both directions together
      if (!GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, pcie_rx) &&
          !GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, pcie_tx) &&
          GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, pcie_throughput)) {
        wcolor_set(dev->pcie_info, magenta_color, NULL);
        wprintw(dev->pcie_info, " Throughput: ");
        wstandend(dev->pcie_info);
        print_data_at_scale(dev->pcie_info, device->dynamic_info.pcie_throughput);
      } else {
        wcolor_set(dev->pcie_info, magenta_color, NULL);
        wprintw(dev->pcie_info, " RX: ");
        wstandend(dev->pcie_info);
        if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, pcie_rx))
          print_data_at_scale(dev->pcie_info, device->dynamic_info.pcie_rx);
        else
          wprintw(dev->pcie_info, "N/A");
        wcolor_set(dev->pcie_info, magenta_color, NULL);
        wprintw(dev->pcie_info, " TX: ");
        wstandend(dev->pcie_info);
        if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, pcie_tx))
          print_data_at_scale(dev->pcie_info, device->dynamic_info.pcie_tx);
        else
          wprintw(dev->pcie_info, "N/A");
      }
    }
#endif

    wnoutrefresh(dev->pcie_info);

    if (interface->options.has_gpu_info_bar) {
      // NVLink errors/corrections/ECC (conditional on NVLink)
      if (dev->nvlink_errors != NULL) {
        werase(dev->nvlink_errors);
        unsigned long long err_cnt = 0, cor_cnt = 0, ecc_cnt = 0;
        if (device_nvlink_error_counts(device, &err_cnt, &cor_cnt, &ecc_cnt)) {
          wcolor_set(dev->nvlink_errors, cyan_color, NULL);
          wprintw(dev->nvlink_errors, "NVL");
          wstandend(dev->nvlink_errors);
          // FLIT errors (field 38)
          wprintw(dev->nvlink_errors, " FL:");
          if (err_cnt > 0)
            wcolor_set(dev->nvlink_errors, red_color, NULL);
          wprintw(dev->nvlink_errors, "%05u", (unsigned)(err_cnt % 100000));
          wstandend(dev->nvlink_errors);
          // ECC data errors (field 160)
          wprintw(dev->nvlink_errors, " EE:");
          if (ecc_cnt > 0)
            wcolor_set(dev->nvlink_errors, red_color, NULL);
          wprintw(dev->nvlink_errors, "%05u", (unsigned)(ecc_cnt % 100000));
          wstandend(dev->nvlink_errors);
          // CRC data errors (field 45)
          wprintw(dev->nvlink_errors, " CR:");
          if (cor_cnt > 0)
            wcolor_set(dev->nvlink_errors, yellow_color, NULL);
          wprintw(dev->nvlink_errors, "%05u", (unsigned)(cor_cnt % 100000));
        }
        wnoutrefresh(dev->nvlink_errors);
      }
    }

    // Extra GPU info bar fields: clock domains and static specs packed into the
    // reserved cells. Every slot the layout did not reserve is a NULL window,
    // so nothing is drawn when the options are off or nothing is reported.
    struct extra_info_item extra_items[MAX_EXTRA_INFO_ITEMS];
    unsigned extra_count = collect_extra_info(device, &interface->options, extra_items, MAX_EXTRA_INFO_ITEMS);
    unsigned extra_slot = 0;
    for (unsigned i = 0; i < extra_count; ++i) {
      if (extra_slot >= MAX_EXTRA_INFO_ITEMS || dev->extra_info[extra_slot] == NULL)
        break;
      WINDOW *win = dev->extra_info[extra_slot];
      werase(win);
      mvwprintw(win, 0, 0, "%s %s", extra_items[i].name, extra_items[i].value);
      mvwchgat(win, 0, 0, (int)strlen(extra_items[i].name), 0, cyan_color, NULL);
      wnoutrefresh(win);
      extra_slot++;
    }
    for (; extra_slot < MAX_EXTRA_INFO_ITEMS && dev->extra_info[extra_slot]; ++extra_slot) {
      werase(dev->extra_info[extra_slot]);
      wnoutrefresh(dev->extra_info[extra_slot]);
    }

    draw_sriov_block(dev, device, interface->sriov_details_shown, legacy_meters, meter_glyphs, meter_levels);

    dev_id++;
  }
}

// The process list, merged over the devices. As a tree, which it always is
// when a device is an SR-IOV PF with VFs, each device has a row with its own
// values, under which come the processes of the device (of its PF), then for
// each VF a row with the VF's own values followed by the VF's processes.
typedef struct {
  unsigned processes_count;
  struct gpuid_and_process {
    unsigned gpu_id;
    unsigned sriov_function; // See gpu_process.sriov_function
    // The row of a device or of an SR-IOV VF: its process holds the values of
    // the device or of the VF, it is no process of its own
    bool device_row, function_row;
    // The place in the tree, set once the list is sorted: a row belongs to the
    // last function of its device (for function 0, the device has no VF row),
    // and a process is the last one of its function
    bool last_function, last_in_function;
    struct gpu_process *process;
    const struct gpu_info *device;             // The device of a device row
    const struct gpu_sriov_function *function; // The VF of a VF row
  } *processes;
  struct gpu_process *info_rows; // What the processes of the device and VF rows point to
  bool tree;
} all_processes;

static bool is_info_row(const struct gpuid_and_process *entry) { return entry->device_row || entry->function_row; }

// The values of a device, shown in its row of the process list like those of
// a process. They are those of its header: the same memory, the system RAM
// where the header shows it, and the same truncated percentage.
static void fill_device_row(struct gpu_process *row, const struct gpu_info *device, bool show_system_memory) {
  const struct gpuinfo_dynamic_info *values = &device->dynamic_info;
  memset(row, 0, sizeof(*row));
  row->type = gpu_process_unknown;
  if (GPUINFO_DYNAMIC_FIELD_VALID(values, gpu_util_rate))
    SET_GPUINFO_PROCESS(row, gpu_usage, values->gpu_util_rate);
  if (GPUINFO_DYNAMIC_FIELD_VALID(values, encoder_rate) && !device->static_info.encode_decode_shared)
    SET_GPUINFO_PROCESS(row, encode_usage, values->encoder_rate);
  if (GPUINFO_DYNAMIC_FIELD_VALID(values, decoder_rate))
    SET_GPUINFO_PROCESS(row, decode_usage, values->decoder_rate);
  struct gpuinfo_memory_display memory = gpuinfo_get_memory_display(device, show_system_memory);
  if (memory.total_memory_valid && memory.used_memory_valid) {
    SET_GPUINFO_PROCESS(row, gpu_memory_usage, memory.used_memory);
    SET_GPUINFO_PROCESS(row, gpu_memory_percentage,
                        memory.total_memory ? (unsigned)(100. * memory.used_memory / memory.total_memory) : 0);
  }
}

// The values of an SR-IOV VF, shown in its row of the process list like those
// of a process
static void fill_function_row(struct gpu_process *row, const struct gpu_info *device, unsigned function) {
  const struct gpu_sriov_function *values = &device->sriov_functions[function];
  memset(row, 0, sizeof(*row));
  row->type = gpu_process_unknown;
  row->sriov_function = function;
  if (values->gpu_util_valid)
    SET_GPUINFO_PROCESS(row, gpu_usage, values->gpu_util_rate);
  // A shared video engine is reported as decode, as the processes do
  if (values->encoder_valid && !device->static_info.encode_decode_shared)
    SET_GPUINFO_PROCESS(row, encode_usage, values->encoder_rate);
  if (values->decoder_valid)
    SET_GPUINFO_PROCESS(row, decode_usage, values->decoder_rate);
  if (values->memory_valid) {
    SET_GPUINFO_PROCESS(row, gpu_memory_usage, values->used_memory);
    if (values->total_memory && values->used_memory <= values->total_memory)
      SET_GPUINFO_PROCESS(row, gpu_memory_percentage,
                          (unsigned)((values->used_memory * 100 + values->total_memory / 2) / values->total_memory));
  }
}

static all_processes all_processes_array(struct list_head *devices, const struct nvtop_interface *interface) {
  unsigned total_processes_count = 0, function_rows_count = 0, devices_count = 0;
  struct gpu_info *device;
  unsigned dev_id = 0;

  list_for_each_entry(device, devices, list) {
    total_processes_count += device->processes_count;
    devices_count++;
    if (device->sriov_function_count > 1)
      function_rows_count += device->sriov_function_count - 1;
  }
  // The VFs need the tree, the other devices take it on for the list to read
  // the same. Always shows that same tree without VFs.
  const bool tree = function_rows_count > 0 || interface->options.process_tree == nvtop_process_tree_always;
  const unsigned info_rows_count = tree ? devices_count + function_rows_count : 0;
  total_processes_count += info_rows_count;

  all_processes merged_devices_processes = {.processes_count = total_processes_count, .tree = tree};
  if (total_processes_count) {
    merged_devices_processes.processes = calloc(total_processes_count, sizeof(*merged_devices_processes.processes));
    if (!merged_devices_processes.processes) {
      perror("Cannot allocate memory: ");
      exit(EXIT_FAILURE);
    }
  }
  if (info_rows_count) {
    merged_devices_processes.info_rows = malloc(info_rows_count * sizeof(*merged_devices_processes.info_rows));
    if (!merged_devices_processes.info_rows) {
      perror("Cannot allocate memory: ");
      exit(EXIT_FAILURE);
    }
  }

  // In the order of the tree, which an unsorted list keeps
  size_t offset = 0, info_row = 0;
  list_for_each_entry(device, devices, list) {
    unsigned functions = device->sriov_function_count ? device->sriov_function_count : 1;
    if (tree) {
      struct gpuid_and_process *entry = &merged_devices_processes.processes[offset++];
      const nvtop_interface_gpu_opts *gpu_opts =
          interface->options.gpu_specific_opts ? &interface->options.gpu_specific_opts[dev_id] : NULL;
      fill_device_row(&merged_devices_processes.info_rows[info_row], device, gpu_opts && gpu_opts->show_system_memory);
      entry->gpu_id = dev_id;
      entry->device_row = true;
      entry->device = device;
      entry->process = &merged_devices_processes.info_rows[info_row++];
    }
    for (unsigned function = 0; function < functions; ++function) {
      if (function) {
        struct gpuid_and_process *entry = &merged_devices_processes.processes[offset++];
        fill_function_row(&merged_devices_processes.info_rows[info_row], device, function);
        entry->gpu_id = dev_id;
        entry->sriov_function = function;
        entry->function_row = true;
        entry->function = &device->sriov_functions[function];
        entry->process = &merged_devices_processes.info_rows[info_row++];
      }
      for (unsigned int j = 0; j < device->processes_count; ++j) {
        // A process of a function the device does not list stays with the device
        unsigned process_function =
            device->processes[j].sriov_function < functions ? device->processes[j].sriov_function : 0;
        if (process_function != function)
          continue;
        merged_devices_processes.processes[offset].gpu_id = dev_id;
        merged_devices_processes.processes[offset].sriov_function = function;
        merged_devices_processes.processes[offset++].process = &device->processes[j];
      }
    }

    dev_id++;
  }

  return merged_devices_processes;
}

static void free_all_processes(all_processes *all_procs) {
  free(all_procs->processes);
  free(all_procs->info_rows);
}

// Marks the place of each row in the tree of a sorted list, in which the rows
// of a device, and then of a function, follow each other
static void compute_process_tree(all_processes *all_procs) {
  struct gpuid_and_process *processes = all_procs->processes;
  unsigned count = all_procs->processes_count;
  for (unsigned first = 0; first < count;) {
    unsigned end = first;
    unsigned last_function = 0;
    while (end < count && processes[end].gpu_id == processes[first].gpu_id) {
      if (processes[end].sriov_function > last_function)
        last_function = processes[end].sriov_function;
      end++;
    }
    for (unsigned i = first; i < end; ++i) {
      processes[i].last_function = processes[i].sriov_function == last_function;
      processes[i].last_in_function = !is_info_row(&processes[i]) &&
                                      (i + 1 == end || processes[i + 1].sriov_function != processes[i].sriov_function);
    }
    first = end;
  }
}

static int compare_process_field(const struct gpuid_and_process *p1, const struct gpuid_and_process *p2,
                                  enum process_field field, bool descending) {
  const struct gpu_process *a = p1->process, *b = p2->process;
  bool valid_a = true, valid_b = true;
  int comparison = 0;
#define COMPARE_PROCESS_VALUE(member)                                                                                 \
  valid_a = GPUINFO_PROCESS_FIELD_VALID(a, member);                                                                      \
  valid_b = GPUINFO_PROCESS_FIELD_VALID(b, member);                                                                      \
  if (valid_a && valid_b)                                                                                               \
    comparison = (a->member > b->member) - (a->member < b->member)
  switch (field) {
  case process_pid:
    comparison = (a->pid > b->pid) - (a->pid < b->pid);
    break;
  case process_gpu_id:
    comparison = (p1->gpu_id > p2->gpu_id) - (p1->gpu_id < p2->gpu_id);
    break;
  case process_type:
    comparison = (a->type > b->type) - (a->type < b->type);
    break;
  case process_user:
    valid_a = GPUINFO_PROCESS_FIELD_VALID(a, user_name);
    valid_b = GPUINFO_PROCESS_FIELD_VALID(b, user_name);
    if (valid_a && valid_b)
      comparison = strcmp(a->user_name, b->user_name);
    break;
  case process_command:
    valid_a = GPUINFO_PROCESS_FIELD_VALID(a, cmdline);
    valid_b = GPUINFO_PROCESS_FIELD_VALID(b, cmdline);
    if (valid_a && valid_b)
      comparison = strcmp(a->cmdline, b->cmdline);
    break;
  case process_memory:
    COMPARE_PROCESS_VALUE(gpu_memory_usage);
    break;
  case process_cpu_usage:
    COMPARE_PROCESS_VALUE(cpu_usage);
    break;
  case process_cpu_mem_usage:
    COMPARE_PROCESS_VALUE(cpu_memory_res);
    break;
  case process_gpu_rate:
    COMPARE_PROCESS_VALUE(gpu_usage);
    break;
  case process_enc_rate:
    COMPARE_PROCESS_VALUE(encode_usage);
    break;
  case process_dec_rate:
    COMPARE_PROCESS_VALUE(decode_usage);
    break;
  case process_field_count:
    return 0;
  }
#undef COMPARE_PROCESS_VALUE
  // Missing values sort last in either direction. Two missing values are tied.
  if (valid_a != valid_b)
    return valid_a ? -1 : 1;
  comparison = (comparison > 0) - (comparison < 0);
  return descending ? -comparison : comparison;
}

// qsort has no context argument; process sorting runs synchronously in the UI.
static const nvtop_interface_option *process_sort_options;
static bool process_sort_tree;

static int compare_processes(const void *pp1, const void *pp2) {
  const struct gpuid_and_process *p1 = pp1, *p2 = pp2;
  // The tree keeps the rows of a device, then of a function, together: the
  // processes are only sorted within them. The order of the groups does not
  // follow the sort direction. Grouping by device is required for the tree,
  // for every device: the rows of a PF must stay in one block, and the
  // processes of the other devices have no place to sort into around it.
  if (process_sort_tree) {
    if (p1->gpu_id != p2->gpu_id)
      return p1->gpu_id < p2->gpu_id ? -1 : 1;
    if (p1->device_row != p2->device_row)
      return p1->device_row ? -1 : 1;
    if (p1->sriov_function != p2->sriov_function)
      return p1->sriov_function < p2->sriov_function ? -1 : 1;
    if (p1->function_row != p2->function_row)
      return p1->function_row ? -1 : 1;
  }
  for (unsigned i = 0; i < process_sort_options->process_sort_count; ++i) {
    int comparison = compare_process_field(p1, p2, process_sort_options->process_sort_fields[i],
                                           process_sort_options->sort_descending_order);
    if (comparison)
      return comparison;
  }
  // Keep exact ties deterministic across refreshes, including a PID on two GPUs.
  int comparison = compare_process_field(p1, p2, process_pid, false);
  return comparison ? comparison : compare_process_field(p1, p2, process_gpu_id, false);
}

static void sort_process(all_processes all_procs, const nvtop_interface_option *options) {
  if (!all_procs.processes_count || !all_procs.processes)
    return;
  // Without sort fields, the list keeps the order it was built in
  if (options->process_sort_count) {
    process_sort_options = options;
    process_sort_tree = all_procs.tree;
    qsort(all_procs.processes, all_procs.processes_count, sizeof(*all_procs.processes), compare_processes);
    process_sort_options = NULL;
    process_sort_tree = false;
  }
  if (all_procs.tree)
    compute_process_tree(&all_procs);
}

// The filter query is typed in the shortcut bar, hence the process list keeps its full width
static bool process_option_window_is_open(const struct process_window *process) {
  return process->option_window.state == nvtop_option_state_kill ||
         process->option_window.state == nvtop_option_state_sort_by;
}

static bool process_matches_filter(const struct gpu_process *process, const char *filter) {
  if (GPUINFO_PROCESS_FIELD_VALID(process, cmdline) && process->cmdline && strcasestr(process->cmdline, filter))
    return true;
  if (GPUINFO_PROCESS_FIELD_VALID(process, user_name) && process->user_name && strcasestr(process->user_name, filter))
    return true;
  return false;
}

// The list is normalized by interface_set_hidden_users; names are matched exactly.
static bool user_in_list(const char *user, const char *list) {
  size_t user_len = strlen(user);
  for (const char *name = list; *name;) {
    size_t name_len = strcspn(name, ",");
    if (name_len == user_len && strncmp(name, user, user_len) == 0)
      return true;
    name += name_len;
    if (*name == ',')
      name++;
  }
  return false;
}

static bool process_matches_options(const struct gpu_process *process, const nvtop_interface_option *options) {
  if (!options)
    return true;
  unsigned type_mask = (options->show_graphical_processes ? gpu_process_graphical : 0) |
                       (options->show_compute_processes ? gpu_process_compute : 0);
  // Processes of unknown type are always shown, there is nothing to filter on.
  if (process->type != gpu_process_unknown && !(process->type & type_mask))
    return false;
  if (options->filter_user_name[0] && (!GPUINFO_PROCESS_FIELD_VALID(process, user_name) || !process->user_name ||
                                       strcmp(process->user_name, options->filter_user_name) != 0))
    return false;
  if (options->hide_user_names[0] && GPUINFO_PROCESS_FIELD_VALID(process, user_name) && process->user_name &&
      user_in_list(process->user_name, options->hide_user_names))
    return false;
  return true;
}

static void filter_processes(all_processes *all_procs, struct nvtop_interface *interface) {
  const nvtop_interface_option *options = &interface->options;
  unsigned kept = 0;
  for (unsigned procId = 0; procId < all_procs->processes_count; ++procId) {
    struct gpu_process *process = all_procs->processes[procId].process;
    // The rows of the devices and VFs stay, so a VF used from a virtual
    // machine is still shown
    if (is_info_row(&all_procs->processes[procId])) {
      all_procs->processes[kept++] = all_procs->processes[procId];
      continue;
    }
    if (options->filter_nvtop_pid && !options->imported_processes && process->pid == nvtop_pid)
      continue;
    if (!process_matches_options(process, options))
      continue;
    if (interface->process.filter[0] && !process_matches_filter(process, interface->process.filter))
      continue;
    all_procs->processes[kept++] = all_procs->processes[procId];
  }
  all_procs->processes_count = kept;
}

static const char *columnName[process_field_count] = {
    "PID", "USER", "DEV", "TYPE", "DEV%", "ENC", "DEC", "DEV MEM", "CPU%", "HOST MEM", "Command",
};

static void update_selected_offset_with_window_size(unsigned int *selected_row, unsigned int *offset,
                                                    unsigned int row_available_to_draw, unsigned int num_to_draw) {

  if (!num_to_draw)
    return;

  if (*selected_row > num_to_draw - 1)
    *selected_row = num_to_draw - 1;

  if (*offset > *selected_row)
    *offset = *selected_row;

  if (*offset + row_available_to_draw - 1 < *selected_row)
    *offset = *selected_row - row_available_to_draw + 1;

  while (row_available_to_draw > num_to_draw - *offset && *offset != 0)
    *offset -= 1;
}

#define process_buffer_line_size 8192
static char process_print_buffer[process_buffer_line_size];

// Prints the line from its column offset_column on, at most cols columns of
// it. The line counts in characters on screen, not bytes: the tree glyphs and
// command lines may hold characters of several bytes, or two columns wide.
// A character that does not print shows as an escape, which ncurses does not
// expand or act on: "^I" for a tab, "^J" for a newline, "^?" for DEL, and "?"
// for an invalid byte or any other character without a width (e.g. the C1
// controls).
static void print_line_columns(WINDOW *win, int row, const char *line, unsigned offset_column, unsigned cols) {
  mbstate_t state;
  memset(&state, 0, sizeof(state));
  size_t remaining = strlen(line);
  unsigned column = 0;
  wmove(win, row, 0);
  while (remaining && column < offset_column + cols) {
    wchar_t character;
    size_t length = mbrtowc(&character, line, remaining, &state);
    char escape[3] = "?";
    const char *text = line;
    size_t text_length = length;
    int width;
    if (length == (size_t)-1 || length == (size_t)-2) {
      length = 1;
      memset(&state, 0, sizeof(state));
      text = escape;
      text_length = width = 1;
    } else if (length == 0) {
      break;
    } else if ((width = wcwidth(character)) < 0) {
      if (character < 0x20 || character == 0x7f) {
        escape[0] = '^';
        escape[1] = character == 0x7f ? '?' : (char)('@' + character);
      }
      text = escape;
      text_length = width = (int)strlen(escape);
    }
    if (column + width > offset_column + cols)
      break;
    if (column >= offset_column) {
      waddnstr(win, text, (int)text_length);
    } else if (column + width > offset_column) {
      // A character cut by the left edge leaves blanks
      for (unsigned i = offset_column; i < column + width; ++i)
        waddch(win, ' ');
    }
    column += width;
    line += length;
    remaining -= length;
  }
}

// The tree glyphs under the device rows in the Command column
static const char *process_tree_prefix(const struct gpuid_and_process *entry, bool tree, bool box_drawing) {
  if (!tree || entry->device_row)
    return "";
  if (!entry->sriov_function)
    return entry->last_function && entry->last_in_function ? (box_drawing ? "└─ " : "`- ")
                                                           : (box_drawing ? "├─ " : "|- ");
  if (entry->function_row)
    return entry->last_function ? (box_drawing ? "└─" : "`-") : (box_drawing ? "├─" : "|-");
  if (entry->last_function)
    return entry->last_in_function ? (box_drawing ? "  └─ " : "  `- ") : (box_drawing ? "  ├─ " : "  |- ");
  return entry->last_in_function ? (box_drawing ? "│ └─ " : "| `- ") : (box_drawing ? "│ ├─ " : "| |- ");
}

static void print_processes_on_screen(all_processes all_procs, struct process_window *process,
                                      enum process_field sort_criterion, process_field_displayed fields_to_display,
                                      bool dynamic_memory_units, bool box_drawing) {
  WINDOW *win = process_option_window_is_open(process) ? process->process_with_option_win : process->process_win;
  struct gpuid_and_process *processes = all_procs.processes;

  unsigned int rows, cols;
  getmaxyx(win, rows, cols);
  rows -= 1;

  update_selected_offset_with_window_size(&process->selected_row, &process->offset, rows, all_procs.processes_count);
  if (process->offset_column + cols >= process_buffer_line_size)
    process->offset_column = process_buffer_line_size - cols - 1;

  size_t special_row = process->selected_row;

  char pid_str[sizeof_process_field[process_pid] + 1];
  char guid_str[sizeof_process_field[process_gpu_id] + 1];
  char memory[sizeof_process_field[process_memory] + 1];
  char cpu_percent[sizeof_process_field[process_cpu_usage] + 1];
  char cpu_mem[sizeof_process_field[process_cpu_mem_usage] + 1];

  unsigned int start_at_process = process->offset;
  unsigned int end_at_process = start_at_process + rows;

  int printed = 0;
  int column_sort_start = 0, column_sort_end = sizeof_process_field[0];
  memset(process_print_buffer, 0, sizeof(process_print_buffer));
  for (enum process_field i = process_pid; i < process_field_count; ++i) {
    if (i == sort_criterion) {
      column_sort_start = printed;
      column_sort_end =
          i == process_command ? process_buffer_line_size - 4 : column_sort_start + sizeof_process_field[i];
    }
    if (!process_is_field_displayed(i, fields_to_display))
      continue;
    printed += snprintf(&process_print_buffer[printed], process_buffer_line_size - printed, "%*s ",
                        sizeof_process_field[i], columnName[i]);
  }

  mvwprintw(win, 0, 0, "%.*s", cols, &process_print_buffer[process->offset_column]);
  wclrtoeol(win);
  mvwchgat(win, 0, 0, -1, A_STANDOUT, green_color, NULL);
  set_attribute_between(win, 0, column_sort_start - (int)process->offset_column,
                        column_sort_end - (int)process->offset_column, A_STANDOUT, cyan_color);

  int start_col_process_type = 0;
  for (enum process_field i = process_pid; i < process_type; ++i) {
    if (process_is_field_displayed(i, fields_to_display))
      start_col_process_type += sizeof_process_field[i] + 1;
  }
  int end_col_process_type = start_col_process_type + sizeof_process_field[process_type];

  static unsigned printed_last_call = 0;
  unsigned last_line_printed = 0;
  for (unsigned int i = start_at_process; i < end_at_process && i < all_procs.processes_count; ++i) {
    memset(process_print_buffer, 0, sizeof(process_print_buffer));

    printed = 0;
    const bool function_row = processes[i].function_row, device_row = processes[i].device_row;
    const bool info_row = function_row || device_row;
    if (process_is_field_displayed(process_pid, fields_to_display)) {
      size_t size = info_row ? (size_t)snprintf(pid_str, sizeof(pid_str), "-")
                                 : (size_t)snprintf(pid_str, sizeof_process_field[process_pid] + 1, "%" PRIdMAX,
                                                    (intmax_t)processes[i].process->pid);
      if (size == sizeof_process_field[process_pid] + 1)
        pid_str[sizeof_process_field[process_pid]] = '\0';
      printed += snprintf(&process_print_buffer[printed], process_buffer_line_size, "%*s ",
                          sizeof_process_field[process_pid], pid_str);
    }

    if (process_is_field_displayed(process_user, fields_to_display)) {
      const char *username;
      if (info_row) {
        username = "";
      } else if (GPUINFO_PROCESS_FIELD_VALID(processes[i].process, user_name)) {
        username = processes[i].process->user_name;
      } else {
        username = "N/A";
      }

      printed += snprintf(&process_print_buffer[printed], process_buffer_line_size - printed, "%*s ",
                          sizeof_process_field[process_user], username);
    }

    if (process_is_field_displayed(process_gpu_id, fields_to_display)) {
      snprintf(guid_str, sizeof(guid_str), "%u", processes[i].gpu_id);
      printed += snprintf(&process_print_buffer[printed], process_buffer_line_size - printed, "%*s ",
                          sizeof_process_field[process_gpu_id], guid_str);
    }

    if (process_is_field_displayed(process_type, fields_to_display)) {
      if (device_row) {
        printed += snprintf(&process_print_buffer[printed], process_buffer_line_size - printed, "%*s ",
                            sizeof_process_field[process_type], "DEV");
      } else if (function_row) {
        char function_name[sizeof_process_field[process_type] + 1];
        snprintf(function_name, sizeof(function_name), "VF%u", processes[i].sriov_function);
        printed += snprintf(&process_print_buffer[printed], process_buffer_line_size - printed, "%*s ",
                            sizeof_process_field[process_type], function_name);
      } else if (processes[i].process->type == gpu_process_graphical_compute) {
        printed += snprintf(&process_print_buffer[printed], process_buffer_line_size - printed, "%*s ",
                            sizeof_process_field[process_type], "Both G+C");
      } else if (processes[i].process->type == gpu_process_graphical) {
        printed += snprintf(&process_print_buffer[printed], process_buffer_line_size - printed, "%*s ",
                            sizeof_process_field[process_type], "Graphic");
      } else {
        printed += snprintf(&process_print_buffer[printed], process_buffer_line_size - printed, "%*s ",
                            sizeof_process_field[process_type], "Compute");
      }
    }

    if (process_is_field_displayed(process_gpu_rate, fields_to_display)) {
      unsigned gpu_usage = 0;
      if (GPUINFO_PROCESS_FIELD_VALID(processes[i].process, gpu_usage)) {
        gpu_usage = processes[i].process->gpu_usage;
        printed += snprintf(&process_print_buffer[printed], process_buffer_line_size - printed, "%3u%% ", gpu_usage);
      } else {
        printed += snprintf(&process_print_buffer[printed], process_buffer_line_size - printed, "N/A  ");
      }
    }

    if (process_is_field_displayed(process_enc_rate, fields_to_display)) {
      unsigned encoder_rate = 0;
      if (GPUINFO_PROCESS_FIELD_VALID(processes[i].process, encode_usage)) {
        encoder_rate = processes[i].process->encode_usage;
        printed += snprintf(&process_print_buffer[printed], process_buffer_line_size - printed, "%3u%% ", encoder_rate);
      } else {
        printed += snprintf(&process_print_buffer[printed], process_buffer_line_size - printed, "N/A  ");
      }
    }

    if (process_is_field_displayed(process_dec_rate, fields_to_display)) {
      unsigned decode_rate = 0;
      if (GPUINFO_PROCESS_FIELD_VALID(processes[i].process, decode_usage)) {
        decode_rate = processes[i].process->decode_usage;
        printed += snprintf(&process_print_buffer[printed], process_buffer_line_size - printed, "%3u%% ", decode_rate);
      } else {
        printed += snprintf(&process_print_buffer[printed], process_buffer_line_size - printed, "N/A  ");
      }
    }

    if (process_is_field_displayed(process_memory, fields_to_display)) {
      if (GPUINFO_PROCESS_FIELD_VALID(processes[i].process, gpu_memory_usage)) {
        if (dynamic_memory_units) {
          char formatted_memory[sizeof(memory)];
          format_bytes(formatted_memory, sizeof(formatted_memory), processes[i].process->gpu_memory_usage);
          if (GPUINFO_PROCESS_FIELD_VALID(processes[i].process, gpu_memory_percentage)) {
            snprintf(memory, sizeof(memory), "%s %3u%%", formatted_memory, processes[i].process->gpu_memory_percentage);
          } else {
            snprintf(memory, sizeof(memory), "%s", formatted_memory);
          }
        } else if (GPUINFO_PROCESS_FIELD_VALID(processes[i].process, gpu_memory_percentage)) {
          snprintf(memory, 9 + 1, "%6uMiB", (unsigned)(processes[i].process->gpu_memory_usage / 1048576));
          snprintf(memory + 9, sizeof_process_field[process_memory] - 9 + 1, " %3u%%",
                   processes[i].process->gpu_memory_percentage);
        } else {
          snprintf(memory, sizeof_process_field[process_memory], "%6uMiB",
                   (unsigned)(processes[i].process->gpu_memory_usage / 1048576));
        }
      } else {
        snprintf(memory, sizeof_process_field[process_memory], "%s", "N/A");
      }
      printed += snprintf(&process_print_buffer[printed], process_buffer_line_size - printed, "%*s ",
                          sizeof_process_field[process_memory], memory);
    }

    if (process_is_field_displayed(process_cpu_usage, fields_to_display)) {
      if (info_row)
        cpu_percent[0] = '\0';
      else if (GPUINFO_PROCESS_FIELD_VALID(processes[i].process, cpu_usage))
        snprintf(cpu_percent, sizeof_process_field[process_cpu_usage] + 1, "%u%%", processes[i].process->cpu_usage);
      else
        snprintf(cpu_percent, sizeof_process_field[process_cpu_usage] + 1, "   N/A");
      printed += snprintf(&process_print_buffer[printed], process_buffer_line_size - printed, "%*s ",
                          sizeof_process_field[process_cpu_usage], cpu_percent);
    }

    if (process_is_field_displayed(process_cpu_mem_usage, fields_to_display)) {
      if (info_row) {
        cpu_mem[0] = '\0';
      } else if (GPUINFO_PROCESS_FIELD_VALID(processes[i].process, cpu_memory_res)) {
        if (dynamic_memory_units)
          format_bytes(cpu_mem, sizeof(cpu_mem), processes[i].process->cpu_memory_res);
        else
          snprintf(cpu_mem, sizeof_process_field[process_cpu_mem_usage] + 1, "%zuMiB",
                   processes[i].process->cpu_memory_res / 1048576);
      } else {
        snprintf(cpu_mem, sizeof_process_field[process_cpu_mem_usage] + 1, "N/A");
      }
      printed += snprintf(&process_print_buffer[printed], process_buffer_line_size - printed, "%*s ",
                          sizeof_process_field[process_cpu_mem_usage], cpu_mem);
    }

    if (process_is_field_displayed(process_command, fields_to_display)) {
      printed += snprintf(&process_print_buffer[printed], process_buffer_line_size - printed, "%s",
                          process_tree_prefix(&processes[i], all_procs.tree, box_drawing));
      if (device_row) {
        const struct gpu_info *device = processes[i].device;
        printed += snprintf(&process_print_buffer[printed], process_buffer_line_size - printed, "%s",
                            GPUINFO_STATIC_FIELD_VALID(&device->static_info, device_name)
                                ? device->static_info.device_name
                                : "N/A");
        if (device->sriov_function_count)
          printed += snprintf(&process_print_buffer[printed], process_buffer_line_size - printed, " %s PF+%uVF %s",
                              box_drawing ? "◆" : "-", device->sriov_function_count - 1, box_drawing ? "◆" : "-");
      } else if (function_row) {
        const char *driver = processes[i].function->driver;
        printed += snprintf(&process_print_buffer[printed], process_buffer_line_size - printed, "VF%u %s",
                            processes[i].sriov_function, driver[0] ? driver : "no driver");
      } else if (GPUINFO_PROCESS_FIELD_VALID(processes[i].process, cmdline)) {
        printed += snprintf(&process_print_buffer[printed], process_buffer_line_size - printed, "%.*s",
                            process_buffer_line_size - printed, processes[i].process->cmdline);
      }
    }

    unsigned int write_at = i - start_at_process + 1;
    print_line_columns(win, write_at, process_print_buffer, process->offset_column, cols);
    unsigned row, col;
    getyx(win, row, col);
    (void)col;
    if (row == write_at)
      wclrtoeol(win);
    last_line_printed = write_at;
    if (i == special_row) {
      mvwchgat(win, write_at, 0, -1, A_STANDOUT, cyan_color, NULL);
    } else {
      if (process_is_field_displayed(process_type, fields_to_display)) {
        if (info_row) {
          set_attribute_between(win, write_at, start_col_process_type - (int)process->offset_column,
                                end_col_process_type - (int)process->offset_column, 0, cyan_color);
        } else if (processes[i].process->type == gpu_process_graphical_compute) {
          set_attribute_between(win, write_at, start_col_process_type - (int)process->offset_column,
                                start_col_process_type - (int)process->offset_column + 4, 0, cyan_color);
          set_attribute_between(win, write_at, end_col_process_type - (int)process->offset_column - 3,
                                end_col_process_type - (int)process->offset_column - 2, 0, yellow_color);
          set_attribute_between(win, write_at, end_col_process_type - (int)process->offset_column - 1,
                                end_col_process_type - (int)process->offset_column, 0, magenta_color);
        } else if (processes[i].process->type == gpu_process_graphical) {
          set_attribute_between(win, write_at, start_col_process_type - (int)process->offset_column,
                                end_col_process_type - (int)process->offset_column, 0, yellow_color);
        } else {
          set_attribute_between(win, write_at, start_col_process_type - (int)process->offset_column,
                                end_col_process_type - (int)process->offset_column, 0, magenta_color);
        }
      }
    }
  }
  if (printed_last_call > last_line_printed) {
    for (unsigned i = last_line_printed + 1; i <= rows && i <= printed_last_call; ++i) {
      wmove(win, i, 0);
      wclrtoeol(win);
    }
  }
  printed_last_call = last_line_printed;
  wnoutrefresh(win);
}

static void update_process_option_win(struct nvtop_interface *interface);

// The selection goes over the rows of the devices and SR-IOV VFs too, so that
// every row can be scrolled to, but these rows have no process to act on
static void update_process_selection(const all_processes *all_procs, struct process_window *process) {
  if (!all_procs->processes_count) {
    process->selected_row = 0;
    process->selected_pid = -1;
    return;
  }
  if (process->selected_row >= all_procs->processes_count)
    process->selected_row = all_procs->processes_count - 1;
  const struct gpuid_and_process *selected = &all_procs->processes[process->selected_row];
  process->selected_pid = is_info_row(selected) ? -1 : selected->process->pid;
}

static void draw_processes(struct list_head *devices, struct nvtop_interface *interface) {
  if (interface->options.hide_processes_list)
    return;

  if (interface->process.process_win == NULL)
    return;

  if (interface->process.option_window.state != interface->process.option_window.previous_state) {
    werase(interface->process.option_window.option_win);
    wclear(interface->process.process_win);
    wclear(interface->process.process_with_option_win);
    wnoutrefresh(interface->process.option_window.option_win);
  }
  if (process_option_window_is_open(&interface->process))
    update_process_option_win(interface);

  all_processes all_procs = all_processes_array(devices, interface);
  filter_processes(&all_procs, interface);
  sort_process(all_procs, &interface->options);

  update_process_selection(&all_procs, &interface->process);

  unsigned largest_username = 4;
  for (unsigned i = 0; i < all_procs.processes_count; ++i) {
    if (GPUINFO_PROCESS_FIELD_VALID(all_procs.processes[i].process, user_name)) {
      unsigned length = strlen(all_procs.processes[i].process->user_name);
      if (length > largest_username)
        largest_username = length;
    }
  }
  sizeof_process_field[process_user] = largest_username;

  print_processes_on_screen(all_procs, &interface->process,
                            interface->options.process_sort_count ? interface->options.process_sort_fields[0]
                                                                  : process_field_count,
                            interface->options.process_fields_displayed, interface->options.dynamic_memory_units,
                            nvtop_meter_available_glyphs().box_drawing);
  free_all_processes(&all_procs);
}

static const char *signalNames[] = {
    "Cancel",  "SIGHUP",    "SIGINT",  "SIGQUIT",  "SIGILL",  "SIGTRAP", "SIGABRT", "SIGBUS",
    "SIGFPE",  "SIGKILL",   "SIGUSR1", "SIGSEGV",  "SIGUSR2", "SIGPIPE", "SIGALRM", "SIGTERM",
    "SIGCHLD", "SIGCONT",   "SIGSTOP", "SIGTSTP",  "SIGTTIN", "SIGTTOU", "SIGURG",  "SIGXCPU",
    "SIGXFSZ", "SIGVTALRM", "SIGPROF", "SIGWINCH", "SIGIO",   "SIGPWR",  "SIGSYS",
};

// SIGPWR does not exist on FreeBSD or Apple, while it is a synonym for SIGINFO on Linux
#if defined(__FreeBSD__) || defined(__APPLE__)
#define SIGPWR SIGINFO
#endif

static const int signalValues[ARRAY_SIZE(signalNames)] = {
    -1,      SIGHUP,  SIGINT,  SIGQUIT,   SIGILL,  SIGTRAP,  SIGABRT, SIGBUS,  SIGFPE,  SIGKILL, SIGUSR1,
    SIGSEGV, SIGUSR2, SIGPIPE, SIGALRM,   SIGTERM, SIGCHLD,  SIGCONT, SIGSTOP, SIGTSTP, SIGTTIN, SIGTTOU,
    SIGURG,  SIGXCPU, SIGXFSZ, SIGVTALRM, SIGPROF, SIGWINCH, SIGIO,   SIGPWR,  SIGSYS,
};

static const size_t nvtop_num_signals = ARRAY_SIZE(signalNames) - 1;

static void draw_kill_option(struct nvtop_interface *interface) {
  WINDOW *win = interface->process.option_window.option_win;
  wattr_set(win, A_REVERSE, green_color, NULL);
  mvwprintw(win, 0, 0, "Send signal:");
  wstandend(win);
  wprintw(win, " ");
  int rows, cols;
  getmaxyx(win, rows, cols);

  size_t start_at_option = interface->process.option_window.offset;
  size_t end_at_option = start_at_option + rows - 1;

  for (size_t i = start_at_option; i < end_at_option && i <= nvtop_num_signals; ++i) {
    if (i == interface->process.option_window.selected_row) {
      wattr_set(win, A_STANDOUT, cyan_color, NULL);
    }
    wprintw(win, "%*zu %s", 2, i, signalNames[i]);
    getyx(win, rows, cols);

    for (unsigned int j = cols; j < option_window_size; ++j)
      wprintw(win, " ");
    if (i == interface->process.option_window.selected_row) {
      wstandend(win);
      mvwprintw(win, rows, option_window_size - 1, " ");
    }
  }
  wnoutrefresh(win);
}

static void draw_sort_option(struct nvtop_interface *interface) {
  WINDOW *win = interface->process.option_window.option_win;
  wattr_set(win, A_REVERSE, green_color, NULL);
  mvwprintw(win, 0, 0, "Sort by     ");
  wstandend(win);
  wprintw(win, " ");
  int rows, cols;
  if (interface->process.option_window.offset == 0) {
    if (interface->process.option_window.selected_row == 0) {
      wattr_set(win, A_STANDOUT, cyan_color, NULL);
    }
    wprintw(win, "Cancel");
    getyx(win, rows, cols);
    for (unsigned int j = cols; j < option_window_size; ++j)
      wprintw(win, " ");
    if (interface->process.option_window.selected_row == 0) {
      wstandend(win);
      mvwprintw(win, rows, option_window_size - 1, " ");
    }
  }
  getmaxyx(win, rows, cols);

  size_t start_at_option = interface->process.option_window.offset == 0 ? interface->process.option_window.offset
                                                                        : interface->process.option_window.offset - 1;
  size_t end_at_option =
      interface->process.option_window.offset == 0 ? start_at_option + rows - 2 : start_at_option + rows - 1;

  unsigned option_index = 0;
  for (enum process_field field = process_pid; field < process_field_count; ++field) {
    if (process_is_field_displayed(field, interface->options.process_fields_displayed)) {
      if (option_index >= start_at_option && option_index < end_at_option) {
        if (option_index + 1 == interface->process.option_window.selected_row) {
          wattr_set(win, A_STANDOUT, cyan_color, NULL);
        }
        wprintw(win, "%s", columnName[field]);
        getyx(win, rows, cols);
        for (unsigned int j = cols; j < option_window_size; ++j)
          wprintw(win, " ");

        if (option_index + 1 == interface->process.option_window.selected_row) {
          wstandend(win);
          mvwprintw(win, rows, option_window_size - 1, " ");
        }
      }
      option_index++;
    }
  }
  wnoutrefresh(win);
}

static void update_process_option_win(struct nvtop_interface *interface) {
  unsigned int rows, cols;
  getmaxyx(interface->process.option_window.option_win, rows, cols);
  rows -= 1;
  (void)cols;
  unsigned int num_options = 0;
  switch (interface->process.option_window.state) {
  case nvtop_option_state_kill:
    num_options = nvtop_num_signals + 1; // Option + Cancel
    break;
  case nvtop_option_state_sort_by:
    num_options = process_field_displayed_count(interface->options.process_fields_displayed) + 1; // Option + Cancel
    break;
  case nvtop_option_state_hidden:
  default:
    break;
  }

  update_selected_offset_with_window_size(&interface->process.option_window.selected_row,
                                          &interface->process.option_window.offset, rows, num_options);

  switch (interface->process.option_window.state) {
  case nvtop_option_state_kill:
    draw_kill_option(interface);
    break;
  case nvtop_option_state_sort_by:
    draw_sort_option(interface);
    break;
  case nvtop_option_state_hidden:
  default:
    break;
  }
}

static const char *option_selection_hidden[] = {
    "Setup", "Filter", "Sort", "Kill", "Quit", "Save Config",
};
static const char *option_selection_hidden_num[] = {
    "2", "4", "6", "9", "10", "12",
};

static const char *option_selection_sort[][2] = {
    {"Enter", "Sort"},
    {"ESC", "Cancel"},
    {"+", "Ascending"},
    {"-", "Descending"},
};

static const char *option_selection_kill[][2] = {
    {"Enter", "Send"},
    {"ESC", "Cancel"},
};

static const unsigned int option_selection_width = 8;

bool interface_edit_text(char *text, size_t capacity, struct text_entry_position *position, int key) {
  size_t length = strlen(text);
  if (position->cursor > length)
    position->cursor = length;
  switch (key) {
  case KEY_LEFT:
    if (position->cursor)
      --position->cursor;
    break;
  case KEY_RIGHT:
    if (position->cursor < length)
      ++position->cursor;
    break;
  case KEY_HOME:
  case 1: // Ctrl+A
    position->cursor = 0;
    break;
  case KEY_END:
  case 5: // Ctrl+E
    position->cursor = length;
    break;
  case 21: // Ctrl+U
    text[0] = '\0';
    *position = (struct text_entry_position){0};
    return true;
  case KEY_BACKSPACE:
  case 127:
  case 8:
    if (position->cursor) {
      --position->cursor;
      memmove(text + position->cursor, text + position->cursor + 1, length - position->cursor);
      return true;
    }
    break;
  case KEY_DC:
    if (position->cursor < length) {
      memmove(text + position->cursor, text + position->cursor + 1, length - position->cursor);
      return true;
    }
    break;
  default:
    if (key >= ' ' && key <= '~' && length + 1 < capacity) {
      memmove(text + position->cursor + 1, text + position->cursor, length - position->cursor + 1);
      text[position->cursor++] = (char)key;
      return true;
    }
    break;
  }
  return false;
}

void interface_draw_text_entry(WINDOW *window, const char *text, struct text_entry_position *position, int width) {
  if (width <= 0)
    return;
  size_t length = strlen(text);
  if (position->cursor > length)
    position->cursor = length;
  // Reserve a cell for the cursor after the last character. On resize or
  // deletion, pull the viewport back so it does not show unnecessary blanks.
  size_t last_offset = length + 1 > (size_t)width ? length + 1 - width : 0;
  if (position->offset > last_offset)
    position->offset = last_offset;
  if (position->cursor < position->offset)
    position->offset = position->cursor;
  if (position->cursor - position->offset >= (size_t)width)
    position->offset = position->cursor - width + 1;
  int row = getcury(window), col = getcurx(window);
  wattr_set(window, A_NORMAL, cyan_color, NULL);
  whline(window, ' ', width);
  waddnstr(window, text + position->offset, width);
  mvwchgat(window, row, col + position->cursor - position->offset, 1, A_STANDOUT, cyan_color, NULL);
  wstandend(window);
  wmove(window, row, col + width);
}

// Leave the final cell unused so a one-row window never wraps while drawing.
static void draw_bounded_shortcut(WINDOW *window, const char *key, const char *description) {
  char label[64];
  snprintf(label, sizeof(label), "%s: ", key);
  int available = getmaxx(window) - getcurx(window) - 1;
  if (available <= 0)
    return;
  waddnstr(window, label, available);
  available = getmaxx(window) - getcurx(window) - 1;
  if (available <= 0)
    return;
  wattr_set(window, A_NORMAL, cyan_color, NULL);
  snprintf(label, sizeof(label), "%-*s", option_selection_width, description);
  waddnstr(window, label, available);
  wstandend(window);
}

// Filter, Sort and Kill are meaningless without a process list on screen
static bool process_list_shown(const nvtop_interface_option *options) {
  return !options->hide_processes_list && process_field_displayed_count(options->process_fields_displayed) > 0;
}

static void draw_process_shortcuts(struct nvtop_interface *interface) {
  struct option_window *option_window = &interface->process.option_window;
  bool list_shown = process_list_shown(&interface->options);
  bool filter_shown = list_shown && interface->process.filter[0];
  if (option_window->state == option_window->previous_state && option_window->state != nvtop_option_state_filter &&
      list_shown == option_window->previous_list_shown && filter_shown == option_window->previous_filter_shown &&
      !nvtop_hostname_changed)
    return;
  nvtop_hostname_changed = false;
  WINDOW *win = interface->shortcut_window;
  enum nvtop_option_window_state current_state = interface->process.option_window.state;
  wmove(win, 0, 0);
  switch (current_state) {
  case nvtop_option_state_hidden:
    // A query kept while the process list is hidden applies again once it is shown.
    if (filter_shown) {
      // Put the active query first, so it remains visible on narrow terminals.
      int available = getmaxx(win) - 1;
      waddnstr(win, "Filter: ", available);
      int query_cols = available / 2 - getcurx(win) - 2;
      if (query_cols < 1)
        query_cols = available - getcurx(win);
      if (query_cols > 0) {
        size_t length = strlen(interface->process.filter);
        wattr_set(win, A_NORMAL, cyan_color, NULL);
        waddnstr(win, interface->process.filter, query_cols);
        if (length > (size_t)query_cols && query_cols >= 3) {
          int end_col = getcurx(win);
          mvwhline(win, 0, end_col - 3, '.', 3);
          wmove(win, 0, end_col);
        }
        wstandend(win);
      }
      available = getmaxx(win) - getcurx(win) - 1;
      if (available > 0)
        waddnstr(win, "  ", available);
    }
    for (size_t i = 0; i < ARRAY_SIZE(option_selection_hidden); ++i) {
      const char *num = option_selection_hidden_num[i];
      bool needs_process_list = strcmp(num, "4") == 0 || strcmp(num, "6") == 0 || strcmp(num, "9") == 0;
      if (needs_process_list && !list_shown)
        continue;
      // Imported processes cannot be signaled
      if (strcmp(num, "9") == 0 && interface->options.imported_processes)
        continue;

      char key[8];
      snprintf(key, sizeof(key), "F%s", num);
      draw_bounded_shortcut(win, key, option_selection_hidden[i]);
    }
    break;
  case nvtop_option_state_filter: {
    int available = getmaxx(win) - 1;
    waddnstr(win, "Filter: ", available);
    available -= getcurx(win);
    const char *hint = "  Enter: Apply  ESC: Clear";
    if (available < (int)strlen(hint) + 8)
      hint = available >= 21 ? "  Enter: Apply" : "";
    int field_width = available - strlen(hint);
    interface_draw_text_entry(win, interface->process.filter, &interface->process.filter_position, field_width);
    waddnstr(win, hint, getmaxx(win) - getcurx(win) - 1);
    break;
  }
  case nvtop_option_state_kill:
    for (size_t i = 0; i < ARRAY_SIZE(option_selection_kill); ++i) {
      draw_bounded_shortcut(win, option_selection_kill[i][0], option_selection_kill[i][1]);
    }
    break;
  case nvtop_option_state_sort_by:
    for (size_t i = 0; i < ARRAY_SIZE(option_selection_sort); ++i) {
      draw_bounded_shortcut(win, option_selection_sort[i][0], option_selection_sort[i][1]);
    }
    break;
  default:
    break;
  }
  wclrtoeol(win);
  draw_shortcut_bar_hostname(win);
  wnoutrefresh(win);
  option_window->previous_state = current_state;
  option_window->previous_list_shown = list_shown;
  option_window->previous_filter_shown = filter_shown;
}

static void draw_shortcuts(struct nvtop_interface *interface) {
  if (interface->setup_win.visible) {
    draw_setup_window_shortcuts(interface);
  } else {
    draw_process_shortcuts(interface);
  }
}

// Consecutive samples of the other memory kind before the memory graph switches.
#define MEMORY_PLOT_SWITCH_SAMPLES 3

void save_current_data_to_ring(struct list_head *devices, struct nvtop_interface *interface) {
  // Hidden charts draw no history, so do not collect any
  if (interface->options.hide_plots)
    return;
  struct gpu_info *device;
  unsigned dev_id = 0;

  list_for_each_entry(device, devices, list) {
    // A device read back from a snapshot but missing from the latest update
    if (device->imported && device->imported->missing) {
      dev_id++;
      continue;
    }
    struct gpuinfo_memory_display memory_info =
        gpuinfo_get_memory_display(device, interface->options.gpu_specific_opts[dev_id].show_system_memory);
    unsigned data_index = 0;
    for (enum plot_information info = plot_gpu_rate; info < plot_information_count; ++info) {
      if (plot_isset_draw_info(info, interface->options.gpu_specific_opts[dev_id].to_draw)) {
        // The ring buffer has no missing-sample representation. Zero is the best we can do
        // for unqueried GPU metrics during runtime suspend; headers and JSON retain N/A/null.
        unsigned data_val = 0;
        switch (info) {
        case plot_gpu_rate:
          if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, gpu_util_rate))
            data_val = device->dynamic_info.gpu_util_rate;
          break;
        case plot_gpu_mem_rate:
        {
          // A graph must not relabel historical GPU usage as system RAM (or
          // vice versa) when allocation accounting becomes unavailable. Only
          // switch, clearing the history, once the other kind has persisted:
          // until then, repeat the last value rather than plot a sample of a
          // different kind for a transient accounting failure.
          struct device_window *dev_win = &interface->devices_win[dev_id];
          // An empty graph shows whichever kind its first sample has, and the
          // user switching the displayed memory switches the graph at once, if
          // that changes what this device displays.
          bool system_option = interface->options.gpu_specific_opts[dev_id].show_system_memory;
          if (dev_win->memory_plot_system_option != system_option) {
            dev_win->memory_plot_system_option = system_option;
            if (dev_win->memory_plot_system_memory != memory_info.system_memory) {
              interface_ring_buffer_empty_select(&interface->saved_data_ring, dev_id, data_index);
              dev_win->memory_plot_system_memory = memory_info.system_memory;
              dev_win->memory_plot_switch_samples = 0;
            }
          }
          if (!interface_ring_buffer_data_stored(&interface->saved_data_ring, dev_id, data_index))
            dev_win->memory_plot_system_memory = memory_info.system_memory;
          if (dev_win->memory_plot_system_memory == memory_info.system_memory) {
            dev_win->memory_plot_switch_samples = 0;
          } else if (++dev_win->memory_plot_switch_samples >= MEMORY_PLOT_SWITCH_SAMPLES) {
            interface_ring_buffer_empty_select(&interface->saved_data_ring, dev_id, data_index);
            dev_win->memory_plot_system_memory = memory_info.system_memory;
            dev_win->memory_plot_switch_samples = 0;
          }
          if (dev_win->memory_plot_system_memory != memory_info.system_memory) {
            unsigned stored = interface_ring_buffer_data_stored(&interface->saved_data_ring, dev_id, data_index);
            if (stored)
              data_val = interface_ring_buffer_get(&interface->saved_data_ring, dev_id, data_index, stored - 1);
          } else if (memory_info.mem_util_rate_valid) {
            data_val = memory_info.mem_util_rate;
          }
          break;
        }
        case plot_encoder_rate:
          if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, encoder_rate))
            data_val = device->dynamic_info.encoder_rate;
          break;
        case plot_decoder_rate:
          if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, decoder_rate))
            data_val = device->dynamic_info.decoder_rate;
          break;
        case plot_gpu_temperature: {
          unsigned temp, threshold;
          if (gpu_temperature_to_show(device, interface->options.show_hotspot_temperature, &temp, &threshold))
            data_val = temp > 100 ? 100u : temp;
        } break;
        case plot_gpu_power_draw_rate:
          if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, power_draw)) {
            if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, power_draw_max) &&
                device->dynamic_info.power_draw_max > 0) {
              data_val = device->dynamic_info.power_draw * 100 / device->dynamic_info.power_draw_max;
              if (data_val > 100)
                data_val = 100u;
            } else {
              // Without a power limit (e.g. Apple Silicon) a percentage would always be
              // zero, so plot whole watts on the same 0..100 scale as temperature.
              data_val = device->dynamic_info.power_draw / 1000;
              if (data_val > 100)
                data_val = 100u;
            }
          } else {
            data_val = 0;
          }
          break;
        case plot_fan_speed:
          if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, fan_speed)) {
            data_val = device->dynamic_info.fan_speed;
          }
          break;
        case plot_gpu_clock_rate:
          if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, gpu_clock_speed) &&
              GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, gpu_clock_speed_max) &&
              device->dynamic_info.gpu_clock_speed_max > 0) {
            data_val = device->dynamic_info.gpu_clock_speed * 100 / device->dynamic_info.gpu_clock_speed_max;
            if (data_val > 100)
              data_val = 100u;
          }
          break;
        case plot_gpu_mem_clock_rate:
          if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, mem_clock_speed) &&
              GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, mem_clock_speed_max) &&
              device->dynamic_info.mem_clock_speed_max > 0) {
            data_val = device->dynamic_info.mem_clock_speed * 100 / device->dynamic_info.mem_clock_speed_max;
            if (data_val > 100)
              data_val = 100u;
          }
          break;
        case plot_effective_load_rate:
          if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, effective_load_rate)) {
            data_val = device->dynamic_info.effective_load_rate;
          }
          break;
        case plot_pcie_rx_rate:
          if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, pcie_rx))
            data_val = pcie_load_percent(device->dynamic_info.pcie_rx, &device->static_info);
          break;
        case plot_pcie_tx_rate:
          if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, pcie_tx))
            data_val = pcie_load_percent(device->dynamic_info.pcie_tx, &device->static_info);
          break;
        case plot_hvx_util_rate:
          if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, hvx_util_rate)) {
            data_val = device->dynamic_info.hvx_util_rate;
          }
          break;
        case plot_hmx_util_rate:
          if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, hmx_util_rate)) {
            data_val = device->dynamic_info.hmx_util_rate;
          }
          break;
        case plot_information_count:
          break;
        }
        interface_ring_buffer_push(&interface->saved_data_ring, dev_id, data_index, data_val);
        data_index++;
      }
    }

    dev_id++;
  }
}

// "GPU0 45%" and "GPU0 12.3GiB" for the usage and the device memory, the latest value appended to the label otherwise
static void legend_with_latest_value(char legend[PLOT_MAX_LEGEND_SIZE], enum plot_information info, const char *unit,
                                     unsigned dev_id, const struct gpu_info *device, bool system_memory,
                                     unsigned latest) {
  if (info == plot_gpu_rate) {
    snprintf(legend, PLOT_MAX_LEGEND_SIZE, "%s%u %u%%", unit, dev_id, latest);
  } else if (info == plot_gpu_mem_rate && !system_memory && device &&
             GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, used_memory)) {
    snprintf(legend, PLOT_MAX_LEGEND_SIZE, "%s%u %.1fGiB", unit, dev_id,
             device->dynamic_info.used_memory / (1024. * 1024. * 1024.));
  } else {
    size_t len = strlen(legend);
    snprintf(legend + len, PLOT_MAX_LEGEND_SIZE - len, " %u", latest);
  }
}

static unsigned populate_plot_data_from_ring_buffer(struct list_head *devices, const struct nvtop_interface *interface,
                                                    struct plot_window *plot_win, unsigned size_data_buff,
                                                    double data[size_data_buff],
                                                    char plot_legend[MAX_LINES_PER_PLOT][PLOT_MAX_LEGEND_SIZE]) {

  memset(data, 0, size_data_buff * sizeof(*data));
  unsigned total_to_draw = 0;
  for (unsigned i = 0; i < plot_win->num_devices_to_plot; ++i) {
    unsigned dev_id = plot_win->devices_ids[i];
    plot_info_to_draw to_draw = interface->options.gpu_specific_opts[dev_id].to_draw;
    total_to_draw += plot_count_draw_info(to_draw);
  }

  assert(total_to_draw > 0);
  unsigned max_data_to_copy = size_data_buff / total_to_draw;
  double (*data_split)[total_to_draw] = (double (*)[total_to_draw])data;

  unsigned in_processing = 0;
  for (unsigned i = 0; i < plot_win->num_devices_to_plot; ++i) {
    unsigned dev_id = plot_win->devices_ids[i];
    plot_info_to_draw to_draw = interface->options.gpu_specific_opts[dev_id].to_draw;
    struct gpu_info *device = get_device_by_id(devices, dev_id);
    // The chart title identifies the device when its header is hidden.
    const char *unit = interface->options.hide_device_headers ? "" : device ? DEVICE_UNIT_NAME(device) : "GPU";
    const char *memory_label = interface->devices_win[dev_id].memory_plot_system_memory ? "ram" : "mem";
    unsigned data_ring_index = 0;
    for (enum plot_information info = plot_gpu_rate; info < plot_information_count; ++info) {
      if (plot_isset_draw_info(info, to_draw)) {
        // Populate the legend
        switch (info) {
        case plot_gpu_rate:
          snprintf(plot_legend[in_processing], PLOT_MAX_LEGEND_SIZE, "%s%u %%", unit, dev_id);
          break;
        case plot_gpu_mem_rate:
          snprintf(plot_legend[in_processing], PLOT_MAX_LEGEND_SIZE, "%s%u %s%%", unit, dev_id, memory_label);
          break;
        case plot_encoder_rate:
          snprintf(plot_legend[in_processing], PLOT_MAX_LEGEND_SIZE, "%s%u encode%%", unit, dev_id);
          break;
        case plot_decoder_rate:
          snprintf(plot_legend[in_processing], PLOT_MAX_LEGEND_SIZE, "%s%u decode%%", unit, dev_id);
          break;
        case plot_gpu_temperature:
          snprintf(plot_legend[in_processing], PLOT_MAX_LEGEND_SIZE, "%s%u temp(c)", unit, dev_id);
          break;
        case plot_gpu_power_draw_rate:
          if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, power_draw_max) &&
              device->dynamic_info.power_draw_max > 0)
            snprintf(plot_legend[in_processing], PLOT_MAX_LEGEND_SIZE, "%s%u power%%", unit, dev_id);
          else
            snprintf(plot_legend[in_processing], PLOT_MAX_LEGEND_SIZE, "%s%u power(W)", unit, dev_id);
          break;
        case plot_fan_speed:
          snprintf(plot_legend[in_processing], PLOT_MAX_LEGEND_SIZE, "%s%u fan%%", unit, dev_id);
          break;
        case plot_gpu_clock_rate:
          snprintf(plot_legend[in_processing], PLOT_MAX_LEGEND_SIZE, "%s%u clock%%", unit, dev_id);
          break;
        case plot_gpu_mem_clock_rate:
          snprintf(plot_legend[in_processing], PLOT_MAX_LEGEND_SIZE, "%s%u mem clock%%", unit, dev_id);
          break;
        case plot_effective_load_rate:
          snprintf(plot_legend[in_processing], PLOT_MAX_LEGEND_SIZE, "%s%u eff. load%%", unit, dev_id);
          break;
        case plot_hvx_util_rate:
          snprintf(plot_legend[in_processing], PLOT_MAX_LEGEND_SIZE, "%s%u HVX%%", unit, dev_id);
          break;
        case plot_hmx_util_rate:
          snprintf(plot_legend[in_processing], PLOT_MAX_LEGEND_SIZE, "%s%u HMX%%", unit, dev_id);
          break;
        case plot_pcie_rx_rate:
          snprintf(plot_legend[in_processing], PLOT_MAX_LEGEND_SIZE, "%s%u PCIe RX%%", unit, dev_id);
          break;
        case plot_pcie_tx_rate:
          snprintf(plot_legend[in_processing], PLOT_MAX_LEGEND_SIZE, "%s%u PCIe TX%%", unit, dev_id);
          break;
        case plot_information_count:
          break;
        }
        // Copy the data
        unsigned data_in_ring = interface_ring_buffer_data_stored(&interface->saved_data_ring, dev_id, data_ring_index);
        if (interface->options.plot_legend_values && data_in_ring > 0)
          legend_with_latest_value(plot_legend[in_processing], info, unit, dev_id, device,
                                   interface->devices_win[dev_id].memory_plot_system_memory,
                                   interface_ring_buffer_get(&interface->saved_data_ring, dev_id, data_ring_index,
                                                             data_in_ring - 1));
        if (interface->options.plot_left_to_right) {
          for (unsigned j = 0; j < data_in_ring && j < max_data_to_copy; ++j) {
            data_split[j][in_processing] =
                interface_ring_buffer_get(&interface->saved_data_ring, dev_id, data_ring_index, data_in_ring - j - 1);
          }
        } else {
          for (unsigned j = 0; j < data_in_ring && j < max_data_to_copy; ++j) {
            data_split[max_data_to_copy - j - 1][in_processing] =
                interface_ring_buffer_get(&interface->saved_data_ring, dev_id, data_ring_index, data_in_ring - j - 1);
          }
        }
        data_ring_index++;
        in_processing++;
      }
    }
  }
  return total_to_draw;
}

static void draw_plots(struct list_head *devices, struct nvtop_interface *interface) {
  for (unsigned plot_id = 0; plot_id < interface->num_plots; ++plot_id) {
    werase(interface->plots[plot_id].plot_window);

    char plot_legend[MAX_LINES_PER_PLOT][PLOT_MAX_LEGEND_SIZE];

    unsigned num_lines = populate_plot_data_from_ring_buffer(devices, interface, &interface->plots[plot_id],
                                                             interface->plots[plot_id].num_data,
                                                             interface->plots[plot_id].data, plot_legend);

    nvtop_line_plot(interface->plots[plot_id].plot_window, interface->plots[plot_id].num_data / num_lines,
                    interface->plots[plot_id].data, num_lines, interface->options.plot_style,
                    interface->options.plot_left_to_right, &interface->plots[plot_id].braille, plot_legend);

    wnoutrefresh(interface->plots[plot_id].plot_window);
  }
}

void draw_gpu_info_ncurses(unsigned devices_count, struct list_head *devices, struct nvtop_interface *interface) {

  update_extra_info_rows(devices, interface);
  draw_devices(devices, interface);
  if (!interface->setup_win.visible) {
    draw_plots(devices, interface);
    draw_processes(devices, interface);
  } else {
    draw_setup_window(devices_count, devices, interface);
  }
  draw_shortcuts(interface);
  doupdate();
}

void update_window_size_to_terminal_size(struct nvtop_interface *inter) {
  endwin();
  erase();
  refresh();
  refresh();
  // Setup changes need the current extra header rows before rebuilding. Let
  // the next draw combine that pending layout with the new terminal size.
  if (inter->relayout_pending)
    return;
  delete_all_windows(inter);
  initialize_all_windows(inter);
}

bool is_escape_for_quit(struct nvtop_interface *interface) {
  if (interface->process.option_window.state == nvtop_option_state_hidden && !interface->setup_win.visible)
    return true;
  else
    return false;
}

bool interface_escape_clears_filter(const struct nvtop_interface *interface) {
  return interface->process.option_window.state == nvtop_option_state_hidden && !interface->setup_win.visible &&
         interface->process.filter[0] && process_list_shown(&interface->options);
}

static void option_do_kill(struct nvtop_interface *interface) {
  if (interface->process.option_window.selected_row == 0)
    return;
  pid_t pid = interface->process.selected_pid;
  int sig = signalValues[interface->process.option_window.selected_row];
  // An imported PID belongs to another system: never signal a local process
  if (pid > 0 && !interface->options.imported_processes) {
    kill(pid, sig);
  }
}

static void option_change_sort(struct nvtop_interface *interface) {
  if (interface->process.option_window.selected_row == 0)
    return;
  unsigned index = 0;
  for (enum process_field i = process_pid; i < process_field_count; ++i) {
    if (process_is_field_displayed(i, interface->options.process_fields_displayed)) {
      if (index == interface->process.option_window.selected_row - 1) {
        interface_set_process_sort(&interface->options, i);
        return;
      }
      index++;
    }
  }
}

// While the filter is being typed every key edits the query, only the process list selection keeps moving
static void handle_process_filter_keypress(int keyId, struct nvtop_interface *interface) {
  struct process_window *process = &interface->process;
  switch (keyId) {
  case 27: // ESC
    process->filter[0] = '\0';
    process->filter_position = (struct text_entry_position){0};
    process->option_window.state = nvtop_option_state_hidden;
    break;
  case '\n':
  case KEY_ENTER:
    process->option_window.state = nvtop_option_state_hidden;
    break;
  case KEY_UP:
    if (process->selected_row != 0)
      process->selected_row--;
    break;
  case KEY_DOWN:
    process->selected_row++;
    break;
  default:
    interface_edit_text(process->filter, sizeof(process->filter), &process->filter_position, keyId);
    break;
  }
}

bool interface_is_typing_filter(const struct nvtop_interface *interface) {
  return !interface->setup_win.visible && interface->process.option_window.state == nvtop_option_state_filter;
}

bool interface_is_typing_text(const struct nvtop_interface *interface) {
  return interface_is_typing_filter(interface) ||
         (interface->setup_win.visible && interface->setup_win.editing_text);
}

void interface_key(int keyId, struct nvtop_interface *interface) {
  if (interface->setup_win.visible) {
    handle_setup_win_keypress(keyId, interface);
    return;
  }
  if (interface->process.option_window.state == nvtop_option_state_filter) {
    handle_process_filter_keypress(keyId, interface);
    return;
  }
  switch (keyId) {
  case KEY_F(4):
  case '/':
    if (process_list_shown(&interface->options) && interface->process.option_window.state == nvtop_option_state_hidden) {
      interface->process.option_window.state = nvtop_option_state_filter;
      interface->process.filter_position.cursor = strlen(interface->process.filter);
    }
    break;
  case KEY_F(2):
    if (interface->process.option_window.state == nvtop_option_state_hidden && !interface->setup_win.visible) {
      show_setup_window(interface);
    }
    break;
  case KEY_F(12):
    save_interface_options_to_config_file(interface->total_dev_count, &interface->options);
    break;
  case KEY_F(9):
    // Nothing to kill on the row of an SR-IOV VF, nor among imported processes
    if (!interface->options.imported_processes &&
        process_field_displayed_count(interface->options.process_fields_displayed) > 0 &&
        interface->process.option_window.state == nvtop_option_state_hidden && interface->process.selected_pid > 0) {
      interface->process.option_window.state = nvtop_option_state_kill;
      interface->process.option_window.selected_row = 0;
      interface->process.option_window.last_key_was_number = false;
      interface->process.option_window.input_number = 0;
    }
    break;
  case KEY_F(6):
    if (process_field_displayed_count(interface->options.process_fields_displayed) > 0 &&
        interface->process.option_window.state == nvtop_option_state_hidden) {
      interface->process.option_window.state = nvtop_option_state_sort_by;
      interface->process.option_window.selected_row = 0;
    }
    break;
  case 'l':
  case KEY_RIGHT:
    if (interface->process.option_window.state == nvtop_option_state_hidden)
      interface->process.offset_column += 4;
    break;
  case 'h':
  case KEY_LEFT:
    if (interface->process.option_window.state == nvtop_option_state_hidden && interface->process.offset_column >= 4)
      interface->process.offset_column -= 4;
    break;
  case 'k':
  case KEY_UP:
    switch (interface->process.option_window.state) {
    case nvtop_option_state_kill:
    case nvtop_option_state_sort_by:
      if (interface->process.option_window.selected_row != 0)
        interface->process.option_window.selected_row--;
      break;
    case nvtop_option_state_hidden:
      if (interface->process.selected_row != 0)
        interface->process.selected_row--;
      break;
    default:
      break;
    }
    break;
  case 'j':
  case KEY_DOWN:
    switch (interface->process.option_window.state) {
    case nvtop_option_state_kill:
    case nvtop_option_state_sort_by:
      interface->process.option_window.selected_row++;
      break;
    case nvtop_option_state_hidden:
      interface->process.selected_row++;
      break;
    default:
      break;
    }
    break;
  case '+':
    interface->options.sort_descending_order = false;
    break;
  case '-':
    interface->options.sort_descending_order = true;
    break;
  case '\n':
  case KEY_ENTER:
    switch (interface->process.option_window.state) {
    case nvtop_option_state_kill:
      option_do_kill(interface);
      interface->process.option_window.state = nvtop_option_state_hidden;
      break;
    case nvtop_option_state_sort_by:
      option_change_sort(interface);
      interface->process.option_window.state = nvtop_option_state_hidden;
      break;
    case nvtop_option_state_hidden:
    default:
      break;
    }
    break;
  case 27:
    if (interface->process.option_window.state == nvtop_option_state_hidden) {
      interface->process.filter[0] = '\0';
      interface->process.filter_position = (struct text_entry_position){0};
    }
    interface->process.option_window.state = nvtop_option_state_hidden;
    break;
  case KEY_F(5):
  case 12: // Ctrl+L
    update_window_size_to_terminal_size(interface);
    break;
  case '0':
  case '1':
  case '2':
  case '3':
  case '4':
  case '5':
  case '6':
  case '7':
  case '8':
  case '9':
    if (interface->process.option_window.state == nvtop_option_state_kill) {
      unsigned int val = keyId - '0';
      if (interface->process.option_window.last_key_was_number) {
        unsigned int new_val = interface->process.option_window.input_number * 10 + val;
        if (new_val <= nvtop_num_signals) {
          interface->process.option_window.input_number = new_val;
          interface->process.option_window.selected_row = new_val;
        } else {
          interface->process.option_window.input_number = val;
          interface->process.option_window.selected_row = val;
        }
      } else {
        interface->process.option_window.input_number = val;
        interface->process.option_window.selected_row = val;
      }
    }
    break;
  default:
    break;
  }
  interface->process.option_window.last_key_was_number = (keyId >= '0' && keyId <= '9');
}

bool interface_freeze_processes(struct nvtop_interface *interface) {
  return interface->process.option_window.state == nvtop_option_state_kill;
}

extern inline void set_attribute_between(WINDOW *win, int startY, int startX, int endX, attr_t attr, short pair);

int interface_update_interval(const struct nvtop_interface *interface) { return interface->options.update_interval; }

unsigned interface_largest_gpu_name(struct list_head *devices) {
  struct gpu_info *gpuinfo;
  unsigned max_size = 4;
  list_for_each_entry(gpuinfo, devices, list) {
    if (GPUINFO_STATIC_FIELD_VALID(&gpuinfo->static_info, device_name)) {
      unsigned name_len = strlen(gpuinfo->static_info.device_name);
      max_size = name_len > max_size ? name_len : max_size;
    }
  }
  return max_size;
}

void interface_check_monitored_gpu_change(struct nvtop_interface **interface, unsigned allDevCount,
                                          unsigned *num_monitored_gpus, struct list_head *monitoredGpus,
                                          struct list_head *nonMonitoredGpus) {
  if (!(*interface)->setup_win.visible && (*interface)->options.has_monitored_set_changed) {
    nvtop_interface_option options_copy = (*interface)->options;
    options_copy.has_monitored_set_changed = false;
    memset(&(*interface)->options, 0, sizeof(options_copy));
    // Reset NVLink probe cache when monitored device set changes — the user
    // may have switched from an NVLink GPU to a non-NVLink one (or vice versa).
    // The cache will be repopulated on the next refresh cycle.
    any_device_has_nvlink = false;
    any_device_has_nvlink_active = false;
    // Reset fan field to default width — it may have been compacted to 8 for
    // NVLink-active layout. Without this, initialize_curses() below would
    // allocate fan_speed windows at stale width 8.
    sizeof_device_field[device_fan_speed] = 11;
    *num_monitored_gpus =
        interface_check_and_fix_monitored_gpus(allDevCount, monitoredGpus, nonMonitoredGpus, &options_copy);
    // Probe the newly monitored devices before the windows are allocated: the main loop
    // probes before this call, on the previous monitored set, so a device brought back
    // would only be accounted for after the layout was built without it.
    // Reset the probes first so they get probed fresh, so that the any_device_has_*
    // flags are correct when initialize_curses() calls initialize_all_windows() for
    // layout decisions: the ECC and memory temperature probes only ever set their flag,
    // which would keep room reserved for a device that is no longer monitored.
    any_device_has_ecc = false;
    any_device_has_mem_temp = false;
    {
      struct gpu_info *g;
      list_for_each_entry(g, monitoredGpus, list) nvtop_reset_nvlink_cache(g);
    }
    nvtop_probe_nvlink_list(monitoredGpus);
    nvtop_probe_ecc_list(monitoredGpus);
    nvtop_probe_mem_temp_list(monitoredGpus);
    // The applied process filter is not an option: carry it into the new interface.
    char filter[sizeof((*interface)->process.filter)];
    memcpy(filter, (*interface)->process.filter, sizeof(filter));
    struct text_entry_position filter_position = (*interface)->process.filter_position;
    clean_ncurses(*interface);
    *interface =
        initialize_curses(allDevCount, *num_monitored_gpus, interface_largest_gpu_name(monitoredGpus), options_copy);
    memcpy((*interface)->process.filter, filter, sizeof(filter));
    (*interface)->process.filter_position = filter_position;
    timeout(interface_update_interval(*interface));
  }
}

static char dontShowAgain[] = "<Don't Show Again>";
static char okay[] = "<Ok>";
static char interactKeys[] = "Press Enter to select, arrows \">\" and \"<\" to switch options";

static unsigned message_lines(unsigned message_size, unsigned cols) { return (message_size + cols - 1) / cols; }

bool show_information_messages(unsigned num_messages, const char **messages) {
  if (!num_messages)
    return false;
  bool exit = false;
  bool dontShowAgainOption = false;

  while (!exit) {
    initscr();
    clear();
    refresh();
    static const unsigned char default_plot_colors[MAX_LINES_PER_PLOT] = {1, 3, 2, 4};
    initialize_colors(default_plot_colors);
    cbreak();
    noecho();
    keypad(stdscr, TRUE);
    curs_set(0);
    int rows, cols;
    getmaxyx(stdscr, rows, cols);
    unsigned messages_lines = num_messages / 2;
    for (unsigned i = 0; i < num_messages; ++i) {
      messages_lines += message_lines(strlen(messages[i]), cols) + 1;
    }
    int row = (rows - messages_lines + 1) / 2;
    for (unsigned i = 0; i < num_messages; ++i) {
      int col = (cols - strlen(messages[i]) - 1) / 2;
      col = col < 0 ? 0 : col;
      mvprintw(row, col, "%s", messages[i]);
      row += message_lines(strlen(messages[i]), cols) + 1;
    }
    size_t sizeQuitOptions = sizeof(dontShowAgain) + sizeof(okay);
    int quitOptionsRow = row;
    int quitOptionsCol = (cols - sizeQuitOptions) / 2;
    quitOptionsCol = quitOptionsCol < 0 ? 0 : quitOptionsCol;
    mvprintw(quitOptionsRow, quitOptionsCol, "%s %s", dontShowAgain, okay);
    refresh();
    if (dontShowAgainOption) {
      mvchgat(quitOptionsRow, quitOptionsCol, sizeof(dontShowAgain) - 1, 0, green_color, NULL);
      mvchgat(quitOptionsRow, quitOptionsCol + sizeof(dontShowAgain), sizeof(okay) - 1, 0, 0, NULL);
    } else {
      mvchgat(quitOptionsRow, quitOptionsCol, sizeof(dontShowAgain) - 1, 0, 0, NULL);
      mvchgat(quitOptionsRow, quitOptionsCol + sizeof(dontShowAgain), sizeof(okay) - 1, 0, green_color, NULL);
    }
    int interactKeyCol = (cols - sizeof(interactKeys) - 1) / 2;
    interactKeyCol = interactKeyCol < 0 ? 0 : interactKeyCol;
    mvprintw(quitOptionsRow + 1, interactKeyCol, "%s", interactKeys);

    int input_char = getch();
    switch (input_char) {
    case 27: // ESC
    case 'q':
    case KEY_ENTER:
    case '\n':
      exit = true;
      break;
    case KEY_RIGHT:
      dontShowAgainOption = false;
      break;
    case KEY_LEFT:
      dontShowAgainOption = true;
      break;
    default:
      break;
    }
    endwin();
  }
  return dontShowAgainOption;
}

// The kind of processing unit of a device, also for one read back from a snapshot
static enum gpu_processing_unit snapshot_processing_unit(const struct gpu_info *device) {
  if (device->imported)
    return device->imported->processing_unit;
  return device->vendor ? device->vendor->processing_unit : gpu_processing_unit_gpu;
}

/*
 * The extracted temperatures are in degrees Celsius: convert them to the unit
 * the user asked for.
 */
static unsigned snapshot_temperature(unsigned int celsius, bool use_fahrenheit) {
  return use_fahrenheit ? celsius_to_fahrenheit(celsius) : celsius;
}

/*
 * Number of bytes of the well formed UTF-8 sequence at the start of string, or
 * 0 when the bytes there are not one.
 *
 * The bytes are decoded the way RFC 3629 describes them, and the result is then
 * checked to be a Unicode scalar value: an overlong encoding (the same
 * character written with more bytes than needed), a UTF-16 surrogate half or a
 * value above U+10FFFF is rejected. JSON requires well formed UTF-8 and strict
 * readers (CPython, Go, JavaScript) reject those, so being strict here is what
 * keeps the snapshot parseable.
 */
static size_t utf8_sequence_length(const unsigned char *string) {
  const unsigned char first = string[0];

  if (first < 0x80)
    return 1; // ASCII

  // The number of leading one bits gives the length, and with it the smallest
  // character that length may encode: 2 bytes start at U+0080 (0x80), 3 bytes
  // at U+0800, 4 bytes at U+10000. Anything below that would be overlong.
  size_t length;
  unsigned int smallest;
  if ((first & 0xE0) == 0xC0) {
    length = 2; // 110xxxxx
    smallest = 0x80;
  } else if ((first & 0xF0) == 0xE0) {
    length = 3; // 1110xxxx
    smallest = 0x800;
  } else if ((first & 0xF8) == 0xF0) {
    length = 4; // 11110xxx
    smallest = 0x10000;
  } else {
    // 0xxxxxxx and 10xxxxxx are handled above, the remaining lead bytes
    // (0xF8 to 0xFF, 11111xxx) do not occur in UTF-8
    return 0;
  }

  // Gather the six payload bits carried by each continuation byte, the lead
  // byte contributing the 7, 5, 4 or 3 bits that are left after its prefix
  unsigned int codepoint = first & (0x7F >> length);
  for (size_t i = 1; i < length; ++i) {
    const unsigned char continuation = string[i];
    if ((continuation & 0xC0) != 0x80)
      return 0; // Not a 10xxxxxx byte, or the end of the string
    codepoint = (codepoint << 6) | (continuation & 0x3F);
  }

  if (codepoint < smallest)
    return 0; // Overlong encoding
  if (codepoint > 0x10FFFF)
    return 0; // Outside the Unicode codespace
  if (codepoint >= 0xD800 && codepoint <= 0xDFFF)
    return 0; // UTF-16 surrogate half, not a character
  return length;
}

/*
 * A process command line comes from /proc and can contain any byte. JSON
 * strings can contain neither raw control characters nor invalid UTF-8:
 * escape the former and replace the bytes that are not part of a valid
 * sequence, so the document stays parseable by strict readers.
 */
static void print_json_string(FILE *output, const char *string) {
  const unsigned char *cursor = (const unsigned char *)string;
  fputc('"', output);
  while (*cursor) {
    switch (*cursor) {
    case '"':
      fputs("\\\"", output);
      ++cursor;
      continue;
    case '\\':
      fputs("\\\\", output);
      ++cursor;
      continue;
    case '\b':
      fputs("\\b", output);
      ++cursor;
      continue;
    case '\f':
      fputs("\\f", output);
      ++cursor;
      continue;
    case '\n':
      fputs("\\n", output);
      ++cursor;
      continue;
    case '\r':
      fputs("\\r", output);
      ++cursor;
      continue;
    case '\t':
      fputs("\\t", output);
      ++cursor;
      continue;
    default:
      break;
    }
    if (*cursor < 0x20 || *cursor == 0x7F) {
      fprintf(output, "\\u%04x", *cursor);
      ++cursor;
      continue;
    }
    size_t length = utf8_sequence_length(cursor);
    if (length == 0) {
      fputs("\\ufffd", output);
      ++cursor;
      continue;
    }
    fwrite(cursor, 1, length, output);
    cursor += length;
  }
  fputc('"', output);
}

void print_snapshot(FILE *output, struct list_head *devices, bool use_fahrenheit_option, bool hide_processes_option,
                    const nvtop_interface_option *process_filter_options) {
  struct gpu_info *device;

  fprintf(output, "{\n \"nvtop_snapshot_format_version\": %d,\n \"devices\": [\n", NVTOP_SNAPSHOT_FORMAT_VERSION);
  list_for_each_entry(device, devices, list) {
    const char *indent_level_two = "  ";
    const char *indent_level_four = "   ";
    const char *indent_level_six = "     ";
    const char *indent_level_eight = "       ";

    const char *device_name_field = "device_name";
    const char *device_architecture_field = "device_architecture";
    const char *gpu_clock_field = "gpu_clock";
    const char *mem_clock_field = "mem_clock";
    const char *temp_field = "temp";
    const char *fan_field = "fan_speed";
    const char *power_field = "power_draw";
    const char *gpu_util_field = "gpu_util";
    const char *mem_util_field = "mem_util";
    const char *mem_total_field = "mem_total";
    const char *mem_used_field = "mem_used";
    const char *mem_free_field = "mem_free";
#if defined(__APPLE__)
    const char *apple_slot_field = "apple_slot";
    const char *mpx_die_index_field = "mpx_die_index";
#endif

    fprintf(output, "%s{\n", indent_level_two);

    // Device Name
    fprintf(output, "%s\"%s\": ", indent_level_four, device_name_field);
    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, device_name)) {
      print_json_string(output, device->static_info.device_name);
      fprintf(output, ",\n");
    } else {
      fprintf(output, "null,\n");
    }

    // Device Architecture
    fprintf(output, "%s\"%s\": ", indent_level_four, device_architecture_field);
    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, device_architecture)) {
      print_json_string(output, device->static_info.device_architecture);
      fprintf(output, ",\n");
    } else {
      fprintf(output, "null,\n");
    }

    // The vendor, as the backend calls it, and the kind of processing unit of its devices
    const char *vendor_name = gpuinfo_vendor_name(device);
    fprintf(output, "%s\"vendor\": ", indent_level_four);
    if (vendor_name)
      print_json_string(output, vendor_name);
    else
      fprintf(output, "null");
    fprintf(output, ",\n%s\"processing_unit\": \"%s\",\n", indent_level_four,
            processing_unit_name(snapshot_processing_unit(device)));

    // Memory Type
    fprintf(output, "%s\"memory_type\": ", indent_level_four);
    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, memory_type)) {
      print_json_string(output, device->static_info.memory_type);
      fprintf(output, ",\n");
    } else {
      fprintf(output, "null,\n");
    }

    // PCI address, unset for devices that are not on a PCI bus
    if (device->pdev[0] != '\0')
      fprintf(output, "%s\"pci\": \"%s\",\n", indent_level_four, device->pdev);
    else
      fprintf(output, "%s\"pci\": null,\n", indent_level_four);
    // The SR-IOV functions of a PF with VFs, only on such devices so the output
    // is unchanged otherwise. Function 0 is the PF's own work, function N is VF N.
    if (device->sriov_function_count) {
      fprintf(output, "%s\"sriov_functions\": [\n", indent_level_four);
      for (unsigned fn = 0; fn < device->sriov_function_count; ++fn) {
        const struct gpu_sriov_function *function = &device->sriov_functions[fn];
        fprintf(output, "%s{\"function\": %u, \"kind\": \"%s\", \"pci\": ", indent_level_six, fn, fn ? "vf" : "pf");
        if (function->pdev[0])
          print_json_string(output, function->pdev);
        else
          fprintf(output, "null");
        fprintf(output, ", \"driver\": ");
        if (function->driver[0])
          print_json_string(output, function->driver);
        else
          fprintf(output, "null");
        if (function->gpu_util_valid)
          fprintf(output, ", \"%s\": \"%u%%\"", gpu_util_field, function->gpu_util_rate);
        else
          fprintf(output, ", \"%s\": null", gpu_util_field);
        if (device->static_info.encode_decode_shared) {
          if (function->decoder_valid)
            fprintf(output, ", \"encode_decode\": \"%u%%\"", function->decoder_rate);
          else
            fprintf(output, ", \"encode_decode\": null");
        } else {
          if (function->encoder_valid)
            fprintf(output, ", \"encode\": \"%u%%\"", function->encoder_rate);
          else
            fprintf(output, ", \"encode\": null");
          if (function->decoder_valid)
            fprintf(output, ", \"decode\": \"%u%%\"", function->decoder_rate);
          else
            fprintf(output, ", \"decode\": null");
        }
        if (function->total_memory_valid)
          fprintf(output, ", \"%s\": \"%llu\"", mem_total_field, function->total_memory);
        else
          fprintf(output, ", \"%s\": null", mem_total_field);
        if (function->memory_valid)
          fprintf(output, ", \"%s\": \"%llu\"}", mem_used_field, function->used_memory);
        else
          fprintf(output, ", \"%s\": null}", mem_used_field);
        fprintf(output, fn + 1 < device->sriov_function_count ? ",\n" : "\n");
      }
      fprintf(output, "%s],\n", indent_level_four);
    }

    fprintf(output, "%s\"integrated_graphics\": %s,\n", indent_level_four,
            device->static_info.integrated_graphics ? "true" : "false");
    fprintf(output, "%s\"encode_decode_shared\": %s,\n", indent_level_four,
            device->static_info.encode_decode_shared ? "true" : "false");
    fprintf(output, "%s\"memory_shared_with_host\": %s,\n", indent_level_four,
            device->static_info.memory_shared_with_host ? "true" : "false");
    fprintf(output, "%s\"mem_temp_sensor\": %s,\n", indent_level_four,
            device->static_info.mem_temp_sensor ? "true" : "false");

    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, max_pcie_gen))
      fprintf(output, "%s\"max_pcie_gen\": %u,\n", indent_level_four, device->static_info.max_pcie_gen);
    else
      fprintf(output, "%s\"max_pcie_gen\": null,\n", indent_level_four);

    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, max_pcie_link_width))
      fprintf(output, "%s\"max_pcie_link_width\": %u,\n", indent_level_four, device->static_info.max_pcie_link_width);
    else
      fprintf(output, "%s\"max_pcie_link_width\": null,\n", indent_level_four);

    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, n_shared_cores))
      fprintf(output, "%s\"n_shared_cores\": %u,\n", indent_level_four, device->static_info.n_shared_cores);
    else
      fprintf(output, "%s\"n_shared_cores\": null,\n", indent_level_four);

    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, l2cache_size))
      fprintf(output, "%s\"l2cache_size\": %u,\n", indent_level_four, device->static_info.l2cache_size);
    else
      fprintf(output, "%s\"l2cache_size\": null,\n", indent_level_four);

    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, n_exec_engines))
      fprintf(output, "%s\"n_exec_engines\": %u,\n", indent_level_four, device->static_info.n_exec_engines);
    else
      fprintf(output, "%s\"n_exec_engines\": null,\n", indent_level_four);

    // GPU Clock Speed
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, gpu_clock_speed))
      fprintf(output, "%s\"%s\": \"%uMHz\",\n", indent_level_four, gpu_clock_field,
              device->dynamic_info.gpu_clock_speed);
    else
      fprintf(output, "%s\"%s\": null,\n", indent_level_four, gpu_clock_field);

    // Maximum GPU Clock Speed
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, gpu_clock_speed_max))
      fprintf(output, "%s\"gpu_clock_max\": \"%uMHz\",\n", indent_level_four, device->dynamic_info.gpu_clock_speed_max);
    else
      fprintf(output, "%s\"gpu_clock_max\": null,\n", indent_level_four);

    // MEM Clock Speed
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, mem_clock_speed))
      fprintf(output, "%s\"%s\": \"%uMHz\",\n", indent_level_four, mem_clock_field,
              device->dynamic_info.mem_clock_speed);
    else
      fprintf(output, "%s\"%s\": null,\n", indent_level_four, mem_clock_field);

    // Maximum MEM Clock Speed
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, mem_clock_speed_max))
      fprintf(output, "%s\"mem_clock_max\": \"%uMHz\",\n", indent_level_four, device->dynamic_info.mem_clock_speed_max);
    else
      fprintf(output, "%s\"mem_clock_max\": null,\n", indent_level_four);

    // Vendor specific clock domains, keyed by the name the vendor gives them
    unsigned extra_clock_count =
        GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, extra_clocks) ? device->dynamic_info.extra_clock_count : 0;
    for (unsigned i = 0; i < extra_clock_count; ++i) {
      const struct gpuinfo_extra_clock *clock = &device->dynamic_info.extra_clocks[i];
      // The name comes from the vendor: escape it like any other string
      char clock_key[EXTRA_CLOCK_NAME_LEN + sizeof("_clock")];
      snprintf(clock_key, sizeof(clock_key), "%s_clock", clock->name);
      fprintf(output, "%s", indent_level_four);
      print_json_string(output, clock_key);
      fprintf(output, ": \"%uMHz\",\n", clock->speed);
    }
    // The names of the domains only shown on request (-X), only when there are
    // some, so the output is unchanged otherwise
    bool first_secondary_clock = true;
    for (unsigned i = 0; i < extra_clock_count; ++i) {
      const struct gpuinfo_extra_clock *clock = &device->dynamic_info.extra_clocks[i];
      if (!clock->secondary)
        continue;
      fprintf(output, first_secondary_clock ? "%s\"secondary_clocks\": [" : ", ", indent_level_four);
      print_json_string(output, clock->name);
      first_secondary_clock = false;
    }
    if (!first_secondary_clock)
      fprintf(output, "],\n");

    // GPU Temperature
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, gpu_temp)) {
      fprintf(output, "%s\"%s\": \"%u%s\",\n", indent_level_four, temp_field,
              snapshot_temperature(device->dynamic_info.gpu_temp, use_fahrenheit_option),
              use_fahrenheit_option ? "F" : "C");
    } else {
      fprintf(output, "%s\"%s\": null,\n", indent_level_four, temp_field);
    }

    // Slowdown and shutdown thresholds
    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, temperature_slowdown_threshold))
      fprintf(output, "%s\"temp_slowdown_threshold\": \"%u%s\",\n", indent_level_four,
              snapshot_temperature(device->static_info.temperature_slowdown_threshold, use_fahrenheit_option),
              use_fahrenheit_option ? "F" : "C");
    else
      fprintf(output, "%s\"temp_slowdown_threshold\": null,\n", indent_level_four);

    // Hotspot (hottest point of the die) temperature and its slowdown threshold
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, gpu_hotspot_temp))
      fprintf(output, "%s\"hotspot_temp\": \"%u%s\",\n", indent_level_four,
              snapshot_temperature(device->dynamic_info.gpu_hotspot_temp, use_fahrenheit_option),
              use_fahrenheit_option ? "F" : "C");
    else
      fprintf(output, "%s\"hotspot_temp\": null,\n", indent_level_four);

    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, temperature_hotspot_slowdown_threshold))
      fprintf(output, "%s\"temp_hotspot_slowdown_threshold\": \"%u%s\",\n", indent_level_four,
              snapshot_temperature(device->static_info.temperature_hotspot_slowdown_threshold, use_fahrenheit_option),
              use_fahrenheit_option ? "F" : "C");
    else
      fprintf(output, "%s\"temp_hotspot_slowdown_threshold\": null,\n", indent_level_four);

    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, temperature_shutdown_threshold))
      fprintf(output, "%s\"temp_shutdown_threshold\": \"%u%s\",\n", indent_level_four,
              snapshot_temperature(device->static_info.temperature_shutdown_threshold, use_fahrenheit_option),
              use_fahrenheit_option ? "F" : "C");
    else
      fprintf(output, "%s\"temp_shutdown_threshold\": null,\n", indent_level_four);

    // Device memory temperature and its max operating threshold
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, mem_temp))
      fprintf(output, "%s\"mem_temp\": \"%u%s\",\n", indent_level_four,
              snapshot_temperature(device->dynamic_info.mem_temp, use_fahrenheit_option),
              use_fahrenheit_option ? "F" : "C");
    else
      fprintf(output, "%s\"mem_temp\": null,\n", indent_level_four);

    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, temperature_mem_max_threshold))
      fprintf(output, "%s\"temp_mem_max_threshold\": \"%u%s\",\n", indent_level_four,
              snapshot_temperature(device->static_info.temperature_mem_max_threshold, use_fahrenheit_option),
              use_fahrenheit_option ? "F" : "C");
    else
      fprintf(output, "%s\"temp_mem_max_threshold\": null,\n", indent_level_four);

    // Fan speed
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, fan_speed))
      fprintf(output, "%s\"%s\": \"%u%%\",\n", indent_level_four, fan_field,
              device->dynamic_info.fan_speed > 100 ? 100 : device->dynamic_info.fan_speed);
    else if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, fan_rpm))
      fprintf(output, "%s\"%s\": \"%uRPM\",\n", indent_level_four, fan_field,
              device->dynamic_info.fan_rpm > 9999 ? 9999 : device->dynamic_info.fan_rpm);
    else if (device->static_info.integrated_graphics)
      fprintf(output, "%s\"%s\": \"System Fan\",\n", indent_level_four, fan_field);
    else
      fprintf(output, "%s\"%s\": null,\n", indent_level_four, fan_field);

    // Fan RPM, on top of the percentage above
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, fan_rpm))
      fprintf(output, "%s\"fan_rpm\": \"%uRPM\",\n", indent_level_four, device->dynamic_info.fan_rpm);
    else
      fprintf(output, "%s\"fan_rpm\": null,\n", indent_level_four);

    // Power draw, in milliwatts as the backends report it
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, power_draw))
      fprintf(output, "%s\"%s\": \"%umW\",\n", indent_level_four, power_field, device->dynamic_info.power_draw);
    else
      fprintf(output, "%s\"%s\": null,\n", indent_level_four, power_field);

    // Maximum power draw
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, power_draw_max))
      fprintf(output, "%s\"power_draw_max\": \"%umW\",\n", indent_level_four, device->dynamic_info.power_draw_max);
    else
      fprintf(output, "%s\"power_draw_max\": null,\n", indent_level_four);

    // During runtime suspend, the readings that would wake the device up are null
    fprintf(output, "%s\"suspended\": %s,\n", indent_level_four,
            device->runtime_state == gpu_runtime_state_suspended ? "true" : "false");
    fprintf(output, "%s\"suspending\": %s,\n", indent_level_four,
            device->runtime_state == gpu_runtime_state_suspending ? "true" : "false");

    // GPU Utilization
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, gpu_util_rate))
      fprintf(output, "%s\"%s\": \"%u%%\",\n", indent_level_four, gpu_util_field, device->dynamic_info.gpu_util_rate);
    else
      fprintf(output, "%s\"%s\": null,\n", indent_level_four, gpu_util_field);
    // Only on devices that measure it, so the output is unchanged otherwise
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, gpu_util_busiest_engine_rate))
      fprintf(output, "%s\"%s_busiest_engine\": \"%u%%\",\n", indent_level_four, gpu_util_field,
              device->dynamic_info.gpu_util_busiest_engine_rate);

    // The backend chooses which auxiliary engine classes this device exposes.
    if (device->static_info.auxiliary_utilization == gpuinfo_auxiliary_utilization_hvx_hmx) {
      fprintf(output, "%s\"hvx\": ", indent_level_four);
      if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, hvx_util_rate))
        fprintf(output, "\"%u%%\",\n", device->dynamic_info.hvx_util_rate);
      else
        fprintf(output, "null,\n");
      fprintf(output, "%s\"hmx\": ", indent_level_four);
      if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, hmx_util_rate))
        fprintf(output, "\"%u%%\",\n", device->dynamic_info.hmx_util_rate);
      else
        fprintf(output, "null,\n");
    } else if (device->static_info.encode_decode_shared) {
      fprintf(output, "%s\"encode_decode\": ", indent_level_four);
      if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, decoder_rate))
        fprintf(output, "\"%u%%\",\n", device->dynamic_info.decoder_rate);
      else
        fprintf(output, "null,\n");
      // Only on devices that measure it, so the output is unchanged otherwise
      if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, decoder_busiest_engine_rate))
        fprintf(output, "%s\"encode_decode_busiest_engine\": \"%u%%\",\n", indent_level_four,
                device->dynamic_info.decoder_busiest_engine_rate);
    } else {
      fprintf(output, "%s\"encode\": ", indent_level_four);
      if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, encoder_rate))
        fprintf(output, "\"%u%%\",\n", device->dynamic_info.encoder_rate);
      else
        fprintf(output, "null,\n");
      if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, encoder_busiest_engine_rate))
        fprintf(output, "%s\"encode_busiest_engine\": \"%u%%\",\n", indent_level_four,
                device->dynamic_info.encoder_busiest_engine_rate);
      fprintf(output, "%s\"decode\": ", indent_level_four);
      if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, decoder_rate))
        fprintf(output, "\"%u%%\",\n", device->dynamic_info.decoder_rate);
      else
        fprintf(output, "null,\n");
      if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, decoder_busiest_engine_rate))
        fprintf(output, "%s\"decode_busiest_engine\": \"%u%%\",\n", indent_level_four,
                device->dynamic_info.decoder_busiest_engine_rate);
    }

    // Memory Utilization
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, mem_util_rate))
      fprintf(output, "%s\"%s\": \"%u%%\",\n", indent_level_four, mem_util_field, device->dynamic_info.mem_util_rate);
    else
      fprintf(output, "%s\"%s\": null,\n", indent_level_four, mem_util_field);
    // Memory Total
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, total_memory))
      fprintf(output, "%s\"%s\": \"%llu\",\n", indent_level_four, mem_total_field, device->dynamic_info.total_memory);
    else
      fprintf(output, "%s\"%s\": null,\n", indent_level_four, mem_total_field);
    // Memory Used
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, used_memory))
      fprintf(output, "%s\"%s\": \"%llu\",\n", indent_level_four, mem_used_field, device->dynamic_info.used_memory);
    else
      fprintf(output, "%s\"%s\": null,\n", indent_level_four, mem_used_field);
    // Memory Available
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, free_memory))
      fprintf(output, "%s\"%s\": \"%llu\",\n", indent_level_four, mem_free_field, device->dynamic_info.free_memory);
    else
      fprintf(output, "%s\"%s\": null,\n", indent_level_four, mem_free_field);

#if defined(__APPLE__)
    // Apple chassis metadata. The PCI address is reported through the shared
    // "pci" field above, so only the Apple-specific slot label lives here.
    // For multi-die cards the two dies share the label; mpx_die_index tells
    // them apart (parsed from the GD<nn> ACPI segment).
    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, apple_slot)) {
      fprintf(output, "%s\"%s\": ", indent_level_four, apple_slot_field);
      print_json_string(output, device->static_info.apple_slot);
      fprintf(output, ",\n");
    } else {
      fprintf(output, "%s\"%s\": null,\n", indent_level_four, apple_slot_field);
    }
    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, mpx_die_index))
      fprintf(output, "%s\"%s\": %u,\n", indent_level_four, mpx_die_index_field, device->static_info.mpx_die_index);
    else
      fprintf(output, "%s\"%s\": null,\n", indent_level_four, mpx_die_index_field);
#endif
    // Keep system RAM counters distinct from GPU allocation accounting.
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, system_total_memory))
      fprintf(output, "%s\"system_total_memory\": \"%llu\",\n", indent_level_four,
              device->dynamic_info.system_total_memory);
    else
      fprintf(output, "%s\"system_total_memory\": null,\n", indent_level_four);
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, system_free_memory))
      fprintf(output, "%s\"system_free_memory\": \"%llu\",\n", indent_level_four,
              device->dynamic_info.system_free_memory);
    else
      fprintf(output, "%s\"system_free_memory\": null,\n", indent_level_four);

    // PCIe link status
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, pcie_link_gen))
      fprintf(output, "%s\"pcie_link_gen\": %u,\n", indent_level_four, device->dynamic_info.pcie_link_gen);
    else
      fprintf(output, "%s\"pcie_link_gen\": null,\n", indent_level_four);

    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, pcie_link_width))
      fprintf(output, "%s\"pcie_link_width\": %u,\n", indent_level_four, device->dynamic_info.pcie_link_width);
    else
      fprintf(output, "%s\"pcie_link_width\": null,\n", indent_level_four);

    // PCIe throughput, in KiB/s
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, pcie_rx))
      fprintf(output, "%s\"pcie_rx\": \"%uKiB/s\",\n", indent_level_four, device->dynamic_info.pcie_rx);
    else
      fprintf(output, "%s\"pcie_rx\": null,\n", indent_level_four);

    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, pcie_tx))
      fprintf(output, "%s\"pcie_tx\": \"%uKiB/s\",\n", indent_level_four, device->dynamic_info.pcie_tx);
    else
      fprintf(output, "%s\"pcie_tx\": null,\n", indent_level_four);

    // Both directions together, only for the devices that do not report them apart, so the output is unchanged
    // otherwise
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, pcie_throughput))
      fprintf(output, "%s\"pcie_throughput\": \"%uKiB/s\",\n", indent_level_four, device->dynamic_info.pcie_throughput);

    // NVLink-C2C attachment, when the device uses one instead of a PCIe link
    fprintf(output, "%s\"c2c_attachment\": %s,\n", indent_level_four,
            device->static_info.c2c_attachment ? "true" : "false");
    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, c2c_link_count))
      fprintf(output, "%s\"c2c_link_count\": %u,\n", indent_level_four, device->static_info.c2c_link_count);
    else
      fprintf(output, "%s\"c2c_link_count\": null,\n", indent_level_four);

    // NVLink, only on the devices supporting it, so the output is unchanged
    // otherwise. The error counts are those since nvtop started.
    struct nvlink_info nvlink = {0};
    device_nvlink_info(device, &nvlink);
    if (nvlink.supported) {
      fprintf(output, "%s\"nvlink\": {", indent_level_four);
      if (nvlink.version)
        fprintf(output, "\"version\": %u", nvlink.version);
      else
        fprintf(output, "\"version\": null");
      fprintf(output, ", \"links\": %u", nvlink.num_links);
      if (nvlink.has_throughput)
        fprintf(output, ", \"rx\": \"%lluKiB/s\", \"tx\": \"%lluKiB/s\"", nvlink.aggregate_rx, nvlink.aggregate_tx);
      else
        fprintf(output, ", \"rx\": null, \"tx\": null");
      unsigned long long flit_errors, crc_errors, ecc_errors;
      if (device_nvlink_error_counts(device, &flit_errors, &crc_errors, &ecc_errors))
        fprintf(output, ", \"errors\": {\"flit\": \"%llu\", \"crc\": \"%llu\", \"ecc\": \"%llu\"}}", flit_errors,
                crc_errors, ecc_errors);
      else
        fprintf(output, ", \"errors\": null}");
      fprintf(output, ",\n");
    }

    // Effective load rate
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, effective_load_rate))
      fprintf(output, "%s\"effective_load_rate\": \"%u%%\",\n", indent_level_four,
              device->dynamic_info.effective_load_rate);
    else
      fprintf(output, "%s\"effective_load_rate\": null,\n", indent_level_four);

    // ECC error counters, and whether the device has them at all
    fprintf(output, "%s\"ecc_supported\": %s,\n", indent_level_four, device_ecc_support(device) ? "true" : "false");
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, ecc_corrected))
      fprintf(output, "%s\"ecc_corrected\": \"%llu\",\n", indent_level_four, device->dynamic_info.ecc_corrected);
    else
      fprintf(output, "%s\"ecc_corrected\": null,\n", indent_level_four);

    // Last field unless the process list follows
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, ecc_uncorrected))
      fprintf(output, "%s\"ecc_uncorrected\": \"%llu\"", indent_level_four, device->dynamic_info.ecc_uncorrected);
    else
      fprintf(output, "%s\"ecc_uncorrected\": null", indent_level_four);

    // Processes
    if (hide_processes_option) {
      // (Notice: no comma at the end as it's the last field here)
      fprintf(output, "\n");
    } else {
      fprintf(output, ",\n%s\"processes\" : [\n", indent_level_four);
      bool first_process = true;
      for (unsigned i = 0; i < device->processes_count; ++i) {
        struct gpu_process *proc = &device->processes[i];
        if (!process_matches_options(proc, process_filter_options))
          continue;
        if (!first_process)
          fprintf(output, ",\n");
        first_process = false;
        fprintf(output, "%s{\n", indent_level_six);

        // PID
        fprintf(output, "%s\"pid\": \"%d\",\n", indent_level_eight, proc->pid);
        // The SR-IOV function of the process, only on a PF with VFs
        if (device->sriov_function_count)
          fprintf(output, "%s\"sriov_function\": %u,\n", indent_level_eight, proc->sriov_function);

        if (GPUINFO_PROCESS_FIELD_VALID(proc, cmdline) && proc->cmdline) {
          fprintf(output, "%s\"cmdline\": ", indent_level_eight);
          print_json_string(output, proc->cmdline);
          fprintf(output, ",\n");
        } else {
          fprintf(output, "%s\"cmdline\": null,\n", indent_level_eight);
        }

        fprintf(output, "%s\"kind\": ", indent_level_eight);
        if (proc->type != gpu_process_unknown) {
          fprintf(output, "\"");
          switch (proc->type) {
          case gpu_process_graphical:
            fprintf(output, "graphic");
            break;
          case gpu_process_compute:
            fprintf(output, "compute");
            break;
          case gpu_process_graphical_compute:
            fprintf(output, "graphic & compute");
            break;
          default:
            fprintf(output, "N/A");
            break;
          }
          fprintf(output, "\"");
        } else {
          fprintf(output, "null");
        }
        fprintf(output, ",\n");

        // GPU memory usage
        fprintf(output, "%s\"user\": ", indent_level_eight);
        if (GPUINFO_PROCESS_FIELD_VALID(proc, user_name) && proc->user_name) {
          print_json_string(output, proc->user_name);
          fprintf(output, ",\n");
        } else {
          fprintf(output, "null,\n");
        }

        // GPU usage
        fprintf(output, "%s\"gpu_usage\": ", indent_level_eight);
        if (GPUINFO_PROCESS_FIELD_VALID(proc, gpu_usage))
          fprintf(output, "\"%u%%\",\n", proc->gpu_usage);
        else
          fprintf(output, "null,\n");

        // GPU memory usage
        fprintf(output, "%s\"gpu_mem_bytes_alloc\": ", indent_level_eight);
        if (GPUINFO_PROCESS_FIELD_VALID(proc, gpu_memory_usage))
          fprintf(output, "\"%llu\",\n", proc->gpu_memory_usage);
        else
          fprintf(output, "null,\n");

        // GPU memory usage
        fprintf(output, "%s\"gpu_mem_usage\": ", indent_level_eight);
        if (GPUINFO_PROCESS_FIELD_VALID(proc, gpu_memory_percentage))
          fprintf(output, "\"%u%%\",\n", proc->gpu_memory_percentage);
        else
          fprintf(output, "null,\n");

        // CPU usage, above 100% when using several cores, and resident host memory
        fprintf(output, "%s\"cpu_usage\": ", indent_level_eight);
        if (GPUINFO_PROCESS_FIELD_VALID(proc, cpu_usage))
          fprintf(output, "\"%u%%\",\n", proc->cpu_usage);
        else
          fprintf(output, "null,\n");
        fprintf(output, "%s\"host_mem_bytes\": ", indent_level_eight);
        if (GPUINFO_PROCESS_FIELD_VALID(proc, cpu_memory_res))
          fprintf(output, "\"%lu\",\n", proc->cpu_memory_res);
        else
          fprintf(output, "null,\n");

        // Encode usage
        if (device->static_info.encode_decode_shared) {
          // (Notice: no comma at the end as it's the last field here)
          fprintf(output, "%s\"encode_decode\": ", indent_level_eight);
          if (GPUINFO_PROCESS_FIELD_VALID(proc, decode_usage))
            fprintf(output, "\"%u%%\"\n", proc->decode_usage);
          else
            fprintf(output, "null\n");
        } else {
          fprintf(output, "%s\"encode\": ", indent_level_eight);
          if (GPUINFO_PROCESS_FIELD_VALID(proc, encode_usage))
            fprintf(output, "\"%u%%\",\n", proc->encode_usage);
          else
            fprintf(output, "null,\n");
          // (Notice: no comma at the end as it's the last field here)
          fprintf(output, "%s\"decode\": ", indent_level_eight);
          if (GPUINFO_PROCESS_FIELD_VALID(proc, decode_usage))
            fprintf(output, "\"%u%%\"\n", proc->decode_usage);
          else
            fprintf(output, "null\n");
        }

        fprintf(output, "%s}", indent_level_six);
      }
      if (!first_process)
        fprintf(output, "\n");
      // (Notice: no comma at the end as it's the last field here)
      fprintf(output, "%s]\n", indent_level_four);
    }

    if (device->list.next == devices)
      fprintf(output, "%s}\n", indent_level_two);
    else
      fprintf(output, "%s},\n", indent_level_two);
  }
  fprintf(output, " ]\n}\n");
  fflush(output);
}
