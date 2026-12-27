/*
 * Copyright (C) 2026 NVTOP contributors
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
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with nvtop. If not, see <http://www.gnu.org/licenses/>.
 */

#include "nvtop/interface.h"
#include "nvtop/interface_internal_common.h"
#include "nvtop/interface_ring_buffer.h"
#include "nvtop/version.h"

#include <locale.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <sys/stat.h>
#include <unistd.h>

static unsigned layouts;
static const char *failure;
static struct gpu_vendor test_vendor = {.name = "Runtime test"};
static struct gpu_vendor test_npu_vendor = {.name = "Runtime NPU test", .processing_unit = gpu_processing_unit_npu};

WINDOW *__real_newwin(int rows, int cols, int y, int x);
WINDOW *__wrap_newwin(int rows, int cols, int y, int x) {
  // Each complete layout creates exactly one full-width shortcut window.
  if (stdscr && rows == 1 && cols == getmaxx(stdscr) && y == getmaxy(stdscr) - 1 && x == 0)
    ++layouts;
  return __real_newwin(rows, cols, y, x);
}

#define CHECK(condition)                                                                                               \
  do {                                                                                                                 \
    if (!(condition)) {                                                                                                \
      failure = #condition;                                                                                            \
      goto cleanup;                                                                                                    \
    }                                                                                                                  \
  } while (0)

static bool resize_terminal(unsigned rows, unsigned cols) {
  struct winsize size = {.ws_row = rows, .ws_col = cols};
  return ioctl(STDOUT_FILENO, TIOCSWINSZ, &size) == 0 && (!stdscr || resizeterm(rows, cols) == OK);
}

static void initialize_gpu(struct gpu_info *gpu, unsigned id, unsigned extra_rows) {
  gpu->vendor = &test_vendor;
  snprintf(gpu->pdev, sizeof(gpu->pdev), "0000:%02x:00.0", id + 1);
  snprintf(gpu->static_info.device_name, sizeof(gpu->static_info.device_name), "Test GPU %u", id);
  SET_VALID(gpuinfo_device_name_valid, gpu->static_info.valid);
  SET_GPUINFO_STATIC(&gpu->static_info, n_shared_cores, 80);
  SET_GPUINFO_STATIC(&gpu->static_info, l2cache_size, 6144 * 1024);
  SET_GPUINFO_STATIC(&gpu->static_info, n_exec_engines, 4);
  struct gpuinfo_dynamic_info *info = &gpu->dynamic_info;
  info->extra_clock_count = extra_rows == 3 ? MAX_EXTRA_CLOCK_DOMAINS : 5;
  for (unsigned i = 0; i < info->extra_clock_count; ++i) {
    snprintf(info->extra_clocks[i].name, sizeof(info->extra_clocks[i].name), "CLK%u", i);
    info->extra_clocks[i].secondary = i >= 4;
  }
  SET_VALID(gpuinfo_extra_clocks_valid, info->valid);
}

enum header_change { unchanged, hide_headers, dynamic_info, static_info };

static bool check_layout(bool grouped, unsigned extra_rows, int close_key, enum header_change change,
                         bool repeated_resize) {
  enum { device_count = 4 };
  struct nvtop_interface *interface = NULL;
  CHECK(resize_terminal(52, 180));
  struct gpu_info gpus[device_count] = {0};
  LIST_HEAD(devices);
  for (unsigned i = 0; i < device_count; ++i) {
    initialize_gpu(&gpus[i], i, extra_rows);
    if (i % 2)
      gpus[i].vendor = &test_npu_vendor;
    list_add_tail(&gpus[i].list, &devices);
  }
  nvtop_interface_option options = {0};
  alloc_interface_options_internals(NULL, device_count, &devices, &options);
  options.group_headers_with_plots = grouped;
  options.has_gpu_info_bar = extra_rows > 0;
  options.has_all_info_bar = extra_rows > 1;
  options.process_fields_displayed = process_default_displayed_field();
  for (unsigned i = 0; i < device_count; ++i)
    options.gpu_specific_opts[i].to_draw = plot_default_draw_info();
  interface = initialize_curses(device_count, device_count, interface_largest_gpu_name(&devices), options);
  draw_gpu_info_ncurses(device_count, &devices, interface);
  CHECK(interface->extra_info_rows == extra_rows);

  layouts = 0;
  interface_key(KEY_F(2), interface);
  if (change != unchanged) {
    interface->setup_win.selected_section = change == hide_headers ? setup_general_selected : setup_header_selected;
    interface->setup_win.indentation_level = 1;
    // Hide device headers in General, or the info bars in Header
    interface->setup_win.options_selected[0] = change == static_info ? 4 : 3;
    interface_key('\n', interface);
    CHECK(interface->options.hide_device_headers == (change == hide_headers));
    CHECK(interface->options.has_gpu_info_bar == ((extra_rows > 0) != (change == dynamic_info)));
    CHECK(interface->options.has_all_info_bar == ((extra_rows > 1) != (change == static_info)));
  }
  draw_gpu_info_ncurses(device_count, &devices, interface);
  CHECK(layouts == 0);
  interface_key(close_key, interface);
  CHECK(layouts == 0);
  CHECK(interface->relayout_pending);

  CHECK(resize_terminal(56, 136));
  update_window_size_to_terminal_size(interface);
  if (repeated_resize) {
    CHECK(resize_terminal(48, 180));
    update_window_size_to_terminal_size(interface);
  }
  draw_gpu_info_ncurses(device_count, &devices, interface);
  CHECK(layouts == 1);
  CHECK(!interface->relayout_pending);
  unsigned expected_fields = interface->options.has_gpu_info_bar ? 4 : 0;
  if (interface->options.has_all_info_bar)
    expected_fields += 3 + (extra_rows == 3 ? 4 : 1);
  unsigned expected_rows = interface->options.hide_device_headers ? 0 : (expected_fields + 3) / 4;
  CHECK(interface->extra_info_rows == expected_rows);
  CHECK(getmaxy(stdscr) == (repeated_resize ? 48 : 56));
  CHECK(getmaxx(stdscr) == (repeated_resize ? 180 : 136));
  CHECK(getbegy(interface->shortcut_window) == getmaxy(stdscr) - 1);
  CHECK(getmaxx(interface->shortcut_window) == getmaxx(stdscr));
  for (unsigned i = 0; i < device_count; ++i) {
    WINDOW *header = interface->devices_win[i].name_win;
    CHECK((header == NULL) == interface->options.hide_device_headers);
    if (header) {
      CHECK(getbegx(header) >= 0 && getbegx(header) + getmaxx(header) <= getmaxx(stdscr));
      CHECK(getbegy(header) >= 0 && getbegy(header) + 3 + expected_rows <= getmaxy(stdscr) - 1);
    }
  }
  for (unsigned i = 0; i < interface->num_plots; ++i) {
    WINDOW *plot = interface->plots[i].win;
    CHECK(getbegx(plot) >= 0 && getbegx(plot) + getmaxx(plot) <= getmaxx(stdscr));
    CHECK(getbegy(plot) >= 0 && getbegy(plot) + getmaxy(plot) <= getmaxy(stdscr) - 1);
    WINDOW *inner = interface->plots[i].plot_window;
    CHECK(getbegy(inner) == getbegy(plot) + 1);
    CHECK(getbegx(inner) == getbegx(plot) + 4);
    CHECK((mvwinch(plot, 0, 3) & A_CHARTEXT) == (ACS_ULCORNER & A_CHARTEXT));
    CHECK((mvwinch(plot, 0, getmaxx(plot) - 1) & A_CHARTEXT) == (ACS_URCORNER & A_CHARTEXT));
    char tick[4] = {0};
    mvwinnstr(plot, 1, 0, tick, 3);
    CHECK(strcmp(tick, "100") == 0);
    char title[256] = {0}, expected[64];
    unsigned id = interface->plots[i].devices_ids[0];
    snprintf(expected, sizeof(expected), "%u: Test GPU %u", id, id);
    mvwinnstr(plot, 0, 0, title, sizeof(title) - 1);
    CHECK((strstr(title, expected) != NULL) == interface->options.hide_device_headers);
    char label[PLOT_MAX_LEGEND_SIZE] = {0};
    const char *prefix = interface->options.hide_device_headers ? "" : id % 2 ? "NPU" : "GPU";
    snprintf(expected, sizeof(expected), "%s%u %%", prefix, id);
    mvwinnstr(inner, 0, 0, label, strlen(expected));
    CHECK(strcmp(label, expected) == 0);
  }
  draw_gpu_info_ncurses(device_count, &devices, interface);
  CHECK(layouts == 1);

  // Resizes with no pending setup changes still rebuild immediately once.
  layouts = 0;
  CHECK(resize_terminal(52, 180));
  update_window_size_to_terminal_size(interface);
  CHECK(layouts == 1);
  draw_gpu_info_ncurses(device_count, &devices, interface);
  CHECK(layouts == 1);

cleanup:
  if (interface)
    clean_ncurses(interface, false);
  return failure == NULL;
}

static bool check_narrow_title(unsigned devices, bool valid_name) {
  struct nvtop_interface *interface = NULL;
  CHECK(resize_terminal(8, devices == 1 ? 26 : 45));
  struct gpu_info gpus[2] = {0};
  LIST_HEAD(device_list);
  for (unsigned i = 0; i < devices; ++i) {
    initialize_gpu(&gpus[i], i, 0);
    if (devices == 1) {
      memset(gpus[i].static_info.device_name, 'N', MAX_DEVICE_NAME - 1);
      gpus[i].static_info.device_name[MAX_DEVICE_NAME - 1] = '\0';
    } else {
      snprintf(gpus[i].static_info.device_name, MAX_DEVICE_NAME, "Name%u", i);
    }
    if (!valid_name)
      RESET_VALID(gpuinfo_device_name_valid, gpus[i].static_info.valid);
    list_add_tail(&gpus[i].list, &device_list);
  }
  nvtop_interface_option options = {0};
  alloc_interface_options_internals(NULL, devices, &device_list, &options);
  options.hide_device_headers = true;
  options.hide_processes_list = true;
  for (unsigned i = 0; i < devices; ++i)
    options.gpu_specific_opts[i].to_draw = plot_default_draw_info();
  interface = initialize_curses(devices, devices, 0, options);
  draw_gpu_info_ncurses(devices, &device_list, interface);
  CHECK(interface->num_plots == 1);
  WINDOW *plot = interface->plots[0].win;
  char title[128] = {0};
  mvwinnstr(plot, 0, 0, title, sizeof(title) - 1);
  CHECK(strstr(title, " 0") != NULL);
  if (devices == 2) {
    CHECK(strstr(title, valid_name ? "0: Name0, 1: Name1" : "0, 1") != NULL);
  } else {
    CHECK((strstr(title, "0: N") != NULL) == valid_name);
    CHECK((strstr(title, "...") != NULL) == valid_name);
  }
  CHECK((mvwinch(plot, 0, 3) & A_CHARTEXT) == (ACS_ULCORNER & A_CHARTEXT));
  CHECK((mvwinch(plot, 0, getmaxx(plot) - 1) & A_CHARTEXT) == (ACS_URCORNER & A_CHARTEXT));
  CHECK((mvwinch(plot, 0, getmaxx(plot) - 2) & A_CHARTEXT) == (ACS_HLINE & A_CHARTEXT));
  CHECK(getmaxy(interface->plots[0].plot_window) == 5);
cleanup:
  if (interface)
    clean_ncurses(interface, false);
  return failure == NULL;
}

// The NVLink fields of a device header: the throughput of the one direction
// reported, and each error count on its own, N/A when not reported, in the
// fixed width of the error field
static bool check_nvlink_rows(void) {
  struct nvtop_interface *interface = NULL;
  CHECK(resize_terminal(40, 180));
  struct gpu_info gpu = {0};
  LIST_HEAD(device_list);
  initialize_gpu(&gpu, 0, 1);
  SET_GPUINFO_STATIC(&gpu.static_info, nvlink_link_count, 4);
  SET_GPUINFO_STATIC(&gpu.static_info, nvlink_version, 4);
  SET_GPUINFO_DYNAMIC(&gpu.dynamic_info, nvlink_rx, 2048);
  SET_GPUINFO_DYNAMIC(&gpu.dynamic_info, nvlink_flit_errors, 3);
  SET_GPUINFO_DYNAMIC(&gpu.dynamic_info, nvlink_crc_errors, 0);
  list_add_tail(&gpu.list, &device_list);
  nvtop_interface_option options = {0};
  alloc_interface_options_internals(NULL, 1, &device_list, &options);
  options.has_gpu_info_bar = true;
  options.hide_processes_list = true;
  options.gpu_specific_opts[0].to_draw = plot_default_draw_info();
  CHECK(nvtop_probe_nvlink_list(&device_list));
  interface = initialize_curses(1, 1, interface_largest_gpu_name(&device_list), options);
  draw_gpu_info_ncurses(1, &device_list, interface);
  const struct device_window *dev = &interface->devices_win[0];
  CHECK(dev->nvlink_info && dev->nvlink_errors);
  char text[64] = {0};
  mvwinnstr(dev->nvlink_info, 0, 0, text, sizeof(text) - 1);
  CHECK(strncmp(text, "NVL4 4x 2.000 MiB/s", strlen("NVL4 4x 2.000 MiB/s")) == 0);
  CHECK(getmaxx(dev->nvlink_errors) == 33);
  memset(text, 0, sizeof(text));
  mvwinnstr(dev->nvlink_errors, 0, 0, text, sizeof(text) - 1);
  CHECK(strncmp(text, "NVL FL:00003 EE:N/A   CR:00000", strlen("NVL FL:00003 EE:N/A   CR:00000")) == 0);
cleanup:
  if (interface)
    clean_ncurses(interface, false);
  return failure == NULL;
}

// Devices added after those monitored: these keep their chart history and the
// device not monitored keeps its options, after those of the added devices
static bool check_add_monitored_devices(void) {
  struct nvtop_interface *interface = NULL;
  CHECK(resize_terminal(40, 160));
  struct gpu_info gpus[4] = {0};
  LIST_HEAD(monitored);
  LIST_HEAD(not_monitored);
  for (unsigned i = 0; i < 4; ++i)
    initialize_gpu(&gpus[i], i, 0);
  for (unsigned i = 0; i < 3; ++i)
    list_add_tail(&gpus[i].list, &monitored);
  nvtop_interface_option options = {0};
  alloc_interface_options_internals(NULL, 3, &monitored, &options);
  options.process_fields_displayed = process_default_displayed_field();
  for (unsigned i = 0; i < 3; ++i)
    options.gpu_specific_opts[i].to_draw = plot_default_draw_info();
  options.gpu_specific_opts[2].doNotMonitor = true;
  unsigned monitored_count = interface_check_and_fix_monitored_gpus(3, &monitored, &not_monitored, &options);
  CHECK(monitored_count == 2);
  interface = initialize_curses(3, monitored_count, interface_largest_gpu_name(&monitored), options);
  interface_ring_buffer *ring = &interface->saved_data_ring;
  interface_ring_buffer_push(ring, 0, 0, 10);
  interface_ring_buffer_push(ring, 1, 0, 20);
  interface_ring_buffer_push(ring, 1, 0, 21);
  CHECK(interface_can_add_devices(interface));

  nvtop_interface_gpu_opts added = {.to_draw = plot_default_draw_info(), .linkedGpu = &gpus[3]};
  CHECK(interface_add_monitored_devices(&interface, &added, 1, &monitored_count, &monitored, &not_monitored));
  ring = &interface->saved_data_ring;
  CHECK(monitored_count == 3 && interface->total_dev_count == 4 && interface->monitored_dev_count == 3);
  CHECK(list_entry(monitored.prev, struct gpu_info, list) == &gpus[3]);
  CHECK(list_first_entry(&not_monitored, struct gpu_info, list) == &gpus[2]);
  const nvtop_interface_gpu_opts *opts = interface->options.gpu_specific_opts;
  CHECK(opts[0].linkedGpu == &gpus[0] && opts[1].linkedGpu == &gpus[1]);
  CHECK(opts[2].linkedGpu == &gpus[3] && !opts[2].doNotMonitor);
  CHECK(opts[3].linkedGpu == &gpus[2] && opts[3].doNotMonitor);
  CHECK(interface_ring_buffer_data_stored(ring, 0, 0) == 1 && interface_ring_buffer_get(ring, 0, 0, 0) == 10);
  CHECK(interface_ring_buffer_data_stored(ring, 1, 0) == 2 && interface_ring_buffer_get(ring, 1, 0, 1) == 21);
  CHECK(interface_ring_buffer_data_stored(ring, 2, 0) == 0);
  draw_gpu_info_ncurses(monitored_count, &monitored, interface);
cleanup:
  if (interface)
    clean_ncurses(interface, false);
  return failure == NULL;
}

static bool window_has_text(WINDOW *window, const char *text);

// A device no longer monitored leaves no trace: the headers move, and the
// rows between them must not keep what the old layout drew there
static bool check_unmonitored_device_cleared(void) {
  struct nvtop_interface *interface = NULL;
  CHECK(resize_terminal(40, 160));
  struct gpu_info gpus[3] = {0};
  LIST_HEAD(monitored);
  LIST_HEAD(not_monitored);
  for (unsigned i = 0; i < 3; ++i) {
    initialize_gpu(&gpus[i], i, 0);
    list_add_tail(&gpus[i].list, &monitored);
  }
  nvtop_interface_option options = {0};
  alloc_interface_options_internals(NULL, 3, &monitored, &options);
  options.process_fields_displayed = process_default_displayed_field();
  for (unsigned i = 0; i < 3; ++i)
    options.gpu_specific_opts[i].to_draw = plot_default_draw_info();
  unsigned monitored_count = 3;
  interface = initialize_curses(3, monitored_count, interface_largest_gpu_name(&monitored), options);
  draw_gpu_info_ncurses(monitored_count, &monitored, interface);
  CHECK(window_has_text(curscr, "Test GPU 1"));
  interface->options.gpu_specific_opts[1].doNotMonitor = true;
  interface->options.has_monitored_set_changed = true;
  interface_check_monitored_gpu_change(&interface, 3, &monitored_count, &monitored, &not_monitored);
  CHECK(monitored_count == 2);
  draw_gpu_info_ncurses(monitored_count, &monitored, interface);
  CHECK(window_has_text(curscr, "Test GPU 2"));
  CHECK(!window_has_text(curscr, "Test GPU 1"));
cleanup:
  if (interface)
    clean_ncurses(interface, false);
  return failure == NULL;
}

// After devices are added, the memory chart of a device showing the system
// memory keeps its history
static bool check_add_keeps_memory_plot(void) {
  struct nvtop_interface *interface = NULL;
  CHECK(resize_terminal(40, 160));
  struct gpu_info gpus[2] = {0};
  LIST_HEAD(monitored);
  LIST_HEAD(not_monitored);
  for (unsigned i = 0; i < 2; ++i)
    initialize_gpu(&gpus[i], i, 0);
  gpus[0].static_info.memory_shared_with_host = true;
  SET_GPUINFO_DYNAMIC(&gpus[0].dynamic_info, system_total_memory, 1000);
  SET_GPUINFO_DYNAMIC(&gpus[0].dynamic_info, system_free_memory, 600);
  list_add_tail(&gpus[0].list, &monitored);
  nvtop_interface_option options = {0};
  alloc_interface_options_internals(NULL, 1, &monitored, &options);
  options.process_fields_displayed = process_default_displayed_field();
  options.gpu_specific_opts[0].to_draw = plot_add_draw_info(plot_gpu_mem_rate, 0);
  options.gpu_specific_opts[0].show_system_memory = true;
  unsigned monitored_count = 1;
  interface = initialize_curses(1, monitored_count, interface_largest_gpu_name(&monitored), options);
  save_current_data_to_ring(&monitored, interface);
  CHECK(interface_ring_buffer_data_stored(&interface->saved_data_ring, 0, 0) == 1);

  nvtop_interface_gpu_opts added = {.to_draw = plot_default_draw_info(), .linkedGpu = &gpus[1]};
  CHECK(interface_add_monitored_devices(&interface, &added, 1, &monitored_count, &monitored, &not_monitored));
  CHECK(interface->devices_win[0].memory_plot_system_memory && interface->devices_win[0].memory_plot_system_option);
  save_current_data_to_ring(&monitored, interface);
  const interface_ring_buffer *ring = &interface->saved_data_ring;
  CHECK(interface_ring_buffer_data_stored(ring, 0, 0) == 2 && interface_ring_buffer_get(ring, 0, 0, 0) == 40);
cleanup:
  if (interface)
    clean_ncurses(interface, false);
  return failure == NULL;
}

static bool check_merged_plot_legends(enum nvtop_plot_style style, bool newest_left) {
  enum { devices = 4 };
  struct nvtop_interface *interface = NULL;
  CHECK(resize_terminal(30, 47));
  struct gpu_info gpus[devices] = {0};
  LIST_HEAD(device_list);
  for (unsigned i = 0; i < devices; ++i) {
    initialize_gpu(&gpus[i], i, 0);
    list_add_tail(&gpus[i].list, &device_list);
  }
  nvtop_interface_option options = {0};
  alloc_interface_options_internals(NULL, devices, &device_list, &options);
  options.group_headers_with_plots = true;
  options.hide_device_headers = true;
  options.plot_style = style;
  options.plot_left_to_right = newest_left;
  options.process_fields_displayed = process_default_displayed_field();
  for (unsigned i = 0; i < devices; ++i)
    options.gpu_specific_opts[i].to_draw = plot_default_draw_info();
  options.gpu_specific_opts[2].to_draw = plot_add_draw_info(plot_gpu_temperature, options.gpu_specific_opts[2].to_draw);
  options.gpu_specific_opts[3].to_draw = plot_remove_draw_info(plot_gpu_mem_rate, options.gpu_specific_opts[3].to_draw);
  interface = initialize_curses(devices, devices, 0, options);
  save_current_data_to_ring(&device_list, interface);
  draw_gpu_info_ncurses(devices, &device_list, interface);
  CHECK(interface->num_plots == 3);
  struct plot_window *plot = &interface->plots[2];
  CHECK(plot->num_devices_to_plot == 2);
  CHECK(plot->devices_ids[0] == 2 && plot->devices_ids[1] == 3);
  CHECK(getbegy(plot->win) == 14 && getmaxy(plot->win) == 7 && getmaxx(plot->win) == 45);
  CHECK(getmaxy(plot->plot_window) == 5 && getmaxx(plot->plot_window) == 40);
  const char *legends[] = {"2 %", "2 mem%", "2 temp(c)", "3 %"};
  for (unsigned row = 0; row < 4; ++row) {
    int x = newest_left ? getmaxx(plot->plot_window) - (int)strlen(legends[row]) : 0;
    char label[PLOT_MAX_LEGEND_SIZE] = {0};
    mvwinnstr(plot->plot_window, row, x, label, strlen(legends[row]));
    CHECK(strcmp(label, legends[row]) == 0);
    CHECK(PAIR_NUMBER(mvwinch(plot->plot_window, row, x)) == 7 + row);
  }
  CHECK((mvwinch(plot->win, 6, 3) & A_CHARTEXT) == (ACS_LLCORNER & A_CHARTEXT));
  CHECK((mvwinch(plot->win, 6, 44) & A_CHARTEXT) == (ACS_LRCORNER & A_CHARTEXT));
cleanup:
  if (interface)
    clean_ncurses(interface, false);
  return failure == NULL;
}

static bool check_text_entry_view(WINDOW *window, unsigned row, unsigned col, unsigned width, const char *text,
                                  const struct text_entry_position *position) {
  CHECK(width > 0);
  CHECK(position->cursor >= position->offset);
  CHECK(position->cursor < position->offset + width);
  size_t length = strlen(text);
  for (unsigned i = 0; i < width; ++i) {
    chtype cell = mvwinch(window, row, col + i);
    char expected = position->offset + i < length ? text[position->offset + i] : ' ';
    CHECK((cell & A_CHARTEXT) == (chtype)expected);
    CHECK(!!(cell & A_STANDOUT) == (i == position->cursor - position->offset));
  }
cleanup:
  return failure == NULL;
}

static bool check_hidden_users_view(struct nvtop_interface *interface, struct list_head *devices) {
  draw_gpu_info_ncurses(1, devices, interface);
  WINDOW *window = interface->setup_win.single;
  char line[256] = {0};
  unsigned row = 6; // Hide users follows the four process toggles and the process types.
  mvwinnstr(window, row, 0, line, sizeof(line) - 1);
  const char *label = strstr(line, "Hide users: ");
  CHECK(label);
  unsigned col = label - line + strlen("Hide users: ");
  CHECK(check_text_entry_view(window, row, col, getmaxx(window) - col - 1, interface->setup_win.text_edit,
                              &interface->setup_win.text_position));
cleanup:
  return failure == NULL;
}

// A replay refreshes no more often than its stream, whatever interval was
// chosen, and the setup window tells when the stream's is used
static bool check_stream_update_interval(void) {
  struct nvtop_interface *interface = NULL;
  char config_path[] = "/tmp/nvtop-stream-interval-XXXXXX";
  int config_fd = mkstemp(config_path);
  CHECK(config_fd >= 0);
  close(config_fd);
  config_fd = -1;
  CHECK(resize_terminal(52, 180));
  struct gpu_info gpu = {0};
  initialize_gpu(&gpu, 0, 0);
  LIST_HEAD(devices);
  list_add_tail(&gpu.list, &devices);
  nvtop_interface_option options = {0};
  alloc_interface_options_internals(config_path, 1, &devices, &options);
  options.gpu_specific_opts[0].to_draw = plot_default_draw_info();
  options.update_interval = 500;
  options.stream_update_interval = 2000;
  interface = initialize_curses(1, 1, 0, options);
  CHECK(interface_update_interval(interface) == 2000);
  // The time axis of the charts follows the interval used
  CHECK(interface->num_plots == 1);
  char axis[256] = {0}, axis_twice[256] = {0}, axis_again[256] = {0};
  int axis_row = getmaxy(interface->plots[0].win) - 1;
  draw_gpu_info_ncurses(1, &devices, interface);
  mvwinnstr(interface->plots[0].win, axis_row, 0, axis, sizeof(axis) - 1);
  interface_set_stream_update_interval(interface, 4000);
  draw_gpu_info_ncurses(1, &devices, interface);
  mvwinnstr(interface->plots[0].win, axis_row, 0, axis_twice, sizeof(axis_twice) - 1);
  CHECK(strcmp(axis, axis_twice) != 0);
  interface_set_stream_update_interval(interface, 2000);
  draw_gpu_info_ncurses(1, &devices, interface);
  mvwinnstr(interface->plots[0].win, axis_row, 0, axis_again, sizeof(axis_again) - 1);
  CHECK(strcmp(axis, axis_again) == 0);
  interface_key(KEY_F(2), interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  char line[256] = {0};
  mvwinnstr(interface->setup_win.single, 2, 0, line, sizeof(line) - 1);
  CHECK(strstr(line, "[ 0.5] Update interval (seconds) (using 2.0, the stream's)"));
  // In milliseconds, not in tenths: with the decimals it needs
  const struct {
    int interval;
    const char *note;
  } notes[] = {{150, "(using 0.15, the stream's)"}, {1025, "(using 1.025, the stream's)"}};
  interface_set_update_interval(interface, 100);
  for (unsigned i = 0; i < ARRAY_SIZE(notes); ++i) {
    interface_set_stream_update_interval(interface, notes[i].interval);
    draw_gpu_info_ncurses(1, &devices, interface);
    mvwinnstr(interface->setup_win.single, 2, 0, line, sizeof(line) - 1);
    CHECK(strstr(line, notes[i].note));
  }
  interface_set_update_interval(interface, 500);
  interface_set_stream_update_interval(interface, 2000);
  // A longer one chosen is used, without telling the stream's. The charts
  // are laid out again once the setup window is closed.
  interface_set_update_interval(interface, 2500);
  CHECK(interface_update_interval(interface) == 2500);
  draw_gpu_info_ncurses(1, &devices, interface);
  mvwinnstr(interface->setup_win.single, 2, 0, line, sizeof(line) - 1);
  CHECK(strstr(line, "[ 2.5] Update interval (seconds)") && !strstr(line, "stream"));
  CHECK(interface->setup_win.visible);
  interface_key(KEY_F(2), interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  mvwinnstr(interface->plots[0].win, axis_row, 0, axis_again, sizeof(axis_again) - 1);
  CHECK(strcmp(axis, axis_again) != 0);
cleanup:
  if (interface)
    clean_ncurses(interface, false);
  if (config_fd >= 0)
    close(config_fd);
  unlink(config_path);
  return failure == NULL;
}

static bool window_has_text(WINDOW *window, const char *text);

static bool check_text_editor(void) {
  struct nvtop_interface *interface = NULL;
  char config_path[] = "/tmp/nvtop-hidden-users-XXXXXX";
  int config_fd = mkstemp(config_path);
  CHECK(config_fd >= 0);
  close(config_fd);
  config_fd = -1;
  CHECK(resize_terminal(52, 180));
  struct gpu_info gpu = {0};
  initialize_gpu(&gpu, 0, 0);
  LIST_HEAD(devices);
  list_add_tail(&gpu.list, &devices);
  nvtop_interface_option options = {0};
  alloc_interface_options_internals(config_path, 1, &devices, &options);
  options.gpu_specific_opts[0].to_draw = plot_default_draw_info();
  interface = initialize_curses(1, 1, 0, options);
  interface_key(KEY_F(2), interface);
  for (unsigned i = 0; i < 3; ++i)
    interface_key(KEY_DOWN, interface);
  interface_key(KEY_RIGHT, interface);
  // Process types shown follows the four process-list toggle options: Enter
  // opens its list, where each type toggles.
  for (unsigned i = 0; i < 4; ++i)
    interface_key(KEY_DOWN, interface);
  interface_key('\n', interface);
  bool *type_toggles[] = {&interface->options.show_graphical_processes, &interface->options.show_compute_processes,
                          &interface->options.show_video_processes, &interface->options.show_idle_processes,
                          &interface->options.show_unknown_processes};
  for (unsigned type = 0; type < ARRAY_SIZE(type_toggles); ++type) {
    interface_key('\n', interface);
    for (unsigned other = 0; other < ARRAY_SIZE(type_toggles); ++other)
      CHECK(*type_toggles[other] == (other != type));
    interface_key('\n', interface);
    CHECK(*type_toggles[type]);
    interface_key(KEY_DOWN, interface);
  }
  // Drawn, the cursor stays on the last type, and every type is still listed
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(interface->setup_win.options_selected[1] == ARRAY_SIZE(type_toggles) - 1);
  CHECK(window_has_text(interface->setup_win.split[1], "Graphical processes"));
  CHECK(window_has_text(interface->setup_win.split[1], "Processes of unknown type"));
  interface_key(KEY_LEFT, interface);
  // Hide users follows it
  interface_key(KEY_DOWN, interface);
  interface_key('\n', interface);
  CHECK(interface_is_typing_text(interface));
  const char *draft = " root , qdt , hjkl ";
  const char *users = "root,qdt,hjkl";
  for (const char *key = draft; *key; ++key)
    interface_key(*key, interface);
  CHECK(!interface->options.hide_user_names[0]);
  CHECK(resize_terminal(48, 136));
  update_window_size_to_terminal_size(interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(interface_is_typing_text(interface));
  CHECK(strcmp(interface->setup_win.text_edit, draft) == 0);
  interface_key(27, interface);
  CHECK(!interface_is_typing_text(interface));
  CHECK(interface->setup_win.visible);
  CHECK(strcmp(interface->options.hide_user_names, users) == 0);
  CHECK(save_interface_options_to_config_file(1, &interface->options));
  interface->options.hide_user_names[0] = '\0';
  CHECK(load_interface_options_from_config_file(1, &interface->options));
  CHECK(strcmp(interface->options.hide_user_names, users) == 0);

  interface_key('\n', interface);
  const char *invalid_lists[] = {"root,,demo", ",demo", "demo,", "demo, ", "root demo", "root, ,demo"};
  for (unsigned i = 0; i < ARRAY_SIZE(invalid_lists); ++i) {
    interface_key(21, interface);
    for (const char *key = invalid_lists[i]; *key; ++key)
      interface_key(*key, interface);
    interface_key(27, interface);
    CHECK(interface_is_typing_text(interface));
    CHECK(interface->setup_win.text_invalid);
    CHECK(strcmp(interface->options.hide_user_names, users) == 0);
  }
  // Invalid input and its error survive a resize and can still be corrected.
  CHECK(resize_terminal(27, 47));
  update_window_size_to_terminal_size(interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(interface_is_typing_text(interface));
  CHECK(interface->setup_win.text_invalid);
  interface_key(21, interface);
  for (const char *key = users; *key; ++key)
    interface_key(*key, interface);
  CHECK(!interface->setup_win.text_invalid);
  interface_key(27, interface);
  CHECK(!interface_is_typing_text(interface));
  CHECK(strcmp(interface->options.hide_user_names, users) == 0);

  // The list scrolls in either direction to follow a movable editing cursor.
  interface_key('\n', interface);
  interface_key(21, interface);
  const char *long_list = "alice,bob,carol,dave,erin,frank,grace,heidi,ivan,judy";
  for (const char *key = long_list; *key; ++key)
    interface_key(*key, interface);
  CHECK(check_hidden_users_view(interface, &devices));
  CHECK(interface->setup_win.text_position.offset > 0);
  interface_key(KEY_HOME, interface);
  CHECK(check_hidden_users_view(interface, &devices));
  CHECK(interface->setup_win.text_position.offset == 0);
  interface_key('x', interface); // Insert at the start; Delete removes 'a'.
  interface_key(KEY_DC, interface);
  CHECK(strncmp(interface->setup_win.text_edit, "xlice,bob,", 10) == 0);
  interface_key(KEY_BACKSPACE, interface);
  interface_key('a', interface);
  CHECK(strcmp(interface->setup_win.text_edit, long_list) == 0);
  for (unsigned i = 0; i < 30; ++i)
    interface_key(KEY_RIGHT, interface);
  CHECK(check_hidden_users_view(interface, &devices));
  CHECK(interface->setup_win.text_position.offset > 0);
  for (unsigned i = 0; i < 31; ++i)
    interface_key(KEY_LEFT, interface);
  CHECK(check_hidden_users_view(interface, &devices));
  CHECK(interface->setup_win.text_position.offset == 0);
  interface_key(KEY_END, interface);
  CHECK(check_hidden_users_view(interface, &devices));
  CHECK(resize_terminal(40, 136));
  update_window_size_to_terminal_size(interface);
  CHECK(check_hidden_users_view(interface, &devices));
  CHECK(interface->setup_win.text_position.offset == 0);
  CHECK(resize_terminal(27, 47));
  update_window_size_to_terminal_size(interface);
  CHECK(check_hidden_users_view(interface, &devices));
  CHECK(interface->setup_win.text_position.offset > 0);
  interface_key(27, interface);
  CHECK(strcmp(interface->options.hide_user_names, long_list) == 0);

  interface_key('\n', interface);
  interface_key(21, interface); // Ctrl+U
  interface_key('x', interface);
  interface_key(KEY_BACKSPACE, interface);
  CHECK(!interface->setup_win.text_edit[0]);
  // Overlong input is clipped at the existing config setting's capacity.
  for (unsigned i = 0; i < sizeof(interface->options.hide_user_names) + 10; ++i)
    interface_key('a', interface);
  CHECK(strlen(interface->setup_win.text_edit) == sizeof(interface->options.hide_user_names) - 1);
  interface_key(27, interface);
  CHECK(interface->setup_win.visible);
  CHECK(!interface_is_typing_text(interface));
  CHECK(strlen(interface->options.hide_user_names) == sizeof(interface->options.hide_user_names) - 1);

  interface_key('\n', interface);
  interface_key(21, interface);
  interface_key(' ', interface);
  interface_key('\n', interface);
  CHECK(!interface->options.hide_user_names[0]);
  CHECK(save_interface_options_to_config_file(1, &interface->options));
  snprintf(interface->options.hide_user_names, sizeof(interface->options.hide_user_names), "root");
  CHECK(load_interface_options_from_config_file(1, &interface->options));
  CHECK(!interface->options.hide_user_names[0]);

  // A --user override applies to this run only: saving does not keep it.
  interface_options_keep_configuration(1, &interface->options);
  snprintf(interface->options.filter_user_name, sizeof(interface->options.filter_user_name), "alice");
  interface_options_keep_command_line(1, &interface->options);
  CHECK(save_interface_options_to_config_file(1, &interface->options));
  CHECK(load_interface_options_from_config_file(1, &interface->options));
  CHECK(!interface->options.filter_user_name[0]);

  // Show only user follows Hide users and edits the saved FilterUser setting,
  // starting from the name in effect.
  snprintf(interface->options.filter_user_name, sizeof(interface->options.filter_user_name), "alice");
  interface_key(KEY_DOWN, interface);
  interface_key('\n', interface);
  CHECK(interface_is_typing_text(interface));
  CHECK(strcmp(interface->setup_win.text_edit, "alice") == 0);
  interface_key(21, interface);
  for (const char *key = "bob demo"; *key; ++key)
    interface_key(*key, interface);
  interface_key('\n', interface);
  CHECK(interface_is_typing_text(interface));
  CHECK(interface->setup_win.text_invalid);
  CHECK(strcmp(interface->options.filter_user_name, "alice") == 0);
  interface_key(21, interface);
  for (const char *key = " bob "; *key; ++key)
    interface_key(*key, interface);
  interface_key(27, interface);
  CHECK(!interface_is_typing_text(interface));
  CHECK(strcmp(interface->options.filter_user_name, "bob") == 0);
  CHECK(!interface->options.hide_user_names[0]);
  CHECK(save_interface_options_to_config_file(1, &interface->options));
  interface->options.filter_user_name[0] = '\0';
  CHECK(load_interface_options_from_config_file(1, &interface->options));
  CHECK(strcmp(interface->options.filter_user_name, "bob") == 0);
  interface_key('\n', interface);
  interface_key(21, interface);
  // Overlong input is clipped at the FilterUser capacity.
  for (unsigned i = 0; i < sizeof(interface->options.filter_user_name) + 10; ++i)
    interface_key('a', interface);
  CHECK(strlen(interface->setup_win.text_edit) == sizeof(interface->options.filter_user_name) - 1);
  interface_key('\n', interface);
  CHECK(!interface_is_typing_text(interface));
  CHECK(strlen(interface->options.filter_user_name) == sizeof(interface->options.filter_user_name) - 1);
  interface_key('\n', interface);
  interface_key(21, interface);
  interface_key('\n', interface);
  CHECK(!interface->options.filter_user_name[0]);
cleanup:
  if (interface)
    clean_ncurses(interface, false);
  if (config_fd >= 0)
    close(config_fd);
  unlink(config_path);
  return failure == NULL;
}

static bool check_live_filter_view(struct nvtop_interface *interface, struct list_head *devices) {
  draw_gpu_info_ncurses(1, devices, interface);
  char line[256] = {0};
  WINDOW *window = interface->shortcut_window;
  mvwinnstr(window, 0, 0, line, sizeof(line) - 1);
  CHECK(strncmp(line, "Filter: ", 8) == 0);
  char *hint = strstr(line, "  Enter: Apply");
  CHECK(hint);
  unsigned width = hint - line - 8;
  CHECK(check_text_entry_view(window, 0, 8, width, interface->process.filter, &interface->process.filter_position));
  CHECK(line[getmaxx(window) - 1] == ' ');
cleanup:
  return failure == NULL;
}

static bool check_visible_processes(struct nvtop_interface *interface, struct list_head *devices, const int *expected,
                                    unsigned count) {
  draw_gpu_info_ncurses(1, devices, interface);
  for (unsigned row = 0; row <= count; ++row) {
    char line[32] = {0};
    int pid = -1;
    mvwinnstr(interface->process.process_win, row + 1, 0, line, sizeof(line) - 1);
    int parsed = sscanf(line, "%d", &pid);
    CHECK(row == count ? parsed != 1 : (parsed == 1 && pid == expected[row]));
  }
cleanup:
  return failure == NULL;
}

static bool check_live_filter_editor(void) {
  struct nvtop_interface *interface = NULL;
  CHECK(resize_terminal(27, 47));
  struct gpu_info gpu = {0};
  initialize_gpu(&gpu, 0, 0);
  struct gpu_process processes[4] = {0};
  const enum gpu_process_type types[] = {gpu_process_graphical, gpu_process_compute, gpu_process_graphical_compute,
                                         gpu_process_unknown};
  const char *users[] = {"root", "demo", "demo", NULL};
  for (unsigned i = 0; i < 4; ++i) {
    processes[i].pid = 1000 + i;
    processes[i].type = types[i];
    if (users[i])
      SET_GPUINFO_PROCESS(&processes[i], user_name, (char *)users[i]);
    SET_GPUINFO_PROCESS(&processes[i], cmdline, "python worker");
  }
  gpu.processes = processes;
  gpu.processes_count = 4;
  LIST_HEAD(devices);
  list_add_tail(&gpu.list, &devices);
  nvtop_interface_option options = {0};
  alloc_interface_options_internals(NULL, 1, &devices, &options);
  options.hide_device_headers = true;
  options.hide_plots = true;
  options.sort_descending_order = false;
  options.process_fields_displayed = process_default_displayed_field();
  interface_set_process_sort(&options, process_pid);
  interface = initialize_curses(1, 1, 0, options);
  const int all[] = {1000, 1001, 1002, 1003};
  const int graphics[] = {1000, 1002, 1003};
  const int demo[] = {1001, 1002};
  const int unknown[] = {1003};
  CHECK(check_visible_processes(interface, &devices, all, ARRAY_SIZE(all)));
  interface->options.show_compute_processes = false;
  CHECK(check_visible_processes(interface, &devices, graphics, ARRAY_SIZE(graphics)));
  interface->options.show_compute_processes = true;
  snprintf(interface->options.filter_user_name, sizeof(interface->options.filter_user_name), "demo");
  CHECK(check_visible_processes(interface, &devices, demo, ARRAY_SIZE(demo)));
  interface->options.filter_user_name[0] = '\0';
  CHECK(interface_set_hidden_users(&interface->options, " root , demo "));
  CHECK(check_visible_processes(interface, &devices, unknown, ARRAY_SIZE(unknown)));
  CHECK(interface_set_hidden_users(&interface->options, ""));

  interface_key(KEY_F(4), interface);
  const char *query = "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuv";
  for (const char *key = query; *key; ++key)
    interface_key(*key, interface);
  CHECK(check_live_filter_view(interface, &devices));
  CHECK(interface->process.filter_position.offset > 0);
  CHECK(check_visible_processes(interface, &devices, NULL, 0));
  interface_key(KEY_HOME, interface);
  CHECK(check_live_filter_view(interface, &devices));
  CHECK(interface->process.filter_position.offset == 0);
  interface_key('x', interface);
  CHECK(strncmp(interface->process.filter, "x012345", 7) == 0);
  interface_key(KEY_DC, interface);
  CHECK(strncmp(interface->process.filter, "x12345", 6) == 0);
  interface_key(KEY_BACKSPACE, interface);
  interface_key('0', interface);
  CHECK(strcmp(interface->process.filter, query) == 0);
  interface_key(KEY_END, interface);
  CHECK(check_live_filter_view(interface, &devices));
  for (unsigned i = 0; i < strlen(query); ++i)
    interface_key(KEY_LEFT, interface);
  CHECK(check_live_filter_view(interface, &devices));
  CHECK(interface->process.filter_position.offset == 0);
  interface_key(KEY_END, interface);
  CHECK(resize_terminal(40, 120));
  update_window_size_to_terminal_size(interface);
  CHECK(check_live_filter_view(interface, &devices));
  CHECK(interface->process.filter_position.offset == 0);
  CHECK(resize_terminal(27, 47));
  update_window_size_to_terminal_size(interface);
  CHECK(check_live_filter_view(interface, &devices));
  CHECK(interface->process.filter_position.offset > 0);
  interface_key('\n', interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  char line[256] = {0};
  mvwinnstr(interface->shortcut_window, 0, 0, line, sizeof(line) - 1);
  // An applied query only renames F4, whatever its length
  CHECK(strncmp(line, "F1: Help", 8) == 0);
  CHECK(strstr(line, "F4: FILTER"));
  CHECK(!strstr(line, "0123456789"));
  interface_key('/', interface);
  CHECK(interface->process.filter_position.cursor == strlen(query));
  interface_key(27, interface);
  CHECK(!interface_is_typing_filter(interface));
  CHECK(!interface->process.filter[0]);
  CHECK(check_visible_processes(interface, &devices, all, ARRAY_SIZE(all)));

  // Applying a query must leave the whole bar visible at 80 columns.
  CHECK(resize_terminal(30, 80));
  update_window_size_to_terminal_size(interface);
  interface_key('/', interface);
  for (const char *key = "PYTHON"; *key; ++key)
    interface_key(*key, interface);
  interface_key('\n', interface);
  CHECK(check_visible_processes(interface, &devices, all, ARRAY_SIZE(all)));
  mvwinnstr(interface->shortcut_window, 0, 0, line, sizeof(line) - 1);
  CHECK(strncmp(line, "F1: Help", 8) == 0);
  CHECK(strstr(line, "F4: FILTER"));
  CHECK(strstr(line, "F10: Quit"));
  CHECK(line[79] == ' ');

  // The bar follows the process list visibility without a relayout.
  CHECK(interface_escape_clears_filter(interface));
  interface->options.hide_processes_list = true;
  CHECK(!interface_escape_clears_filter(interface));
  draw_gpu_info_ncurses(1, &devices, interface);
  mvwinnstr(interface->shortcut_window, 0, 0, line, sizeof(line) - 1);
  CHECK(strncmp(line, "F1: Help", 8) == 0);
  CHECK(strstr(line, "F2: Setup"));
  CHECK(!strstr(line, "F4: Filter"));
  interface->options.hide_processes_list = false;
  draw_gpu_info_ncurses(1, &devices, interface);
  mvwinnstr(interface->shortcut_window, 0, 0, line, sizeof(line) - 1);
  CHECK(strstr(line, "F4: FILTER"));
  // Esc first clears the applied query, then quits as usual.
  CHECK(is_escape_for_quit(interface));
  interface_key(27, interface);
  CHECK(!interface->process.filter[0]);
  CHECK(!interface_escape_clears_filter(interface));
  draw_gpu_info_ncurses(1, &devices, interface);
  mvwinnstr(interface->shortcut_window, 0, 0, line, sizeof(line) - 1);
  CHECK(strncmp(line, "F1: Help", 8) == 0);
  CHECK(strstr(line, "F2: Setup"));
  CHECK(check_visible_processes(interface, &devices, all, ARRAY_SIZE(all)));
  interface_key('/', interface);
  interface_key(21, interface);
  CHECK(interface->process.filter_position.cursor == 0);
  CHECK(interface->process.filter_position.offset == 0);
  CHECK(check_live_filter_view(interface, &devices));
cleanup:
  if (interface)
    clean_ncurses(interface, false);
  return failure == NULL;
}

static bool check_process_order(struct nvtop_interface *interface, struct list_head *devices, const int *expected,
                                unsigned count) {
  static char message[160];
  draw_gpu_info_ncurses(2, devices, interface);
  for (unsigned i = 0; i < count; ++i) {
    char line[32] = {0};
    int pid = -1;
    mvwinnstr(interface->process.process_win, i + 1, 0, line, sizeof(line) - 1);
    if (sscanf(line, "%d", &pid) != 1 || pid != expected[i]) {
      snprintf(message, sizeof(message), "Sort row %u: got PID %d, expected %d (primary=%u, descending=%u)", i, pid,
               expected[i], interface->options.process_sort_fields[0], interface->options.sort_descending_order);
      failure = message;
      return false;
    }
  }
  // No other process follows
  char line[32] = {0};
  int pid;
  mvwinnstr(interface->process.process_win, count + 1, 0, line, sizeof(line) - 1);
  if (sscanf(line, "%d", &pid) == 1) {
    snprintf(message, sizeof(message), "Sort row %u: got PID %d, expected none", count, pid);
    failure = message;
    return false;
  }
  return true;
}

static bool check_process_sorting(void) {
  struct nvtop_interface *interface = NULL;
  static char message[384]; // Room for a whole row of the window and the text around it
  CHECK(resize_terminal(40, 180));
  struct gpu_info gpus[2] = {0};
  struct gpu_process processes[8] = {0};
  LIST_HEAD(devices);
  const int pids[] = {410, 110, 310, 210, 800, 500, 700, 600};
  const unsigned values[] = {20, 10, 20, 0, 0, 40, 40, 0};
  const unsigned cpu[] = {30, 10, 10, 0, 0, 5, 40, 0};
  const double cpu_times[] = {10., 3661.25, 45.5, 0., 59.99, 0., 10000. * 3600. + 125., 0.};
  for (unsigned i = 0; i < 2; ++i) {
    initialize_gpu(&gpus[i], i, 0);
    gpus[i].processes = &processes[i * 4];
    gpus[i].processes_count = 4;
    list_add_tail(&gpus[i].list, &devices);
  }
  for (unsigned i = 0; i < 8; ++i) {
    struct gpu_process *process = &processes[i];
    process->pid = pids[i];
    process->type = gpu_process_compute;
    if (i == 3 || i == 7)
      continue; // Missing values must remain after valid zero values.
    SET_GPUINFO_PROCESS(process, gpu_memory_usage, (uint64_t)values[i] * 1024 * 1024);
    SET_GPUINFO_PROCESS(process, cpu_memory_res, (uint64_t)values[i] * 1024 * 1024);
    SET_GPUINFO_PROCESS(process, cpu_usage, cpu[i]);
    SET_GPUINFO_PROCESS(process, cpu_time, cpu_times[i]);
    SET_GPUINFO_PROCESS(process, elapsed_time, 2. * cpu_times[i] + 5.);
    SET_GPUINFO_PROCESS(process, gpu_usage, values[i]);
    SET_GPUINFO_PROCESS(process, encode_usage, values[i]);
    SET_GPUINFO_PROCESS(process, decode_usage, values[i]);
    SET_GPUINFO_PROCESS(process, user_name, values[i] >= 20 ? "beta" : "alpha");
    SET_GPUINFO_PROCESS(process, cmdline, values[i] >= 20 ? "beta" : "alpha");
  }
  nvtop_interface_option options = {0};
  alloc_interface_options_internals(NULL, 2, &devices, &options);
  options.hide_plots = true;
  options.hide_device_headers = true;
  options.process_fields_displayed = (1 << process_field_count) - 1;
  interface = initialize_curses(2, 2, 0, options);
  const int numeric_desc[] = {500, 700, 310, 410, 110, 800, 210, 600};
  const int numeric_asc[] = {800, 110, 310, 410, 500, 700, 210, 600};
  const enum process_field numeric_fields[] = {process_memory, process_cpu_mem_usage, process_gpu_rate, process_enc_rate,
                                             process_dec_rate};
  for (unsigned i = 0; i < ARRAY_SIZE(numeric_fields); ++i) {
    interface_set_process_sort(&interface->options, numeric_fields[i]);
    for (unsigned descending = 0; descending < 2; ++descending) {
      interface->options.sort_descending_order = descending;
      if (!check_process_order(interface, &devices, descending ? numeric_desc : numeric_asc, 8))
        goto cleanup;
    }
  }
  const int cpu_time_desc[] = {700, 110, 800, 310, 410, 500, 210, 600};
  const int cpu_time_asc[] = {500, 410, 310, 800, 110, 700, 210, 600};
  // The elapsed times follow the order of the CPU times
  const enum process_field time_fields[] = {process_cpu_time, process_elapsed_time};
  for (unsigned i = 0; i < ARRAY_SIZE(time_fields); ++i) {
    interface_set_process_sort(&interface->options, time_fields[i]);
    for (unsigned descending = 0; descending < 2; ++descending) {
      interface->options.sort_descending_order = descending;
      if (!check_process_order(interface, &devices, descending ? cpu_time_desc : cpu_time_asc, 8))
        goto cleanup;
    }
  }
  // CPU times are formatted like htop's TIME+ and missing values show N/A.
  interface_set_process_sort(&interface->options, process_pid);
  interface->options.sort_descending_order = false;
  draw_gpu_info_ncurses(2, &devices, interface);
  const struct {
    const char *time;
  } shown_times[] = {{" 1h01:01"}, {"N/A"}, {" 0:45.50"}, {" 0:10.00"},
                     {" 0:00.00"}, {"N/A"}, {"  1y051d"}, {" 0:59.99"}};
  {
    // The elapsed time of the first row, 2 * 3661.25 + 5 seconds, uses the
    // same format
    char line[256] = {0};
    mvwinnstr(interface->process.process_win, 1, 0, line, sizeof(line) - 1);
    if (!strstr(line, " 2h02:07")) {
      snprintf(message, sizeof(message), "Elapsed time row 0: expected 2h02:07 in %s", line);
      failure = message;
      goto cleanup;
    }
  }
  for (unsigned i = 0; i < ARRAY_SIZE(shown_times); ++i) {
    char line[256] = {0};
    mvwinnstr(interface->process.process_win, i + 1, 0, line, sizeof(line) - 1);
    if (!strstr(line, shown_times[i].time)) {
      snprintf(message, sizeof(message), "CPU time row %u: expected %s in %s", i, shown_times[i].time, line);
      failure = message;
      goto cleanup;
    }
  }
  // Each unit step of htop's format at its boundaries, up to the capped
  // maximum, drawn in two passes over the six processes with a CPU time.
  // Processes are drawn by PID, rows[] maps a process to its row.
  const unsigned rows[] = {3, 0, 2, 1, 7, 4, 6, 5};
  const struct {
    unsigned pass, process;
    double seconds;
    const char *time;
  } boundary_times[] = {{0, 0, 3599.99, "59:59.99"},
                        {0, 1, 3600., " 1h00:00"},
                        {0, 2, 100. * 3600. - 1., "99h59:59"},
                        {0, 4, 100. * 3600., "4d04h00m"},
                        {0, 5, 10. * 86400., "  10d00h"},
                        {0, 6, 365. * 86400., "  1y000d"},
                        {1, 0, 1000. * 365. * 86400. - 86400., "999y364d"},
                        {1, 1, 1000. * 365. * 86400., "   1000y"},
                        {1, 2, NVTOP_PROCESS_TIME_MAX_SECONDS * 2., "  31709y"},
                        {1, 4, -1., " 0:00.00"}};
  for (unsigned pass = 0; pass < 2; ++pass) {
    for (unsigned i = 0; i < ARRAY_SIZE(boundary_times); ++i)
      if (boundary_times[i].pass == pass)
        processes[boundary_times[i].process].cpu_time = boundary_times[i].seconds;
    draw_gpu_info_ncurses(2, &devices, interface);
    for (unsigned i = 0; i < ARRAY_SIZE(boundary_times); ++i) {
      if (boundary_times[i].pass != pass)
        continue;
      unsigned row = rows[boundary_times[i].process];
      char line[256] = {0};
      mvwinnstr(interface->process.process_win, row + 1, 0, line, sizeof(line) - 1);
      if (!strstr(line, boundary_times[i].time)) {
        snprintf(message, sizeof(message), "CPU time row %u: expected \"%s\" in %s", row, boundary_times[i].time, line);
        failure = message;
        goto cleanup;
      }
    }
  }
  const int cpu_desc[] = {700, 410, 110, 310, 500, 800, 210, 600};
  const int cpu_asc[] = {800, 500, 110, 310, 410, 700, 210, 600};
  const int names_desc[] = {310, 410, 500, 700, 110, 800, 210, 600};
  const int names_asc[] = {110, 800, 310, 410, 500, 700, 210, 600};
  const int pid_asc[] = {110, 210, 310, 410, 500, 600, 700, 800};
  const int pid_desc[] = {800, 700, 600, 500, 410, 310, 210, 110};
  const int gpu_desc[] = {500, 600, 700, 800, 110, 210, 310, 410};
  const struct {
    enum process_field field;
    const int *ascending, *descending;
  } fields[] = {{process_cpu_usage, cpu_asc, cpu_desc}, {process_user, names_asc, names_desc},
                {process_command, names_asc, names_desc}, {process_pid, pid_asc, pid_desc},
                {process_gpu_id, pid_asc, gpu_desc}, {process_type, pid_asc, pid_asc}};
  for (unsigned i = 0; i < ARRAY_SIZE(fields); ++i) {
    interface_set_process_sort(&interface->options, fields[i].field);
    for (unsigned descending = 0; descending < 2; ++descending) {
      interface->options.sort_descending_order = descending;
      if (!check_process_order(interface, &devices, descending ? fields[i].descending : fields[i].ascending, 8))
        goto cleanup;
    }
  }

  // Types sort unknown, idle, then video, graphic, compute, the pairs of
  // them and all three. Each type toggle hides its processes only, and a
  // process doing several kinds of work shows while any of them is shown.
  const enum gpu_process_type graphic_video = (enum gpu_process_type)(gpu_process_graphical | gpu_process_video);
  const enum gpu_process_type compute_video = (enum gpu_process_type)(gpu_process_compute | gpu_process_video);
  const enum gpu_process_type mixed_types[] = {gpu_process_all_work,          gpu_process_idle, gpu_process_graphical,
                                               gpu_process_unknown,           compute_video,    gpu_process_video,
                                               gpu_process_graphical_compute, graphic_video};
  for (unsigned i = 0; i < 8; ++i)
    processes[i].type = mixed_types[i];
  const int type_asc[] = {210, 110, 500, 310, 600, 800, 700, 410};
  const int type_desc[] = {410, 700, 800, 600, 310, 500, 110, 210};
  interface_set_process_sort(&interface->options, process_type);
  for (unsigned descending = 0; descending < 2; ++descending) {
    interface->options.sort_descending_order = descending;
    if (!check_process_order(interface, &devices, descending ? type_desc : type_asc, 8))
      goto cleanup;
  }
  // Graphic, then compute, then graphic and video
  processes[6].type = gpu_process_compute;
  const int compute_asc[] = {210, 110, 500, 310, 700, 600, 800, 410};
  interface->options.sort_descending_order = false;
  if (!check_process_order(interface, &devices, compute_asc, 8))
    goto cleanup;
  processes[6].type = gpu_process_graphical_compute;
  bool *toggles[] = {&interface->options.show_graphical_processes, &interface->options.show_compute_processes,
                     &interface->options.show_video_processes, &interface->options.show_idle_processes,
                     &interface->options.show_unknown_processes};
  const struct {
    unsigned hidden; // Bits of the toggles turned off
    int pids[8];
    unsigned count;
  } filters[] = {
      {1u << 0, {210, 110, 500, 600, 800, 700, 410}, 7}, {1u << 1, {210, 110, 500, 310, 600, 800, 700, 410}, 8},
      {1u << 2, {210, 110, 310, 600, 800, 700, 410}, 7}, {3u, {210, 110, 500, 600, 800, 410}, 6},
      {6u, {210, 110, 310, 600, 700, 410}, 6},           {7u, {210, 110}, 2},
      {1u << 3, {210, 500, 310, 600, 800, 700, 410}, 7}, {1u << 4, {110, 500, 310, 600, 800, 700, 410}, 7}};
  for (unsigned i = 0; i < ARRAY_SIZE(filters); ++i) {
    for (unsigned toggle = 0; toggle < ARRAY_SIZE(toggles); ++toggle)
      *toggles[toggle] = !(filters[i].hidden & (1u << toggle));
    if (!check_process_order(interface, &devices, filters[i].pids, filters[i].count))
      goto cleanup;
  }
  for (unsigned toggle = 0; toggle < ARRAY_SIZE(toggles); ++toggle)
    *toggles[toggle] = true;
  for (unsigned i = 0; i < 8; ++i)
    processes[i].type = gpu_process_compute;

  interface_set_process_sort(&interface->options, process_gpu_id);
  interface_toggle_process_sort(&interface->options, process_memory);
  const int grouped_desc[] = {500, 700, 800, 600, 310, 410, 110, 210};
  const int grouped_asc[] = {110, 310, 410, 210, 800, 500, 700, 600};
  for (unsigned descending = 0; descending < 2; ++descending) {
    interface->options.sort_descending_order = descending;
    if (!check_process_order(interface, &devices, descending ? grouped_desc : grouped_asc, 8))
      goto cleanup;
  }
  interface_toggle_process_sort(&interface->options, process_cpu_usage);
  const int triple_desc[] = {700, 500, 800, 600, 410, 310, 110, 210};
  for (unsigned descending = 0; descending < 2; ++descending) {
    interface->options.sort_descending_order = descending;
    if (!check_process_order(interface, &devices, descending ? triple_desc : grouped_asc, 8))
      goto cleanup;
  }

  // Use real setup navigation to append, remove, and renumber the keys.
  interface->options.process_fields_displayed = process_default_displayed_field();
  interface_set_process_sort(&interface->options, process_memory);
  interface_key(KEY_F(2), interface);
  for (unsigned i = 0; i < 3; ++i)
    interface_key(KEY_DOWN, interface);
  interface_key(KEY_RIGHT, interface);
  for (unsigned i = 0; i < 9; ++i) // Field Displayed
    interface_key(KEY_DOWN, interface);
  draw_gpu_info_ncurses(2, &devices, interface);
  interface_key(KEY_UP, interface); // Sort by
  draw_gpu_info_ncurses(2, &devices, interface);
  // Sort by lists the 10 fields displayed, then its hint: none of the 12 of
  // Field Displayed shows through the row between them
  char row_text[64] = {0};
  mvwinnstr(interface->setup_win.split[1], 11, 0, row_text, sizeof(row_text) - 1);
  for (char *c = row_text; *c; ++c)
    CHECK(*c == ' ');
  interface_key(KEY_RIGHT, interface);
  interface_key(KEY_DOWN, interface);
  interface_key(KEY_DOWN, interface); // Device Id
  interface_key('\n', interface);
  draw_gpu_info_ncurses(2, &devices, interface);
  char label[64] = {0};
  mvwinnstr(interface->setup_win.split[1], 3, 0, label, sizeof(label) - 1);
  CHECK(strstr(label, "[2] Device Id"));
  for (unsigned i = 0; i < 3; ++i)
    interface_key(KEY_DOWN, interface); // Device memory usage
  interface_key('\n', interface);
  draw_gpu_info_ncurses(2, &devices, interface);
  mvwinnstr(interface->setup_win.split[1], 3, 0, label, sizeof(label) - 1);
  CHECK(strstr(label, "[*] Device Id"));
  interface_key('\n', interface);
  draw_gpu_info_ncurses(2, &devices, interface);
  mvwinnstr(interface->setup_win.split[1], 6, 0, label, sizeof(label) - 1);
  CHECK(strstr(label, "[2] Device memory usage"));

  // + raises the key under the cursor, - lowers it, and the ends stay put.
  interface_key('+', interface);
  interface_key('+', interface);
  draw_gpu_info_ncurses(2, &devices, interface);
  mvwinnstr(interface->setup_win.split[1], 6, 0, label, sizeof(label) - 1);
  CHECK(strstr(label, "[1] Device memory usage"));
  mvwinnstr(interface->setup_win.split[1], 3, 0, label, sizeof(label) - 1);
  CHECK(strstr(label, "[2] Device Id"));
  char bar[256] = {0};
  mvwinnstr(interface->shortcut_window, 0, 0, bar, sizeof(bar) - 1);
  CHECK(strstr(bar, "+/-: Raise/Lower Priority"));
  interface_key('-', interface);
  interface_key('-', interface);
  CHECK(interface->options.process_sort_fields[0] == process_gpu_id);
  CHECK(interface->options.process_sort_fields[1] == process_memory);

  // Two-digit priority markers must fit and keep the label aligned.
  interface->options.process_fields_displayed = (1 << process_field_count) - 1;
  interface_set_process_sort(&interface->options, process_pid);
  for (enum process_field field = process_user; field < process_field_count; ++field)
    interface_toggle_process_sort(&interface->options, field);
  draw_gpu_info_ncurses(2, &devices, interface);
  mvwinnstr(interface->setup_win.split[1], 13, 0, label, sizeof(label) - 1);
  CHECK(strstr(label, "[13] Command"));
  interface_key(27, interface);
  draw_gpu_info_ncurses(2, &devices, interface);
  interface_key(KEY_F(6), interface);
  for (unsigned i = 0; i < 3; ++i)
    interface_key(KEY_DOWN, interface); // F6's Device Id replaces all keys.
  interface_key('\n', interface);
  CHECK(interface->options.process_sort_count == 1);
  CHECK(interface->options.process_sort_fields[0] == process_gpu_id);
cleanup:
  if (interface)
    clean_ncurses(interface, false);
  return failure == NULL;
}

// The hostname shows at the end of the shortcut bar once chosen in the setup
// window, which is saved on exit. A replay always shows its label.
static bool check_show_hostname(void) {
  struct nvtop_interface *interface = NULL;
  char config_path[] = "/tmp/nvtop-show-hostname-XXXXXX";
  int config_fd = mkstemp(config_path);
  CHECK(config_fd >= 0);
  close(config_fd);
  config_fd = -1;
  CHECK(resize_terminal(52, 180));
  struct gpu_info gpu = {0};
  initialize_gpu(&gpu, 0, 0);
  LIST_HEAD(devices);
  list_add_tail(&gpu.list, &devices);
  nvtop_interface_option options = {0};
  alloc_interface_options_internals(config_path, 1, &devices, &options);
  options.gpu_specific_opts[0].to_draw = plot_default_draw_info();
  CHECK(!options.show_hostname);
  interface = initialize_curses(1, 1, 0, options);
  char line[256] = {0};
  draw_gpu_info_ncurses(1, &devices, interface);
  mvwinnstr(interface->shortcut_window, 0, 0, line, sizeof(line) - 1);
  CHECK(!strstr(line, "@runtime-host"));
  // F2, General, Show the hostname
  interface_key(KEY_F(2), interface);
  interface_key(KEY_RIGHT, interface);
  for (unsigned i = 0; i < 5; ++i)
    interface_key(KEY_DOWN, interface);
  interface_key('\n', interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  mvwinnstr(interface->setup_win.single, 6, 0, line, sizeof(line) - 1);
  CHECK(strstr(line, "Show the hostname") && line[1] != ' ');
  CHECK(interface->options.show_hostname);
  interface_key(KEY_F(2), interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  mvwinnstr(interface->shortcut_window, 0, 0, line, sizeof(line) - 1);
  CHECK(strstr(line, "@runtime-host"));
  // Hidden again, but for the label of a replay
  interface_toggle_show_hostname(interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  mvwinnstr(interface->shortcut_window, 0, 0, line, sizeof(line) - 1);
  CHECK(!strstr(line, "@runtime-host"));
  interface_set_shortcut_bar_label("replaying @other-host");
  draw_gpu_info_ncurses(1, &devices, interface);
  mvwinnstr(interface->shortcut_window, 0, 0, line, sizeof(line) - 1);
  CHECK(strstr(line, "replaying @other-host"));
cleanup:
  if (interface)
    clean_ncurses(interface, false);
  if (config_fd >= 0)
    close(config_fd);
  unlink(config_path);
  return failure == NULL;
}

// Turns of the wheel handled one after the other, before the list is drawn
// again, as replay mode does: the selection stops at the last process. Only
// with the wheel down, which version 1 of the ncurses mouse lacks.
#ifdef BUTTON5_PRESSED
static bool check_wheel_without_redraw(void) {
  struct nvtop_interface *interface = NULL;
  CHECK(resize_terminal(40, 180));
  struct gpu_info gpus[2] = {0};
  struct gpu_process processes[8] = {0};
  LIST_HEAD(devices);
  for (unsigned i = 0; i < 2; ++i) {
    initialize_gpu(&gpus[i], i, 0);
    gpus[i].processes = &processes[i * 4];
    gpus[i].processes_count = 4;
    list_add_tail(&gpus[i].list, &devices);
  }
  for (unsigned i = 0; i < 8; ++i) {
    processes[i].pid = 100 + i;
    processes[i].type = gpu_process_compute;
  }
  nvtop_interface_option options = {0};
  alloc_interface_options_internals(NULL, 2, &devices, &options);
  options.hide_plots = true;
  options.hide_device_headers = true;
  options.process_fields_displayed = process_default_displayed_field();
  interface = initialize_curses(2, 2, 0, options);
  draw_gpu_info_ncurses(2, &devices, interface);
  CHECK(interface->process.displayed_count == 8 && interface->process.selected_row == 0);
  // The resizes of the checks before, never read, leave no room for the events
  flushinp();
  WINDOW *list = interface->process.process_win;
  MEVENT event = {.y = getbegy(list) + 2, .x = getbegx(list) + 2, .bstate = BUTTON5_PRESSED};
  for (unsigned i = 0; i < 3; ++i)
    CHECK(ungetmouse(&event) == OK);
  event.bstate = BUTTON4_PRESSED;
  CHECK(ungetmouse(&event) == OK);
  for (unsigned i = 0; i < 4; ++i)
    CHECK(interface_mouse_event(interface) == ERR);
  CHECK(interface->process.selected_row == 4);
cleanup:
  if (interface)
    clean_ncurses(interface, false);
  return failure == NULL;
}
#endif

// A double-click in the signal window only selects: the signal is sent with
// Enter or its shortcut, as two delayed clicks could look like a double-click.
static bool check_no_signal_on_double_click(void) {
  struct nvtop_interface *interface = NULL;
  CHECK(resize_terminal(40, 180));
  struct gpu_info gpu = {0};
  struct gpu_process processes[2] = {0};
  LIST_HEAD(devices);
  initialize_gpu(&gpu, 0, 0);
  gpu.processes = processes;
  gpu.processes_count = 2;
  list_add_tail(&gpu.list, &devices);
  // Beyond Linux's PID range: no process is ever signaled
  for (unsigned i = 0; i < 2; ++i) {
    processes[i].pid = 900000000 + i;
    processes[i].type = gpu_process_compute;
  }
  nvtop_interface_option options = {0};
  alloc_interface_options_internals(NULL, 1, &devices, &options);
  options.hide_plots = true;
  options.hide_device_headers = true;
  options.process_fields_displayed = process_default_displayed_field();
  interface = initialize_curses(1, 1, 0, options);
  draw_gpu_info_ncurses(1, &devices, interface);
  interface_key(KEY_F(9), interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(interface->process.option_window.state == nvtop_option_state_kill);
  flushinp();
  // The row of SIGHUP, after the title and Cancel
  WINDOW *signals = interface->process.option_window.option_win;
  MEVENT event = {.y = getbegy(signals) + 2, .x = getbegx(signals) + 1, .bstate = BUTTON1_PRESSED};
  CHECK(ungetmouse(&event) == OK && ungetmouse(&event) == OK);
  CHECK(interface_mouse_event(interface) == ERR && interface_mouse_event(interface) == ERR);
  CHECK(interface->process.option_window.state == nvtop_option_state_kill);
  CHECK(interface->process.option_window.selected_row == 1);
cleanup:
  if (interface)
    clean_ncurses(interface, false);
  return failure == NULL;
}

// A click elsewhere on the bar breaks the double-click guard: a later click
// on the same shortcut acts again instead of being ignored.
static bool check_click_elsewhere_resets_shortcut_double_click(void) {
  struct nvtop_interface *interface = NULL;
  CHECK(resize_terminal(40, 180));
  struct gpu_info gpu = {0};
  struct gpu_process processes[2] = {0};
  LIST_HEAD(devices);
  initialize_gpu(&gpu, 0, 0);
  gpu.processes = processes;
  gpu.processes_count = 2;
  list_add_tail(&gpu.list, &devices);
  for (unsigned i = 0; i < 2; ++i) {
    processes[i].pid = 100 + i;
    processes[i].type = gpu_process_compute;
  }
  nvtop_interface_option options = {0};
  alloc_interface_options_internals(NULL, 1, &devices, &options);
  options.hide_plots = true;
  options.hide_device_headers = true;
  options.process_fields_displayed = process_default_displayed_field();
  interface = initialize_curses(1, 1, 0, options);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(interface->shortcut_regions.count > 0);
  int col = -1;
  for (unsigned i = 0; i < interface->shortcut_regions.count; ++i)
    if (interface->shortcut_regions.regions[i].key == KEY_F(4)) {
      col = interface->shortcut_regions.regions[i].start;
      break;
    }
  CHECK(col >= 0);
  flushinp();
  WINDOW *bar = interface->shortcut_window;
  MEVENT click_shortcut = {.y = getbegy(bar), .x = getbegx(bar) + col, .bstate = BUTTON1_PRESSED};
  CHECK(ungetmouse(&click_shortcut) == OK);
  CHECK(interface_mouse_event(interface) == KEY_F(4));
  WINDOW *list = interface->process.process_win;
  MEVENT click_list = {.y = getbegy(list) + 1, .x = getbegx(list) + 2, .bstate = BUTTON1_PRESSED};
  CHECK(ungetmouse(&click_list) == OK);
  CHECK(interface_mouse_event(interface) == ERR);
  CHECK(ungetmouse(&click_shortcut) == OK);
  CHECK(interface_mouse_event(interface) == KEY_F(4));
cleanup:
  if (interface)
    clean_ncurses(interface, false);
  return failure == NULL;
}

// The probe detects the queue order, and next_mouse_event honors both possible
// orders, whichever this ncurses returns.
#ifdef BUTTON5_PRESSED
static bool check_mouse_event_order_both_ways(void) {
  struct nvtop_interface *interface = NULL;
  // What the probe finds, restored after the orders forced here
  enum mouse_event_order actual = interface_mouse_event_order();
  CHECK(resize_terminal(40, 180));
  struct gpu_info gpus[2] = {0};
  struct gpu_process processes[8] = {0};
  LIST_HEAD(devices);
  for (unsigned i = 0; i < 2; ++i) {
    initialize_gpu(&gpus[i], i, 0);
    gpus[i].processes = &processes[i * 4];
    gpus[i].processes_count = 4;
    list_add_tail(&gpus[i].list, &devices);
  }
  for (unsigned i = 0; i < 8; ++i) {
    processes[i].pid = 100 + i;
    processes[i].type = gpu_process_compute;
  }
  nvtop_interface_option options = {0};
  alloc_interface_options_internals(NULL, 2, &devices, &options);
  options.hide_plots = true;
  options.hide_device_headers = true;
  options.process_fields_displayed = process_default_displayed_field();
  interface = initialize_curses(2, 2, 0, options);
  draw_gpu_info_ncurses(2, &devices, interface);
  actual = interface_mouse_event_order();
  CHECK(actual == mouse_event_order_newest_first || actual == mouse_event_order_oldest_first);
  const enum mouse_event_order orders[] = {mouse_event_order_newest_first, mouse_event_order_oldest_first};
  for (unsigned o = 0; o < ARRAY_SIZE(orders); ++o) {
    interface_set_mouse_event_order(orders[o]);
    interface->process.selected_row = 0;
    interface->process.offset = 0;
    flushinp();
    WINDOW *list = interface->process.process_win;
    MEVENT event = {.y = getbegy(list) + 2, .x = getbegx(list) + 2, .bstate = BUTTON5_PRESSED};
    for (unsigned i = 0; i < 3; ++i)
      CHECK(ungetmouse(&event) == OK);
    event.bstate = BUTTON4_PRESSED;
    CHECK(ungetmouse(&event) == OK);
    for (unsigned i = 0; i < 4; ++i)
      CHECK(interface_mouse_event(interface) == ERR);
    // Chronological order ends on the fourth row; reversed order on the seventh
    CHECK(interface->process.selected_row == (orders[o] == actual ? 4 : 7));
  }
cleanup:
  interface_set_mouse_event_order(actual);
  if (interface)
    clean_ncurses(interface, false);
  return failure == NULL;
}
#endif

// The mouse is on by default. Turned off in the setup window, saving keeps it;
// turned off for the run, as --no-mouse does, it is not saved.
static bool check_mouse_support_saved(void) {
  char config_path[] = "/tmp/nvtop-mouse-support-XXXXXX";
  int config_fd = mkstemp(config_path);
  CHECK(config_fd >= 0);
  close(config_fd);
  struct gpu_info gpu = {0};
  initialize_gpu(&gpu, 0, 0);
  LIST_HEAD(devices);
  list_add_tail(&gpu.list, &devices);
  nvtop_interface_option options = {0}, loaded = {0};
  alloc_interface_options_internals(config_path, 1, &devices, &options);
  alloc_interface_options_internals(config_path, 1, &devices, &loaded);
  CHECK(options.mouse_support);
  interface_options_keep_configuration(1, &options);
  options.mouse_support = false;
  interface_options_keep_command_line(1, &options);
  // Nothing else changed: the configuration is left as it was
  CHECK(save_interface_options_to_config_file(1, &options));
  struct stat config_stat;
  CHECK(stat(config_path, &config_stat) == 0 && config_stat.st_size == 0);
  // Turned on then off again in the setup window, it is saved off
  for (unsigned i = 0; i < 2; ++i) {
    nvtop_interface_option before = interface_options_before_setup_change(1, &options);
    options.mouse_support = !options.mouse_support;
    interface_options_note_setup_change(1, &before, &options);
  }
  CHECK(save_interface_options_to_config_file(1, &options));
  CHECK(load_interface_options_from_config_file(1, &loaded));
  CHECK(!loaded.mouse_support);
cleanup:
  free_interface_options_internals(&options);
  free_interface_options_internals(&loaded);
  unlink(config_path);
  return failure == NULL;
}

static bool window_has_text(WINDOW *window, const char *text) {
  char line[256];
  for (int row = 0; row < getmaxy(window); ++row) {
    mvwinnstr(window, row, 0, line, sizeof(line) - 1);
    if (strstr(line, text))
      return true;
  }
  return false;
}

static bool check_help(bool color) {
  struct nvtop_interface *interface = NULL;
  struct gpu_info gpu = {0};
  LIST_HEAD(devices);
  initialize_gpu(&gpu, 0, 0);
  list_add_tail(&gpu.list, &devices);
  nvtop_interface_option options = {0};
  CHECK(resize_terminal(24, 80));
  alloc_interface_options_internals(NULL, 1, &devices, &options);
  options.use_color = color;
  options.process_fields_displayed = process_default_displayed_field();
  options.gpu_specific_opts[0].to_draw = plot_default_draw_info();
  interface = initialize_curses(1, 1, interface_largest_gpu_name(&devices), options);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(window_has_text(interface->shortcut_window, "F1: Help"));
  char before[81], restored[81];
  mvwinnstr(curscr, 0, 0, before, sizeof(before) - 1);
  interface->process.selected_row = 3;
  interface->process.offset_column = 8;
  snprintf(interface->process.filter, sizeof(interface->process.filter), "kept-query");
  bool descending = interface->options.sort_descending_order;
  CHECK(interface_dispatch_key(KEY_F(1), interface, 0) == interface_input_handled);
  CHECK(interface->help_visible && !interface_can_add_devices(interface));
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(window_has_text(stdscr, "nvtop "));
  CHECK(window_has_text(stdscr, NVTOP_COPYRIGHT));
  CHECK(window_has_text(stdscr, "man nvtop"));
  CHECK(window_has_text(stdscr, "Process tree"));
  CHECK(window_has_text(stdscr, " graphics, "));
  if (!color)
    CHECK((mvwinch(stdscr, 0, 2) & A_COLOR) == 0);
  CHECK(interface->help_max_offset > 0);
  CHECK(window_has_text(stdscr, "Any other key: return"));
  // Scroll keys, the wheel and the PgUp/PgDn shortcuts keep help open.
  CHECK(interface_dispatch_key(KEY_NPAGE, interface, 0) == interface_input_handled);
  CHECK(interface->help_offset > 0);
  CHECK(interface_dispatch_key(KEY_END, interface, 0) == interface_input_handled);
  CHECK(interface->help_offset == interface->help_max_offset);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(window_has_text(stdscr, "Shift+drag"));
  CHECK(interface_dispatch_key(KEY_HOME, interface, 0) == interface_input_handled);
  CHECK(interface->help_offset == 0);
  CHECK(interface_dispatch_key('j', interface, 0) == interface_input_handled);
  CHECK(interface_dispatch_key(KEY_UP, interface, 0) == interface_input_handled);
  CHECK(interface->help_visible && interface->help_offset == 0);
  MEVENT wheel = {.y = 5, .x = 5, .bstate = BUTTON4_PRESSED};
  CHECK(ungetmouse(&wheel) == OK);
  CHECK(interface_decode_key(KEY_MOUSE, interface) == KEY_UP);
  draw_gpu_info_ncurses(1, &devices, interface);
  MEVENT page_up = {.y = getbegy(interface->shortcut_window),
                    .x = getbegx(interface->shortcut_window) + 13,
                    .bstate = BUTTON1_PRESSED};
  CHECK(ungetmouse(&page_up) == OK);
  CHECK(interface_decode_key(KEY_MOUSE, interface) == KEY_PPAGE);
  // A quick second click pages again: the double-click guard is for toggles
  CHECK(ungetmouse(&page_up) == OK);
  CHECK(interface_decode_key(KEY_MOUSE, interface) == KEY_PPAGE);
  // Any other key or click closes help and does nothing else.
  const int closing_keys[] = {'+', KEY_F(9), KEY_F(10), ' ', 'x'};
  for (unsigned i = 0; i < sizeof(closing_keys) / sizeof(*closing_keys); ++i) {
    CHECK(interface_dispatch_key(closing_keys[i], interface, interface_input_allow_signal) ==
          interface_input_handled);
    CHECK(!interface->help_visible);
    CHECK(interface->options.sort_descending_order == descending);
    CHECK(interface->process.option_window.state == nvtop_option_state_hidden);
    // Reopened before the next draw, help still restores the monitor
    CHECK(interface_dispatch_key('?', interface, 0) == interface_input_handled);
    CHECK(interface->help_visible);
  }
  MEVENT click = {.y = 5, .x = 5, .bstate = BUTTON1_PRESSED};
  CHECK(ungetmouse(&click) == OK);
  CHECK(interface_dispatch_key(interface_decode_key(KEY_MOUSE, interface), interface, 0) == interface_input_handled);
  CHECK(!interface->help_visible);
  CHECK(interface->process.selected_row == 3);
  CHECK(interface_dispatch_key(KEY_F(1), interface, 0) == interface_input_handled);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(interface_dispatch_key('q', interface, 0) == interface_input_handled);
  CHECK(!interface->help_visible && interface_can_add_devices(interface));
  CHECK(interface->process.selected_row == 3 && interface->process.offset_column == 8);
  CHECK(strcmp(interface->process.filter, "kept-query") == 0);
  mvwinnstr(stdscr, 0, 0, restored, sizeof(restored) - 1);
  CHECK(strcmp(before, restored) == 0);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(window_has_text(interface->shortcut_window, "F1: Help"));

  // Text editors retain their keys, and help opened from setup returns there.
  interface_key('/', interface);
  CHECK(interface_dispatch_key('?', interface, 0) == interface_input_handled);
  CHECK(!interface->help_visible);
  CHECK(strcmp(interface->process.filter, "kept-query?") == 0);
  interface_key('\n', interface);
  interface_key(KEY_F(2), interface);
  interface->setup_win.selected_section = setup_chart_selected;
  draw_gpu_info_ncurses(1, &devices, interface);
  interface_key(KEY_F(1), interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(interface->help_visible);
  CHECK(interface_dispatch_key(27, interface, 0) == interface_input_handled);
  CHECK(!interface->help_visible && interface->setup_win.visible);
  CHECK(interface->setup_win.selected_section == setup_chart_selected);
  // Help opened over setup with a relayout pending, or resized, leaves no text behind
  for (unsigned resize = 0; resize < 2; ++resize) {
    if (!resize)
      interface->relayout_pending = true;
    interface_key(KEY_F(1), interface);
    draw_gpu_info_ncurses(1, &devices, interface);
    CHECK(window_has_text(curscr, "Process tree"));
    if (resize) {
      CHECK(resize_terminal(30, 100));
      CHECK(interface_dispatch_key(KEY_RESIZE, interface, 0) == interface_input_handled);
      draw_gpu_info_ncurses(1, &devices, interface);
    }
    CHECK(interface_dispatch_key(27, interface, 0) == interface_input_handled);
    CHECK(!interface->help_visible && interface->setup_win.visible);
    draw_gpu_info_ncurses(1, &devices, interface);
    CHECK(!window_has_text(curscr, "Process tree"));
    CHECK(!window_has_text(curscr, "Any other key"));
  }
  CHECK(resize_terminal(24, 80));
  CHECK(interface_dispatch_key(KEY_RESIZE, interface, 0) == interface_input_handled);
  interface_key(KEY_F(2), interface);
  draw_gpu_info_ncurses(1, &devices, interface);

  // Changing column layout or using a tiny terminal keeps help and its scroll bounds valid.
  const unsigned sizes[][2] = {{48, 140}, {12, 40}, {8, 12}, {24, 80}};
  interface_key('?', interface);
  for (unsigned i = 0; i < sizeof(sizes) / sizeof(*sizes); ++i) {
    CHECK(resize_terminal(sizes[i][0], sizes[i][1]));
    CHECK(interface_dispatch_key(KEY_RESIZE, interface, 0) == interface_input_handled);
    draw_gpu_info_ncurses(1, &devices, interface);
    CHECK(interface->help_visible);
    CHECK(interface->help_offset <= interface->help_max_offset);
    interface_key(KEY_END, interface);
    draw_gpu_info_ncurses(1, &devices, interface);
    CHECK(interface->help_offset == interface->help_max_offset);
  }
  CHECK(interface_dispatch_key('\n', interface, 0) == interface_input_handled);
  CHECK(!interface->help_visible && interface->relayout_pending);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(!interface->relayout_pending);
  CHECK(window_has_text(interface->shortcut_window, "F1: Help"));
  CHECK(interface_dispatch_key('q', interface, 0) == interface_input_quit);
cleanup:
  if (interface)
    clean_ncurses(interface, false);
  return failure == NULL;
}

// The bottom row of the screen, as the terminal shows it
static void screen_bottom_row(char *line, size_t size) {
  memset(line, 0, size);
  mvwinnstr(curscr, getmaxy(stdscr) - 1, 0, line, (int)size - 1);
}

static bool reaches_bottom(WINDOW *window, int rows) { return getbegy(window) + getmaxy(window) == rows; }

// The main function bar can be hidden in F2, General: its row goes to the
// windows above. Setup, the filter prompt and the process menus draw it over
// that row while they are open, every frame, and the windows below are a row
// shorter meanwhile.
static bool check_hide_function_bar(void) {
  enum { rows = 40, process_count = 50 };
  struct nvtop_interface *interface = NULL;
  CHECK(resize_terminal(rows, 160));
  struct gpu_info gpu = {0};
  initialize_gpu(&gpu, 0, 0);
  struct gpu_process processes[process_count] = {0};
  for (unsigned i = 0; i < process_count; ++i) {
    processes[i].pid = 900000000 + i;
    processes[i].type = gpu_process_compute;
  }
  gpu.processes = processes;
  gpu.processes_count = process_count;
  LIST_HEAD(devices);
  list_add_tail(&gpu.list, &devices);
  nvtop_interface_option options = {0};
  alloc_interface_options_internals(NULL, 1, &devices, &options);
  options.process_fields_displayed = process_default_displayed_field();
  options.gpu_specific_opts[0].to_draw = plot_default_draw_info();
  CHECK(!options.hide_function_bar);
  interface = initialize_curses(1, 1, 0, options);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(interface_shortcut_bar_visible(interface));
  CHECK(reaches_bottom(interface->process.process_win, rows - 1));
  char line[256];

  // F2, General, Hide main function bar
  interface_key(KEY_F(2), interface);
  interface_key(KEY_RIGHT, interface);
  for (unsigned i = 0; i < 7; ++i)
    interface_key(KEY_DOWN, interface);
  interface_key('\n', interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  memset(line, 0, sizeof(line));
  mvwinnstr(interface->setup_win.single, 8, 0, line, sizeof(line) - 1);
  CHECK(strstr(line, "Hide main function bar") && line[1] != ' ');
  CHECK(interface->options.hide_function_bar);
  interface_key(KEY_F(2), interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(!interface_shortcut_bar_visible(interface));
  CHECK(reaches_bottom(interface->process.process_win, rows));
  screen_bottom_row(line, sizeof(line));
  CHECK(!strstr(line, "Help") && strstr(line, "900000"));

  // Setup draws the bar over the row, above its own windows
  interface_key(KEY_F(2), interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(interface_shortcut_bar_visible(interface));
  CHECK(reaches_bottom(interface->setup_win.clean_space, rows - 1));
  screen_bottom_row(line, sizeof(line));
  CHECK(strstr(line, "ESC"));
  interface_key(27, interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(!interface_shortcut_bar_visible(interface));
  screen_bottom_row(line, sizeof(line));
  CHECK(!strstr(line, "ESC"));

  // The filter prompt, the sort and the kill menus: the bar stays over the list as it is
  // drawn again, and the list gets the row back once they close
  static const int menu_keys[] = {KEY_F(4), KEY_F(6), KEY_F(9)};
  static const char *menu_text[] = {"Filter: ", "Enter: Sort", "Enter: Send"};
  for (unsigned i = 0; i < ARRAY_SIZE(menu_keys); ++i) {
    interface_key(menu_keys[i], interface);
    for (unsigned frame = 0; frame < 2; ++frame) {
      draw_gpu_info_ncurses(1, &devices, interface);
      CHECK(interface_shortcut_bar_visible(interface));
      CHECK(reaches_bottom(interface->process.process_win, rows - 1));
      CHECK(reaches_bottom(interface->process.option_window.option_win, rows - 1));
      screen_bottom_row(line, sizeof(line));
      CHECK(strstr(line, menu_text[i]));
    }
    interface_key(27, interface);
    draw_gpu_info_ncurses(1, &devices, interface);
    CHECK(!interface_shortcut_bar_visible(interface));
    CHECK(reaches_bottom(interface->process.process_win, rows));
    CHECK(reaches_bottom(interface->process.option_window.option_win, rows));
    screen_bottom_row(line, sizeof(line));
    CHECK(!strstr(line, menu_text[i]) && strstr(line, "900000"));
  }

  // The hostname shows on the bar drawn over the row
  interface->options.show_hostname = interface->applied_options.show_hostname = true;
  interface_key(KEY_F(6), interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  screen_bottom_row(line, sizeof(line));
  CHECK(strstr(line, "@runtime-host"));
  interface_key(27, interface);

  // Help has its own bar, and leaves the row to the list once closed
  interface_key(KEY_F(1), interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  screen_bottom_row(line, sizeof(line));
  CHECK(strstr(line, "Close"));
  interface_key('x', interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(!interface_shortcut_bar_visible(interface));
  screen_bottom_row(line, sizeof(line));
  CHECK(!strstr(line, "Close") && strstr(line, "900000"));

  // A resize keeps the row given, the filter prompt open over it
  interface_key('/', interface);
  CHECK(resize_terminal(rows - 4, 160));
  update_window_size_to_terminal_size(interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(interface_is_typing_filter(interface));
  CHECK(reaches_bottom(interface->process.process_win, rows - 5));
  screen_bottom_row(line, sizeof(line));
  CHECK(strstr(line, "Filter: "));
  interface_key(27, interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(reaches_bottom(interface->process.process_win, rows - 4));
cleanup:
  if (interface)
    clean_ncurses(interface, false);
  return failure == NULL;
}

// What is selected stays above the bar drawn over the list, and a click on
// the row of a hidden bar goes to the list
static bool check_hidden_bar_keeps_selection_visible(void) {
  enum { rows = 8, process_count = 12 };
  struct nvtop_interface *interface = NULL;
  CHECK(resize_terminal(rows, 80));
  struct gpu_info gpu = {0};
  initialize_gpu(&gpu, 0, 0);
  struct gpu_process processes[process_count] = {0};
  for (unsigned i = 0; i < process_count; ++i) {
    processes[i].pid = 900000000 + i;
    processes[i].type = gpu_process_compute;
  }
  gpu.processes = processes;
  gpu.processes_count = process_count;
  LIST_HEAD(devices);
  list_add_tail(&gpu.list, &devices);
  nvtop_interface_option options = {0};
  alloc_interface_options_internals(NULL, 1, &devices, &options);
  options.hide_device_headers = true;
  options.hide_plots = true;
  options.hide_function_bar = true;
  options.process_fields_displayed = process_default_displayed_field();
  interface = initialize_curses(1, 1, 0, options);
  draw_gpu_info_ncurses(1, &devices, interface);
  struct process_window *process = &interface->process;
  CHECK(reaches_bottom(process->process_win, rows));

  // A click on the bottom row selects the process shown there
  flushinp();
  MEVENT click = {.y = rows - 1, .x = 0, .bstate = BUTTON1_PRESSED};
  CHECK(ungetmouse(&click) == OK);
  CHECK(interface_mouse_event(interface) != KEY_F(1));
  // Below the header of the list
  const unsigned bottom_process = rows - 1 - getbegy(process->process_win) - 1;
  CHECK(process->selected_row == bottom_process);

  // The filter prompt takes that row: the selection scrolls above the bar
  interface_key('/', interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(process->selected_row == bottom_process);
  CHECK(process->selected_row - process->offset < (unsigned)getmaxy(process->process_win) - 1);
  CHECK(getbegy(process->process_win) + 1 + (int)(process->selected_row - process->offset) < rows - 1);
  interface_key(27, interface);
  draw_gpu_info_ncurses(1, &devices, interface);

  // The last signal of the kill menu is shown above the bar
  interface_key(KEY_F(9), interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  for (unsigned i = 0; i < 64; ++i)
    interface_key(KEY_DOWN, interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  struct option_window *menu = &process->option_window;
  CHECK(menu->selected_row > 0);
  CHECK(menu->selected_row - menu->offset < (unsigned)getmaxy(menu->option_win) - 1);
  CHECK(reaches_bottom(menu->option_win, rows - 1));
  interface_key(27, interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(reaches_bottom(process->process_win, rows));
cleanup:
  if (interface)
    clean_ncurses(interface, false);
  return failure == NULL;
}

// Without the process list, F6 and F9 do nothing, as F4 and as the bar that
// leaves them out, whether the bar is hidden or not
static bool check_menus_need_the_process_list(void) {
  struct nvtop_interface *interface = NULL;
  CHECK(resize_terminal(40, 160));
  struct gpu_info gpu = {0};
  initialize_gpu(&gpu, 0, 0);
  struct gpu_process processes[2] = {0};
  for (unsigned i = 0; i < 2; ++i) {
    processes[i].pid = 900000000 + i;
    processes[i].type = gpu_process_compute;
  }
  gpu.processes = processes;
  gpu.processes_count = 2;
  LIST_HEAD(devices);
  list_add_tail(&gpu.list, &devices);
  nvtop_interface_option options = {0};
  alloc_interface_options_internals(NULL, 1, &devices, &options);
  options.process_fields_displayed = process_default_displayed_field();
  options.gpu_specific_opts[0].to_draw = plot_default_draw_info();
  interface = initialize_curses(1, 1, 0, options);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(interface->process.selected_pid > 0);
  interface->options.hide_processes_list = interface->applied_options.hide_processes_list = true;
  static const int menu_keys[] = {KEY_F(4), KEY_F(6), KEY_F(9)};
  for (unsigned bar_hidden = 0; bar_hidden < 2; ++bar_hidden) {
    interface->options.hide_function_bar = bar_hidden;
    update_window_size_to_terminal_size(interface);
    draw_gpu_info_ncurses(1, &devices, interface);
    for (unsigned i = 0; i < ARRAY_SIZE(menu_keys); ++i) {
      interface_key(menu_keys[i], interface);
      CHECK(interface->process.option_window.state == nvtop_option_state_hidden);
      draw_gpu_info_ncurses(1, &devices, interface);
      CHECK(interface_shortcut_bar_visible(interface) == !bar_hidden);
    }
    // Nor does the bar offer them
    if (!bar_hidden) {
      char line[256];
      screen_bottom_row(line, sizeof(line));
      CHECK(strstr(line, "Setup") && !strstr(line, "Filter") && !strstr(line, "Sort") && !strstr(line, "Kill"));
    }
  }
cleanup:
  if (interface)
    clean_ncurses(interface, false);
  return failure == NULL;
}

static struct nvtop_interface *init_process_only_interface(struct gpu_info *gpu, struct gpu_process *processes,
                                                           unsigned count, struct list_head *devices) {
  initialize_gpu(gpu, 0, 0);
  for (unsigned i = 0; i < count; ++i) {
    processes[i].pid = 900000000 + i;
    processes[i].type = gpu_process_compute;
  }
  gpu->processes = processes;
  gpu->processes_count = count;
  list_add_tail(&gpu->list, devices);
  nvtop_interface_option options = {0};
  alloc_interface_options_internals(NULL, 1, devices, &options);
  options.hide_device_headers = true;
  options.hide_plots = true;
  options.hide_function_bar = true;
  options.process_fields_displayed = process_default_displayed_field();
  return initialize_curses(1, 1, 0, options);
}

// A double-click on a shortcut that hides the bar: the second click lands on
// the row the bar gave back and is ignored, as on the bar. The next one, as
// quick, selects the process there again.
static bool check_hidden_bar_double_click(void) {
  enum { rows = 8, process_count = 12 };
  struct nvtop_interface *interface = NULL;
  CHECK(resize_terminal(rows, 80));
  struct gpu_info gpu = {0};
  struct gpu_process processes[process_count] = {0};
  LIST_HEAD(devices);
  interface = init_process_only_interface(&gpu, processes, process_count, &devices);
  draw_gpu_info_ncurses(1, &devices, interface);
  interface_key(KEY_F(6), interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(interface_shortcut_bar_visible(interface));
  int col = -1;
  for (unsigned i = 0; i < interface->shortcut_regions.count; ++i)
    if (interface->shortcut_regions.regions[i].key == 27) {
      col = interface->shortcut_regions.regions[i].start;
      break;
    }
  CHECK(col >= 0);
  flushinp();
  MEVENT click = {.y = rows - 1, .x = col, .bstate = BUTTON1_PRESSED};
  CHECK(ungetmouse(&click) == OK);
  int key = interface_mouse_event(interface);
  CHECK(key == 27);
  interface_key(key, interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(!interface_shortcut_bar_visible(interface));
  CHECK(interface->process.selected_row == 0);
  CHECK(ungetmouse(&click) == OK);
  CHECK(interface_mouse_event(interface) == ERR);
  CHECK(interface->process.selected_row == 0);
  CHECK(ungetmouse(&click) == OK);
  interface_mouse_event(interface);
  CHECK(interface->process.selected_row > 0);
cleanup:
  if (interface)
    clean_ncurses(interface, false);
  return failure == NULL;
}

// Tiny terminals. Without room for a process of the list, the bar drawn over
// its last row included, the filter prompt and the process menus do not open:
// they would have nothing to act on. The bar does not offer them. Esc still
// clears a filter first, the list being shown as set. A bar hidden again is
// erased, also when no window takes its row back.
static bool check_hidden_bar_tiny_terminals(void) {
  enum { process_count = 4 };
  struct nvtop_interface *interface = NULL;
  CHECK(resize_terminal(8, 80));
  struct gpu_info gpu = {0};
  struct gpu_process processes[process_count] = {0};
  LIST_HEAD(devices);
  interface = init_process_only_interface(&gpu, processes, process_count, &devices);
  interface->options.hide_device_headers = interface->applied_options.hide_device_headers = false;
  update_window_size_to_terminal_size(interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  char line[256];

  // Opened with room for the list, then the terminal shrinks under it
  interface_key('/', interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(interface->process.process_win != NULL);
  // At 4 rows the header leaves the bottom row to no window
  CHECK(resize_terminal(4, 80));
  update_window_size_to_terminal_size(interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(interface->process.process_win == NULL);
  CHECK(interface_is_typing_filter(interface));
  screen_bottom_row(line, sizeof(line));
  CHECK(strstr(line, "Filter: "));
  interface_key(27, interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(!interface_shortcut_bar_visible(interface));
  screen_bottom_row(line, sizeof(line));
  CHECK(!strstr(line, "Filter") && !strstr(line, "ESC") && !strstr(line, "Clear"));

  static const int menu_keys[] = {KEY_F(4), '/', KEY_F(6), KEY_F(9)};
  for (unsigned i = 0; i < ARRAY_SIZE(menu_keys); ++i) {
    interface_key(menu_keys[i], interface);
    CHECK(interface->process.option_window.state == nvtop_option_state_hidden);
    draw_gpu_info_ncurses(1, &devices, interface);
    CHECK(!interface_shortcut_bar_visible(interface));
  }

  // With the bar shown, the bar leaves the menus out, and Esc clears a filter
  // applied before the list lost its room
  strcpy(interface->process.filter, "x");
  interface->options.hide_function_bar = false;
  update_window_size_to_terminal_size(interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(interface->process.process_win == NULL);
  screen_bottom_row(line, sizeof(line));
  CHECK(strstr(line, "Setup") && !strstr(line, "Filter") && !strstr(line, "FILTER") && !strstr(line, "Sort") &&
        !strstr(line, "Kill"));
  CHECK(interface_escape_clears_filter(interface));
  CHECK(interface_dispatch_key(27, interface, 0) == interface_input_handled);
  CHECK(!interface->process.filter[0]);
  // Without a filter, Esc quits
  CHECK(interface_dispatch_key(27, interface, 0) == interface_input_quit);

  // The list is its header and one process: a hidden bar would cover that
  // process, so the menus do not open
  interface->options.hide_device_headers = interface->applied_options.hide_device_headers = true;
  interface->options.hide_function_bar = true;
  CHECK(resize_terminal(2, 80));
  update_window_size_to_terminal_size(interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(interface->process.process_win != NULL && getmaxy(interface->process.process_win) == 2);
  interface_key(KEY_F(6), interface);
  CHECK(interface->process.option_window.state == nvtop_option_state_hidden);
  // Esc clears a filter applied there too
  strcpy(interface->process.filter, "x");
  CHECK(interface_escape_clears_filter(interface));
  CHECK(interface_dispatch_key(27, interface, 0) == interface_input_handled);
  CHECK(!interface->process.filter[0]);
  // The same list above a bar shown: they open
  interface->options.hide_function_bar = false;
  CHECK(resize_terminal(3, 80));
  update_window_size_to_terminal_size(interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(getmaxy(interface->process.process_win) == 2);
  interface_key(KEY_F(6), interface);
  CHECK(interface->process.option_window.state == nvtop_option_state_sort_by);
  interface_key(27, interface);
  interface->options.hide_function_bar = true;
  // At 3 rows the hidden bar leaves the list a process
  CHECK(resize_terminal(3, 80));
  update_window_size_to_terminal_size(interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  interface_key(KEY_F(6), interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(interface->process.option_window.state == nvtop_option_state_sort_by);
  CHECK(getmaxy(interface->process.process_win) == 2);
  interface_key(27, interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(getmaxy(interface->process.process_win) == 3);
cleanup:
  if (interface)
    clean_ncurses(interface, false);
  return failure == NULL;
}

// The General options scroll in a setup window too short for them all: the
// one selected stays shown
static bool check_setup_general_scrolls(void) {
  enum { rows = 12 };
  struct nvtop_interface *interface = NULL;
  CHECK(resize_terminal(rows, 160));
  struct gpu_info gpu = {0};
  initialize_gpu(&gpu, 0, 0);
  LIST_HEAD(devices);
  list_add_tail(&gpu.list, &devices);
  nvtop_interface_option options = {0};
  alloc_interface_options_internals(NULL, 1, &devices, &options);
  options.process_fields_displayed = process_default_displayed_field();
  options.gpu_specific_opts[0].to_draw = plot_default_draw_info();
  interface = initialize_curses(1, 1, 0, options);
  interface_key(KEY_F(2), interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  WINDOW *general = interface->setup_win.single;
  const int last_row = getmaxy(general) - 1;
  // Too short for the title and the 8 options
  CHECK(last_row < 8);
  char line[256];
  mvwinnstr(general, last_row, 0, line, sizeof(line) - 1);
  CHECK(!strstr(line, "Hide main function bar"));

  // Selected, the last option scrolls into view, and Enter toggles what shows
  interface_key(KEY_RIGHT, interface);
  for (unsigned i = 0; i < 7; ++i)
    interface_key(KEY_DOWN, interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(interface->setup_win.options_scroll[0] > 0);
  memset(line, 0, sizeof(line));
  mvwinnstr(general, last_row, 0, line, sizeof(line) - 1);
  CHECK(strstr(line, "[ ] Hide main function bar"));
  memset(line, 0, sizeof(line));
  mvwinnstr(general, 0, 0, line, sizeof(line) - 1);
  CHECK(strstr(line, "General Options"));
  interface_key('\n', interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(interface->options.hide_function_bar);
  memset(line, 0, sizeof(line));
  mvwinnstr(general, last_row, 0, line, sizeof(line) - 1);
  CHECK(strstr(line, "Hide main function bar") && line[1] != ' ');

  // A click on a scrolled row selects the option drawn there
  flushinp();
  MEVENT click = {.y = getbegy(general) + 1, .x = getbegx(general), .bstate = BUTTON1_PRESSED};
  CHECK(ungetmouse(&click) == OK);
  interface_mouse_event(interface);
  CHECK(interface->setup_win.options_selected[0] == interface->setup_win.options_scroll[0]);

  // Back up to the first option, under the title
  for (unsigned i = 0; i < 7; ++i)
    interface_key(KEY_UP, interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(interface->setup_win.options_scroll[0] == 0);
  memset(line, 0, sizeof(line));
  mvwinnstr(general, 1, 0, line, sizeof(line) - 1);
  CHECK(strstr(line, "Disable color"));
cleanup:
  if (interface)
    clean_ncurses(interface, false);
  return failure == NULL;
}

// The General rows letting idle devices sleep: + and - step through the usual
// values, Enter types one in, and the seconds do nothing while sleep is off
static bool check_setup_sleep_rows(void) {
  struct nvtop_interface *interface = NULL;
  char config_path[] = "/tmp/nvtop-sleep-after-XXXXXX";
  int config_fd = mkstemp(config_path);
  CHECK(config_fd >= 0);
  close(config_fd);
  CHECK(resize_terminal(52, 180));
  struct gpu_info gpu = {0};
  initialize_gpu(&gpu, 0, 0);
  LIST_HEAD(devices);
  list_add_tail(&gpu.list, &devices);
  nvtop_interface_option options = {0};
  alloc_interface_options_internals(config_path, 1, &devices, &options);
  options.process_fields_displayed = process_default_displayed_field();
  options.gpu_specific_opts[0].to_draw = plot_default_draw_info();
  CHECK(options.let_devices_sleep && options.sleep_after == 30);
  interface = initialize_curses(1, 1, 0, options);
  struct device_pm_policy policy = interface_device_sleep_policy(interface);
  CHECK(policy.let_sleep && policy.hold_s == 30);
  interface_key(KEY_F(2), interface);
  interface_key(KEY_RIGHT, interface);
  // The last option of General
  for (unsigned i = 0; i < 20; ++i)
    interface_key(KEY_DOWN, interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  WINDOW *general = interface->setup_win.single;
  CHECK(window_has_text(general, "[*] Let idle devices sleep"));
  CHECK(window_has_text(general, "[  30] Sleep after inactivity (seconds)"));
  CHECK(setup_win_wheel_key(interface, true) == '+');

  const struct {
    int key;
    unsigned seconds;
  } steps[] = {{'+', 60}, {'+', 120}, {'+', 300}, {'+', 300}, {'-', 120}, {'-', 60}, {'-', 30}, {'-', 10}, {'-', 10}};
  for (unsigned i = 0; i < ARRAY_SIZE(steps); ++i) {
    interface_key(steps[i].key, interface);
    CHECK(interface->options.sleep_after == steps[i].seconds);
  }

  // Typed in: only digits, from 10 to 3600, a value between two steps going
  // to one of them
  interface_key('\n', interface);
  CHECK(interface->setup_win.editing_text);
  interface_key(21, interface); // Ctrl+U
  for (const char *key = "4x5"; *key; ++key)
    interface_key(*key, interface);
  CHECK(strcmp(interface->setup_win.text_edit, "45") == 0);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(window_has_text(general, "From 10 to 3600 seconds."));
  interface_key('\n', interface);
  CHECK(!interface->setup_win.editing_text);
  CHECK(interface->options.sleep_after == 45);
  interface_key('+', interface);
  CHECK(interface->options.sleep_after == 60);
  const char *invalid[] = {"5", "3601", ""};
  for (unsigned i = 0; i < ARRAY_SIZE(invalid); ++i) {
    interface_key('\n', interface);
    interface_key(21, interface);
    for (const char *key = invalid[i]; *key; ++key)
      interface_key(*key, interface);
    interface_key(27, interface);
    CHECK(interface->setup_win.editing_text && interface->setup_win.text_invalid);
    draw_gpu_info_ncurses(1, &devices, interface);
    CHECK(window_has_text(general, "Invalid value: use 10 to 3600 seconds."));
    interface_key(21, interface);
    for (const char *key = "3600"; *key; ++key)
      interface_key(*key, interface);
    interface_key(27, interface);
    CHECK(!interface->setup_win.editing_text);
    CHECK(interface->options.sleep_after == 3600);
  }
  interface_key('-', interface);
  CHECK(interface->options.sleep_after == 300);

  // Sleep off: the seconds are shown off, and their keys do nothing
  interface_key(KEY_UP, interface);
  interface_key('\n', interface);
  CHECK(!interface->options.let_devices_sleep);
  interface_key(KEY_DOWN, interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(window_has_text(general, "[ ] Let idle devices sleep"));
  CHECK(window_has_text(general, "[ off] Sleep after inactivity (seconds)"));
  CHECK(setup_win_wheel_key(interface, true) == ERR);
  interface_key('+', interface);
  interface_key('\n', interface);
  CHECK(!interface->setup_win.editing_text);
  CHECK(interface->options.sleep_after == 300);
  policy = interface_device_sleep_policy(interface);
  CHECK(!policy.let_sleep && policy.hold_s == 300);

  // Saved, and read back within the limits
  CHECK(save_interface_options_to_config_file(1, &interface->options));
  nvtop_interface_option loaded = {0};
  alloc_interface_options_internals(config_path, 1, &devices, &loaded);
  CHECK(load_interface_options_from_config_file(1, &loaded));
  bool loaded_ok = !loaded.let_devices_sleep && loaded.sleep_after == 300;
  free_interface_options_internals(&loaded);
  CHECK(loaded_ok);
  FILE *config = fopen(config_path, "w");
  CHECK(config);
  fprintf(config, "[GeneralOption]\nLetIdleDevicesSleep = true\nSleepAfterInactivity = 5\n");
  fclose(config);
  loaded = (nvtop_interface_option){0};
  alloc_interface_options_internals(config_path, 1, &devices, &loaded);
  CHECK(load_interface_options_from_config_file(1, &loaded));
  loaded_ok = loaded.let_devices_sleep && loaded.sleep_after == 10;
  free_interface_options_internals(&loaded);
  CHECK(loaded_ok);
cleanup:
  if (interface)
    clean_ncurses(interface, false);
  unlink(config_path);
  return failure == NULL;
}

// The row of a window, as drawn
static void window_row(WINDOW *window, int row, char *line, size_t size) {
  memset(line, 0, size);
  mvwinnstr(window, row, 0, line, (int)size - 1);
}

// The other sections scroll their options, and the values of the option
// selected, the same way, their titles kept
static bool check_setup_sections_scroll(void) {
  enum { rows = 12 };
  struct nvtop_interface *interface = NULL;
  CHECK(resize_terminal(rows, 160));
  struct gpu_info gpu = {0};
  initialize_gpu(&gpu, 0, 0);
  LIST_HEAD(devices);
  list_add_tail(&gpu.list, &devices);
  nvtop_interface_option options = {0};
  alloc_interface_options_internals(NULL, 1, &devices, &options);
  options.process_fields_displayed = process_default_displayed_field();
  options.gpu_specific_opts[0].to_draw = plot_default_draw_info();
  interface = initialize_curses(1, 1, 0, options);
  struct setup_window *setup = &interface->setup_win;
  char line[256];
  interface_key(KEY_F(2), interface);

  // Devices: its last option
  interface_key(KEY_DOWN, interface);
  interface_key(KEY_RIGHT, interface);
  for (unsigned i = 0; i < 30; ++i)
    interface_key(KEY_DOWN, interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(setup->options_scroll[0] > 0);
  window_row(setup->single, 0, line, sizeof(line));
  CHECK(strstr(line, "Devices Display Options"));
  window_row(setup->single, getmaxy(setup->single) - 1, line, sizeof(line));
  CHECK(strstr(line, "red from"));

  // Chart: its last GPU, then the last metric of the list on the right
  interface_key(KEY_LEFT, interface);
  interface_key(KEY_DOWN, interface);
  CHECK(setup->options_scroll[0] == 0);
  interface_key(KEY_RIGHT, interface);
  for (unsigned i = 0; i < 30; ++i)
    interface_key(KEY_DOWN, interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(setup->options_scroll[0] > 0);
  window_row(setup->split[0], 0, line, sizeof(line));
  CHECK(strstr(line, "Chart Options"));
  window_row(setup->split[0], getmaxy(setup->split[0]) - 1, line, sizeof(line));
  CHECK(strstr(line, "Displayed GPU 0"));
  interface_key(KEY_RIGHT, interface);
  for (unsigned i = 0; i < 30; ++i)
    interface_key(KEY_DOWN, interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(setup->options_scroll[1] > 0);
  window_row(setup->split[1], 0, line, sizeof(line));
  CHECK(strstr(line, "Metric Displayed in Graph"));
  window_row(setup->split[1], 1, line, sizeof(line));
  CHECK(strstr(line, "Max 4 metrics per GPU and in defaults"));
  window_row(setup->split[1], getmaxy(setup->split[1]) - 1, line, sizeof(line));
  CHECK(strstr(line, "HMX utilization rate"));

  // Processes: its last option, then its last field
  interface_key(KEY_LEFT, interface);
  interface_key(KEY_LEFT, interface);
  interface_key(KEY_DOWN, interface);
  interface_key(KEY_RIGHT, interface);
  for (unsigned i = 0; i < 30; ++i)
    interface_key(KEY_DOWN, interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(setup->options_scroll[0] > 0);
  window_row(setup->split[0], 0, line, sizeof(line));
  CHECK(strstr(line, "Process List Options"));
  window_row(setup->split[0], getmaxy(setup->split[0]) - 1, line, sizeof(line));
  CHECK(strstr(line, "Field Displayed"));
  interface_key(KEY_RIGHT, interface);
  for (unsigned i = 0; i < 30; ++i)
    interface_key(KEY_DOWN, interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(setup->options_scroll[1] > 0);
  window_row(setup->split[1], 0, line, sizeof(line));
  CHECK(strstr(line, "Process Field Displayed"));
  int last_row = getmaxy(setup->split[1]) - 1;
  window_row(setup->split[1], last_row, line, sizeof(line));
  CHECK(strstr(line, "Command"));

  // A click on a scrolled value selects the one drawn there
  flushinp();
  MEVENT click = {.y = getbegy(setup->split[1]) + 1, .x = getbegx(setup->split[1]), .bstate = BUTTON1_PRESSED};
  CHECK(ungetmouse(&click) == OK);
  interface_mouse_event(interface);
  CHECK(setup->options_selected[1] == setup->options_scroll[1]);

  // Back up the list, scrolled to its first value
  for (unsigned i = 0; i < 30; ++i)
    interface_key(KEY_UP, interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(setup->options_scroll[1] == 0);
  window_row(setup->split[1], 1, line, sizeof(line));
  CHECK(strstr(line, "Process Id"));

  // In a narrow pane, a value is cut at its edge rather than wrapped onto
  // the row below the list, where a click would select none
  CHECK(resize_terminal(40, 62));
  update_window_size_to_terminal_size(interface);
  interface_key(KEY_F(2), interface);
  for (unsigned i = 0; i < 3; ++i)
    interface_key(KEY_DOWN, interface);
  interface_key(KEY_RIGHT, interface);
  for (unsigned i = 0; i < 4; ++i)
    interface_key(KEY_DOWN, interface);
  interface_key(KEY_RIGHT, interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  window_row(setup->split[1], 0, line, sizeof(line));
  CHECK(strstr(line, "Process types shown"));
  window_row(setup->split[1], 5, line, sizeof(line));
  CHECK(strncmp(line, "[", 1) == 0 && strlen(line) == (size_t)getmaxx(setup->split[1]));
  window_row(setup->split[1], 6, line, sizeof(line));
  CHECK(strspn(line, " ") == strlen(line));

  // Nor does an arrow option wrap in a pane of a few columns, its arrow
  // included: the Chart options, the first selected
  CHECK(resize_terminal(40, 15));
  update_window_size_to_terminal_size(interface);
  interface_key(KEY_F(2), interface);
  for (unsigned i = 0; i < 2; ++i)
    interface_key(KEY_DOWN, interface);
  interface_key(KEY_RIGHT, interface);
  draw_gpu_info_ncurses(1, &devices, interface);
  CHECK(getmaxx(setup->single) > 0 && getmaxx(setup->single) < 4);
  // Below the title, the options, the line colors, All GPUs and GPU 0
  window_row(setup->single, 3 + MAX_LINES_PER_PLOT + 3, line, sizeof(line));
  CHECK(strspn(line, " ") == strlen(line));
cleanup:
  if (interface)
    clean_ncurses(interface, false);
  return failure == NULL;
}

int main(void) {
  setlocale(LC_CTYPE, "");
  // The name the shortcut bar shows when asked
  setenv("NVTOP_HOSTNAME", "runtime-host", 1);
  unsigned cases = 0;
  for (unsigned grouped = 0; grouped < 2; ++grouped)
    for (unsigned extra_rows = 0; extra_rows <= 3; ++extra_rows)
      for (unsigned close_f2 = 0; close_f2 < 2; ++close_f2)
        for (enum header_change change = unchanged; change <= static_info; ++change)
          for (unsigned repeated_resize = 0; repeated_resize < 2; ++repeated_resize) {
            if (!check_layout(grouped, extra_rows, close_f2 ? KEY_F(2) : 27, change, repeated_resize)) {
              fprintf(stderr,
                      "Layout check failed: grouped=%u extra_rows=%u close_f2=%u change=%u repeated_resize=%u: %s\n",
                      grouped, extra_rows, close_f2, change, repeated_resize, failure);
              return EXIT_FAILURE;
            }
            ++cases;
          }
  for (unsigned devices = 1; devices <= 2; ++devices)
    for (unsigned valid_name = 0; valid_name < 2; ++valid_name)
      if (!check_narrow_title(devices, valid_name)) {
        fprintf(stderr, "Chart title check failed: devices=%u valid_name=%u: %s\n", devices, valid_name, failure);
        return EXIT_FAILURE;
      }
  const enum nvtop_plot_style styles[] = {nvtop_plot_style_line, nvtop_plot_style_braille};
  for (unsigned s = 0; s < sizeof(styles) / sizeof(*styles); ++s)
    for (unsigned newest_left = 0; newest_left < 2; ++newest_left)
      if (!check_merged_plot_legends(styles[s], newest_left)) {
        fprintf(stderr, "Merged chart legend check failed: style=%u newest_left=%u: %s\n", styles[s], newest_left, failure);
        return EXIT_FAILURE;
      }
  if (!check_add_monitored_devices()) {
    fprintf(stderr, "Added devices check failed: %s\n", failure);
    return EXIT_FAILURE;
  }
  if (!check_unmonitored_device_cleared()) {
    fprintf(stderr, "Unmonitored device check failed: %s\n", failure);
    return EXIT_FAILURE;
  }
  if (!check_add_keeps_memory_plot()) {
    fprintf(stderr, "Memory chart of added devices check failed: %s\n", failure);
    return EXIT_FAILURE;
  }
  if (!check_stream_update_interval()) {
    fprintf(stderr, "Stream update interval check failed: %s\n", failure);
    return EXIT_FAILURE;
  }
  if (!check_setup_general_scrolls()) {
    fprintf(stderr, "Setup General scrolling check failed: %s\n", failure);
    return EXIT_FAILURE;
  }
  if (!check_setup_sections_scroll()) {
    fprintf(stderr, "Setup sections scrolling check failed: %s\n", failure);
    return EXIT_FAILURE;
  }
  if (!check_text_editor()) {
    fprintf(stderr, "Hidden users editor check failed: %s\n", failure);
    return EXIT_FAILURE;
  }
  if (!check_live_filter_editor()) {
    fprintf(stderr, "Live filter editor check failed: %s\n", failure);
    return EXIT_FAILURE;
  }
  if (!check_process_sorting()) {
    fprintf(stderr, "Process sorting check failed: %s\n", failure);
    return EXIT_FAILURE;
  }
#ifdef BUTTON5_PRESSED
  if (!check_wheel_without_redraw()) {
    fprintf(stderr, "Wheel without redraw check failed: %s\n", failure);
    return EXIT_FAILURE;
  }
#endif
  if (!check_no_signal_on_double_click()) {
    fprintf(stderr, "No signal on double-click check failed: %s\n", failure);
    return EXIT_FAILURE;
  }
  if (!check_click_elsewhere_resets_shortcut_double_click()) {
    fprintf(stderr, "Shortcut click reset check failed: %s\n", failure);
    return EXIT_FAILURE;
  }
#ifdef BUTTON5_PRESSED
  if (!check_mouse_event_order_both_ways()) {
    fprintf(stderr, "Mouse event order check failed: %s\n", failure);
    return EXIT_FAILURE;
  }
#endif
  if (!check_setup_sleep_rows()) {
    fprintf(stderr, "Setup sleep rows check failed: %s\n", failure);
    return EXIT_FAILURE;
  }
  if (!check_mouse_support_saved()) {
    fprintf(stderr, "Mouse support check failed: %s\n", failure);
    return EXIT_FAILURE;
  }
  if (!check_hide_function_bar()) {
    fprintf(stderr, "Hide function bar check failed: %s\n", failure);
    return EXIT_FAILURE;
  }
  if (!check_hidden_bar_keeps_selection_visible()) {
    fprintf(stderr, "Hidden bar selection check failed: %s\n", failure);
    return EXIT_FAILURE;
  }
  if (!check_menus_need_the_process_list()) {
    fprintf(stderr, "Menus without process list check failed: %s\n", failure);
    return EXIT_FAILURE;
  }
  if (!check_hidden_bar_double_click()) {
    fprintf(stderr, "Hidden bar double-click check failed: %s\n", failure);
    return EXIT_FAILURE;
  }
  if (!check_hidden_bar_tiny_terminals()) {
    fprintf(stderr, "Hidden bar tiny terminal check failed: %s\n", failure);
    return EXIT_FAILURE;
  }
  for (unsigned color = 0; color < 2; ++color)
    if (!check_help(color)) {
      fprintf(stderr, "Help check failed: color=%u: %s\n", color, failure);
      return EXIT_FAILURE;
    }
  // After the others: the label of a replay stays
  if (!check_show_hostname()) {
    fprintf(stderr, "Show hostname check failed: %s\n", failure);
    return EXIT_FAILURE;
  }
  // Last: the NVLink probe keeps its flags for the layouts that follow
  if (!check_nvlink_rows()) {
    fprintf(stderr, "NVLink rows check failed: %s\n", failure);
    return EXIT_FAILURE;
  }
  printf("%u runtime layout checks passed\n", cases);
  return EXIT_SUCCESS;
}
