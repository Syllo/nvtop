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
#include "nvtop/interface_layout_selection.h"
#include "nvtop/time.h"

#include <getopt.h>
#include <locale.h>
#include <math.h>
#include <signal.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#define PREVIEW_MAX_SRIOV_VFS 63
#define SIMULATED_HISTORY_SECONDS 36.0

static const enum gpu_process_type simulated_process_types[] = {gpu_process_idle,      gpu_process_compute,
                                                                gpu_process_graphical, gpu_process_all_work,
                                                                gpu_process_video,     gpu_process_unknown};

struct simulated_gpu {
  struct gpu_info info;
  struct gpu_process processes[ARRAY_SIZE(simulated_process_types)];
  char commands[ARRAY_SIZE(simulated_process_types)][64];
  struct gpu_sriov_function functions[PREVIEW_MAX_SRIOV_VFS + 1];
  double last_cpu_time_update;
};

static struct gpu_vendor simulated_vendor = {.name = "Layout preview"};
static volatile sig_atomic_t exit_requested, resize_requested;

static const char help[] = "Usage: nvtop-layout-preview [options]\n"
                           "  --gpus N            Simulated GPUs, 1..64 (default: 4)\n"
                           "  --metrics N[,N...]  Metrics per GPU, 0..4 (default: 2); repeat a list across GPUs\n"
                           "  --extra-rows N      Extra info rows per header, 0..3 (default: 0)\n"
                           "  --sriov-vfs N,...   VFs of GPU 0, or of each GPU of a list, 0..63 (default: 0)\n"
                           "  --legacy-layout     Start with all headers above all charts\n"
                           "  --no-headers        Hide device headers\n"
                           "  -p, --no-plot       Hide plots, keeping the selected metrics\n"
                           "  -P, --no-processes  Hide the simulated process list\n"
                           "  --no-function-bar   Hide the main function bar, and with it the key hints\n"
                           "  --no-mouse          Leave the mouse to the terminal\n"
                           "  --help              Show this help\n"
                           "\n"
                           "Resize your terminal to explore the layout. Press t to switch layouts,\n"
                           "F2 to change metrics, header info and monitored GPUs, F4 or / to filter\n"
                           "processes, and q to quit.\n"
                           "Press d to stop and print a pasteable layout report (also works in setup).\n"
                           "Settings last for this preview session. All data is simulated; F9 is disabled.\n";

static bool parse_unsigned(const char *text, unsigned minimum, unsigned maximum, unsigned *value) {
  if (*text < '0' || *text > '9')
    return false;
  char *end;
  unsigned long parsed = strtoul(text, &end, 10);
  if (*end || parsed < minimum || parsed > maximum)
    return false;
  *value = (unsigned)parsed;
  return true;
}

static bool parse_metrics(const char *text, unsigned counts[MAX_CHARTS], unsigned *count) {
  *count = 0;
  while (*text) {
    // Each count is a single digit, and spaces or empty list entries are errors.
    if (*count == MAX_CHARTS || *text < '0' || *text > '0' + MAX_LINES_PER_PLOT)
      return false;
    counts[(*count)++] = *text++ - '0';
    if (!*text)
      return true;
    if (*text++ != ',' || !*text)
      return false;
  }
  return false;
}

// The VFs of the GPUs, in order: "4" or "4,0,8". The GPUs after the list
// have none.
static bool parse_sriov_vfs(const char *text, unsigned counts[MAX_CHARTS], unsigned *count) {
  *count = 0;
  while (*count < MAX_CHARTS && *text >= '0' && *text <= '9') {
    char *end;
    unsigned long parsed = strtoul(text, &end, 10);
    if (parsed > PREVIEW_MAX_SRIOV_VFS)
      return false;
    counts[(*count)++] = (unsigned)parsed;
    if (!*end)
      return true;
    if (*end != ',' || !end[1])
      return false;
    text = end + 1;
  }
  return false;
}

static void handle_signal(int signal) {
  if (signal == SIGWINCH)
    resize_requested = 1;
  else
    exit_requested = 1;
}

enum preview_input_state { preview_input_key, preview_input_escape, preview_input_osc, preview_input_osc_escape };

static int read_preview_key(enum preview_input_state *state, unsigned interval) {
  timeout(*state == preview_input_escape ? 50 : interval);
  // Keep incomplete replies across input timeouts and resizes. Their payload
  // must never be dispatched as shortcuts, even when it contains q, d or t.
  while (true) {
    int key = getch();
    if (key == ERR) {
      if (*state == preview_input_escape && !resize_requested) {
        *state = preview_input_key;
        return 27;
      }
      return ERR;
    }
    if (key == KEY_RESIZE)
      return key;
    switch (*state) {
    case preview_input_key:
      if (key != 27)
        return key;
      // Ncurses decodes known function keys, but returns terminal OSC replies
      // as Escape followed by ']'. Only a standalone Escape should quit.
      *state = preview_input_escape;
      timeout(50);
      break;
    case preview_input_escape:
      // A click right after Escape is not an Alt combination: Escape is alone
      if (key == KEY_MOUSE) {
        ungetch(key);
        *state = preview_input_key;
        return 27;
      }
      if (key != ']') {
        *state = preview_input_key;
        return ERR; // Ignore Alt combinations, as nvtop does.
      }
      *state = preview_input_osc;
      timeout(0);
      break;
    case preview_input_osc:
    case preview_input_osc_escape:
      if (key == '\a' || (*state == preview_input_osc_escape && key == '\\')) {
        *state = preview_input_key;
        return ERR;
      }
      *state = key == 27 ? preview_input_osc_escape : preview_input_osc;
      timeout(0);
      break;
    }
  }
}

static unsigned wave(double seconds, unsigned device, double offset) {
  return (unsigned)(50.0 + 40.0 * sin(seconds * 0.7 + device * 1.3 + offset));
}

// The PF's own work, then VFs alternately driven by xe on the host and passed
// to a virtual machine. The second process of the GPU runs on VF1.
static void initialize_simulated_sriov(struct simulated_gpu *gpu, unsigned id, unsigned vfs) {
  if (!vfs)
    return;
  gpu->info.sriov_functions = gpu->functions;
  gpu->info.sriov_function_count = vfs + 1;
  gpu->info.static_info.encode_decode_shared = true;
  for (unsigned fn = 0; fn <= vfs; ++fn) {
    snprintf(gpu->functions[fn].pdev, sizeof(gpu->functions[fn].pdev), "0000:%02x:00.%u", (id + 1) & 0xff, fn);
    snprintf(gpu->functions[fn].driver, sizeof(gpu->functions[fn].driver), "%s", fn % 2 || !fn ? "xe" : "vfio-pci");
  }
  gpu->processes[1].sriov_function = 1;
}

static void update_simulated_sriov(struct simulated_gpu *gpu, unsigned id, double seconds) {
  for (unsigned fn = 0; fn < gpu->info.sriov_function_count; ++fn) {
    struct gpu_sriov_function *function = &gpu->functions[fn];
    function->gpu_util_valid = function->decoder_valid = function->encoder_valid = true;
    // Each GPU has values of its own
    unsigned wave_id = fn + 5 * id;
    function->gpu_util_rate = wave(seconds, wave_id, 0.5) / 2;
    function->encoder_rate = function->decoder_rate = wave(seconds, wave_id, 2.5) / 4;
    // The memory of a VF is only known when its driver runs on the host
    function->memory_valid = function->total_memory_valid = fn && !strcmp(function->driver, "xe");
    function->total_memory = 4ull * 1024 * 1024 * 1024;
    function->used_memory = function->total_memory * wave(seconds * 0.4, wave_id, 1.0) / 100;
  }
  // The processes of a VF driven by xe on the host are all the work on it
  // that nvtop sees: the one process takes most of the load and the memory of
  // the VF, the rest standing for sampling and the allocations of the driver
  for (unsigned i = 0; i < gpu->info.processes_count; ++i) {
    struct gpu_process *process = &gpu->processes[i];
    if (!process->sriov_function || process->sriov_function >= gpu->info.sriov_function_count)
      continue;
    const struct gpu_sriov_function *function = &gpu->functions[process->sriov_function];
    SET_GPUINFO_PROCESS(process, gpu_usage, function->gpu_util_rate * 95 / 100);
    SET_GPUINFO_PROCESS(process, gpu_memory_usage, function->used_memory * 95 / 100);
    SET_GPUINFO_PROCESS(process, gpu_memory_percentage,
                        (unsigned)(100 * process->gpu_memory_usage / function->total_memory));
  }
}

static void initialize_simulated_gpu(struct simulated_gpu *gpu, unsigned id, unsigned extra_rows) {
  struct gpuinfo_static_info *info = &gpu->info.static_info;
  gpu->info.vendor = &simulated_vendor;
  snprintf(gpu->info.pdev, sizeof(gpu->info.pdev), "0000:%02x:00.0", (id + 1) & 0xff);
  snprintf(info->device_name, sizeof(info->device_name), "Demo GPU %u", id);
  SET_VALID(gpuinfo_device_name_valid, info->valid);
  SET_GPUINFO_STATIC(info, max_pcie_gen, 4);
  SET_GPUINFO_STATIC(info, max_pcie_link_width, 16);
  SET_GPUINFO_STATIC(info, temperature_slowdown_threshold, 90);
  SET_GPUINFO_STATIC(info, temperature_shutdown_threshold, 105);
  SET_GPUINFO_STATIC(info, n_shared_cores, 80);
  SET_GPUINFO_STATIC(info, l2cache_size, 6144 * 1024);
  SET_GPUINFO_STATIC(info, n_exec_engines, 4);

  static const char *clock_names[MAX_EXTRA_CLOCK_DOMAINS] = {"SM", "GFX", "MEM", "VID", "SOC", "XBAR", "SYS", "COPY"};
  struct gpuinfo_dynamic_info *dynamic = &gpu->info.dynamic_info;
  // Four primary domains make one dynamic row. Three static fields plus one
  // secondary domain make a second row; the remaining domains fill a third.
  dynamic->extra_clock_count = extra_rows == 3 ? MAX_EXTRA_CLOCK_DOMAINS : 5;
  for (unsigned i = 0; i < dynamic->extra_clock_count; ++i) {
    snprintf(dynamic->extra_clocks[i].name, sizeof(dynamic->extra_clocks[i].name), "%s", clock_names[i]);
    dynamic->extra_clocks[i].secondary = i >= 4;
  }
  SET_VALID(gpuinfo_extra_clocks_valid, dynamic->valid);

  gpu->info.processes = gpu->processes;
  gpu->info.processes_count = ARRAY_SIZE(gpu->processes);
  gpu->info.processes_array_size = ARRAY_SIZE(gpu->processes);
  for (unsigned i = 0; i < ARRAY_SIZE(gpu->processes); ++i) {
    struct gpu_process *process = &gpu->processes[i];
    snprintf(gpu->commands[i], sizeof(gpu->commands[i]), "simulated-workload --gpu %u --job %u", id, i);
    process->pid = 10000 + id * ARRAY_SIZE(gpu->processes) + i;
    process->type = simulated_process_types[i];
    SET_GPUINFO_PROCESS(process, cmdline, gpu->commands[i]);
    SET_GPUINFO_PROCESS(process, user_name, "demo");
    SET_GPUINFO_PROCESS(process, cpu_time, 120. + 45. * i);
    SET_GPUINFO_PROCESS(process, cpu_memory_res, 512ul * 1024 * 1024);
  }
  // The update at 0 that fills the first frame adds no CPU time. The history
  // samples then start SIMULATED_HISTORY_SECONDS earlier: the first one goes
  // back in time and adds nothing, the next ones add their 0.2 s each.
  gpu->last_cpu_time_update = 0.;
}

static void update_simulated_gpu(struct simulated_gpu *gpu, unsigned id, double seconds) {
  struct gpuinfo_dynamic_info *info = &gpu->info.dynamic_info;
  unsigned load = wave(seconds, id, 0), memory = wave(seconds * 0.4, id, 2.0);
  SET_GPUINFO_DYNAMIC(info, gpu_util_rate, load);
  SET_GPUINFO_DYNAMIC(info, mem_util_rate, memory);
  SET_GPUINFO_DYNAMIC(info, gpu_clock_speed, 600 + load * 15);
  SET_GPUINFO_DYNAMIC(info, gpu_clock_speed_max, 2100);
  SET_GPUINFO_DYNAMIC(info, mem_clock_speed, 7000);
  SET_GPUINFO_DYNAMIC(info, mem_clock_speed_max, 8000);
  SET_GPUINFO_DYNAMIC(info, encoder_rate, wave(seconds, id, 1.0));
  SET_GPUINFO_DYNAMIC(info, decoder_rate, wave(seconds, id, 3.0));
  SET_GPUINFO_DYNAMIC(info, fan_speed, 20 + load / 2);
  SET_GPUINFO_DYNAMIC(info, gpu_temp, 35 + load / 3);
  SET_GPUINFO_DYNAMIC(info, gpu_hotspot_temp, 45 + load / 3);
  SET_GPUINFO_DYNAMIC(info, power_draw, 50000 + load * 2000);
  SET_GPUINFO_DYNAMIC(info, power_draw_max, 250000);
  SET_GPUINFO_DYNAMIC(info, effective_load_rate, load * info->power_draw / info->power_draw_max);
  SET_GPUINFO_DYNAMIC(info, total_memory, 16ull * 1024 * 1024 * 1024);
  SET_GPUINFO_DYNAMIC(info, used_memory, info->total_memory * memory / 100);
  SET_GPUINFO_DYNAMIC(info, free_memory, info->total_memory - info->used_memory);
  SET_GPUINFO_DYNAMIC(info, pcie_link_gen, 4);
  SET_GPUINFO_DYNAMIC(info, pcie_link_width, 16);
  SET_GPUINFO_DYNAMIC(info, pcie_rx, wave(seconds, id, 1.5) * 100000);
  SET_GPUINFO_DYNAMIC(info, pcie_tx, wave(seconds, id, 2.5) * 100000);
  SET_GPUINFO_DYNAMIC(info, hvx_util_rate, wave(seconds, id, 0.5));
  SET_GPUINFO_DYNAMIC(info, hmx_util_rate, wave(seconds, id, 3.5));
  for (unsigned i = 0; i < info->extra_clock_count; ++i)
    info->extra_clocks[i].speed = 400 + load * 10 + i * 100;
  double elapsed = seconds - gpu->last_cpu_time_update;
  gpu->last_cpu_time_update = seconds;
  gpu->info.processes_count = ARRAY_SIZE(gpu->processes);
  for (unsigned i = 0; i < ARRAY_SIZE(gpu->processes); ++i) {
    struct gpu_process *process = &gpu->processes[i];
    // The jobs of known work share half, a quarter, an eighth and a sixteenth
    // of the load and of the memory, the idle and unknown jobs a 32nd of the
    // memory, the idle one no load: the jobs never sum past the device.
    bool idle = process->type == gpu_process_idle;
    unsigned share = idle || process->type == gpu_process_unknown ? 32 : 1u << i;
    SET_GPUINFO_PROCESS(process, gpu_usage, idle ? 0 : load / share);
    unsigned cpu_usage = 10 + load / (i + 1);
    SET_GPUINFO_PROCESS(process, cpu_usage, cpu_usage);
    double cpu_time = GPUINFO_PROCESS_FIELD_VALID(process, cpu_time) ? process->cpu_time : 120. + 45. * i;
    if (elapsed > 0.)
      cpu_time += elapsed * cpu_usage / 100.;
    SET_GPUINFO_PROCESS(process, cpu_time, cpu_time);
    // Started an hour apart, the first one ten minutes before the history
    SET_GPUINFO_PROCESS(process, elapsed_time, 600. + 3600. * i + SIMULATED_HISTORY_SECONDS + seconds);
    SET_GPUINFO_PROCESS(process, gpu_memory_usage, info->used_memory / share);
    SET_GPUINFO_PROCESS(process, gpu_memory_percentage, memory / share);
  }
  update_simulated_sriov(gpu, id, seconds);
}

static void draw_preview_shortcuts(struct nvtop_interface *interface, unsigned count) {
  // Keep nvtop's filter prompt and applied-query indicator visible, and the
  // shortcuts of its sort window.
  if (!interface_shortcut_bar_visible(interface) || interface->help_visible || interface->setup_win.visible ||
      interface->process.option_window.state != nvtop_option_state_hidden || interface->process.filter[0])
    return;
  char text[160];
  bool can_filter = interface_process_list_on_screen(interface);
  snprintf(text, sizeof(text),
           "SIMULATED | %u GPUs | layout: %s | %sd: dump & quit | t: switch layout | F2: setup | q: quit", count,
           interface->options.group_headers_with_plots ? "grouped" : "original", can_filter ? "F4: filter | " : "");
  WINDOW *window = interface->shortcut_window;
  werase(window);
  waddnstr(window, text, getmaxx(window) - 1);
  // The shortcuts of nvtop's bar are not shown: these are clicked instead
  static const struct {
    const char *label;
    int key;
  } shortcuts[] = {{"F4: filter", KEY_F(4)},
                   {"d: dump & quit", 'd'},
                   {"t: switch layout", 't'},
                   {"F2: setup", KEY_F(2)},
                   {"q: quit", 'q'}};
  interface_clear_shortcut_regions(interface);
  for (size_t i = 0; i < sizeof(shortcuts) / sizeof(shortcuts[0]); ++i) {
    const char *found = strstr(text, shortcuts[i].label);
    if (found) {
      int start = (int)(found - text);
      int end = start + (int)strlen(shortcuts[i].label);
      interface_add_shortcut_region(interface, start, end < getcurx(window) ? end : getcurx(window), shortcuts[i].key);
    }
  }
  wnoutrefresh(window);
  doupdate();
}

struct preview_rectangle {
  int x, y, width, height;
};

static struct preview_rectangle preview_window_rectangle(WINDOW *window) {
  return (struct preview_rectangle){getbegx(window), getbegy(window), getmaxx(window), getmaxy(window)};
}

static void write_preview_rectangle(FILE *stream, struct preview_rectangle rectangle) {
  fprintf(stream, "{\"x\":%d,\"y\":%d,\"width\":%d,\"height\":%d}", rectangle.x, rectangle.y, rectangle.width,
          rectangle.height);
}

static void write_preview_window(FILE *stream, WINDOW *window) {
  if (window)
    write_preview_rectangle(stream, preview_window_rectangle(window));
  else
    fputs("null", stream);
}

static void extend_preview_rectangle(struct preview_rectangle *bounds, WINDOW *window) {
  if (!window)
    return;
  struct preview_rectangle rectangle = preview_window_rectangle(window);
  int right = max(bounds->x + bounds->width, rectangle.x + rectangle.width);
  int bottom = max(bounds->y + bounds->height, rectangle.y + rectangle.height);
  bounds->x = min(bounds->x, rectangle.x);
  bounds->y = min(bounds->y, rectangle.y);
  bounds->width = right - bounds->x;
  bounds->height = bottom - bounds->y;
}

static void write_preview_header(FILE *stream, const struct device_window *device) {
  const struct {
    const char *name;
    WINDOW *window;
  } fields[] = {{"name", device->name_win},
                {"pcie", device->pcie_info},
                {"gpu_clock", device->gpu_clock_info},
                {"mem_clock", device->mem_clock_info},
                {"fan", device->fan_speed},
                {"power", device->power_info},
                {"ecc", device->ecc_info},
                {"nvlink", device->nvlink_info},
                {"nvlink_errors", device->nvlink_errors},
                {"gpu_util_enc_dec", device->gpu_util_enc_dec},
                {"mem_util_enc_dec", device->mem_util_enc_dec},
                {"gpu_util_no_enc_or_dec", device->gpu_util_no_enc_or_dec},
                {"mem_util_no_enc_or_dec", device->mem_util_no_enc_or_dec},
                {"gpu_util_no_enc_and_dec", device->gpu_util_no_enc_and_dec},
                {"mem_util_no_enc_and_dec", device->mem_util_no_enc_and_dec},
                {"encode", device->encode_util},
                {"decode", device->decode_util},
                {"encdec", device->encdec_util},
                {"sriov", device->sriov_block}};
  // These bounds come from the allocated windows, not a second layout calculation.
  // The utilization variants intentionally overlap; only one variant is drawn.
  struct preview_rectangle bounds = preview_window_rectangle(device->name_win);
  for (unsigned i = 0; i < ARRAY_SIZE(fields); ++i)
    extend_preview_rectangle(&bounds, fields[i].window);
  for (unsigned i = 0; i < MAX_EXTRA_INFO_ITEMS; ++i)
    extend_preview_rectangle(&bounds, device->extra_info[i]);
  fputs("{\"bounds\":", stream);
  write_preview_rectangle(stream, bounds);
  fprintf(stream, ",\"encoder_visible\":%s,\"decoder_visible\":%s,\"sriov_cells_per_row\":%u,\"fields\":{",
          device->enc_was_visible ? "true" : "false", device->dec_was_visible ? "true" : "false",
          device->sriov_block ? device->sriov_cells_per_row : 0);
  bool separator = false;
  for (unsigned i = 0; i < ARRAY_SIZE(fields); ++i) {
    if (!fields[i].window)
      continue;
    fprintf(stream, "%s\"%s\":", separator ? "," : "", fields[i].name);
    write_preview_window(stream, fields[i].window);
    separator = true;
  }
  fputs("},\"extra_info\":[", stream);
  separator = false;
  for (unsigned i = 0; i < MAX_EXTRA_INFO_ITEMS; ++i) {
    if (!device->extra_info[i])
      continue;
    if (separator)
      fputc(',', stream);
    write_preview_window(stream, device->extra_info[i]);
    separator = true;
  }
  fputs("]}", stream);
}

// Settings edited in setup that the layout on screen does not use yet
static void write_pending_settings(FILE *stream, const struct nvtop_interface *interface) {
  const nvtop_interface_option *applied = &interface->applied_options, *edited = &interface->options;
  bool separator = false;
  fputs(",\"pending\":{", stream);
#define PENDING_BOOL(name, field)                                                                                      \
  if (applied->field != edited->field) {                                                                               \
    fprintf(stream, "%s\"" name "\":%s", separator ? "," : "", edited->field ? "true" : "false");                      \
    separator = true;                                                                                                  \
  }
  if (applied->group_headers_with_plots != edited->group_headers_with_plots) {
    fprintf(stream, "\"layout\":\"%s\"", edited->group_headers_with_plots ? "grouped" : "original");
    separator = true;
  }
  PENDING_BOOL("dynamic_info", has_gpu_info_bar)
  PENDING_BOOL("static_info", has_all_info_bar)
  PENDING_BOOL("plot_left_to_right", plot_left_to_right)
  PENDING_BOOL("processes_hidden", hide_processes_list)
  PENDING_BOOL("headers_hidden", hide_device_headers)
  PENDING_BOOL("plots_hidden", hide_plots)
  PENDING_BOOL("function_bar_hidden", hide_function_bar)
  PENDING_BOOL("legend_values", plot_legend_values)
#undef PENDING_BOOL
  if (applied->plot_style != edited->plot_style) {
    fprintf(stream, "%s\"plot_style\":\"%s\"", separator ? "," : "",
            edited->plot_style == nvtop_plot_style_braille ? "braille" : "legacy");
    separator = true;
  }
  if (applied->process_fields_displayed != edited->process_fields_displayed) {
    fprintf(stream, "%s\"process_fields_mask\":%d", separator ? "," : "", edited->process_fields_displayed);
    separator = true;
  }
  bool metrics_changed = false;
  for (unsigned i = 0; i < interface->total_dev_count; ++i)
    metrics_changed |= applied->gpu_specific_opts[i].to_draw != edited->gpu_specific_opts[i].to_draw;
  if (metrics_changed) {
    fprintf(stream, "%s\"metrics_masks\":[", separator ? "," : "");
    for (unsigned i = 0; i < interface->total_dev_count; ++i)
      fprintf(stream, "%s%d", i ? "," : "", edited->gpu_specific_opts[i].to_draw);
    fputc(']', stream);
  }
  fputc('}', stream);
}

static char *capture_preview_report(const struct nvtop_interface *interface, unsigned simulation_extra_rows) {
  char *report = NULL;
  size_t length = 0;
  FILE *stream = open_memstream(&report, &length);
  if (!stream)
    return NULL;
  // The settings describe the layout on screen. Setup edits not applied yet,
  // as long as it is open, are listed apart under "pending".
  const nvtop_interface_option *options = &interface->applied_options;
  fprintf(
      stream,
      "{\"version\":1,\"terminal\":{\"rows\":%d,\"cols\":%d},\"coordinates\":\"zero-based cells from top-left\","
      "\"layout\":\"%s\",\"total_gpus\":%u,\"monitored_gpus\":%u,\"simulation_extra_rows\":%u,"
      "\"extra_header_rows\":%u,\"sriov_header_rows\":%u,\"dynamic_info\":%s,\"static_info\":%s,\"plot_style\":\"%s\","
      "\"meter_style\":\"%s\",\"plot_left_to_right\":%s,\"processes_hidden\":%s,\"process_fields_mask\":%d,"
      "\"headers_hidden\":%s,\"plots_hidden\":%s,\"function_bar_hidden\":%s,\"legend_values\":%s,"
      "\"devices\":[",
      getmaxy(stdscr), getmaxx(stdscr), options->group_headers_with_plots ? "grouped" : "original",
      interface->total_dev_count, interface->monitored_dev_count, simulation_extra_rows, interface->extra_info_rows,
      interface->sriov_rows, options->has_gpu_info_bar ? "true" : "false", options->has_all_info_bar ? "true" : "false",
      options->plot_style == nvtop_plot_style_braille ? "braille" : "legacy",
      // Headers draw the meters with the current style, setup open or not
      interface->options.meter_style == nvtop_meter_style_graphical ? "graphical" : "legacy",
      options->plot_left_to_right ? "true" : "false", options->hide_processes_list ? "true" : "false",
      options->process_fields_displayed, options->hide_device_headers ? "true" : "false",
      options->hide_plots ? "true" : "false", options->hide_function_bar ? "true" : "false",
      options->plot_legend_values ? "true" : "false");
  for (unsigned i = 0; i < interface->total_dev_count; ++i) {
    const nvtop_interface_gpu_opts *gpu = &options->gpu_specific_opts[i];
    bool monitored = i < interface->monitored_dev_count;
    // PCI identifiers are generated by the simulator and need no JSON escaping.
    fprintf(stream, "%s{\"id\":%u,\"pci\":\"%s\",\"monitored\":%s,\"metrics_mask\":%d,\"metric_count\":%u,\"header\":",
            i ? "," : "", i, gpu->linkedGpu->pdev, monitored ? "true" : "false", gpu->to_draw,
            plot_count_draw_info(gpu->to_draw));
    if (monitored && interface->devices_win[i].name_win)
      write_preview_header(stream, &interface->devices_win[i]);
    else
      fputs("null", stream);
    fputc('}', stream);
  }
  fputs("],\"plots\":[", stream);
  for (unsigned i = 0; i < interface->num_plots; ++i) {
    const struct plot_window *plot = &interface->plots[i];
    fprintf(stream, "%s{\"id\":%u,\"bounds\":", i ? "," : "", i);
    write_preview_window(stream, plot->win);
    fputs(",\"inner\":", stream);
    write_preview_window(stream, plot->plot_window);
    fputs(",\"device_ids\":[", stream);
    for (unsigned j = 0; j < plot->num_devices_to_plot; ++j)
      fprintf(stream, "%s%u", j ? "," : "", plot->devices_ids[j]);
    fputs("]}", stream);
  }
  fputs("],\"processes\":", stream);
  write_preview_window(stream, interface->process.process_win);
  // What the keys and the mouse select in the process list. The sort follows
  // the options being edited, as the list does.
  static const char *option_window_states[] = {"hidden", "kill", "sort", "filter"};
  const struct process_window *process = &interface->process;
  fprintf(stream,
          ",\"process_list\":{\"selected_row\":%u,\"selected_pid\":%d,\"offset\":%u,\"rows\":%u,"
          "\"sort_field\":%d,\"sort_descending\":%s,\"option_window\":\"%s\",\"option_row\":%u},"
          "\"mouse_support\":%s,\"update_interval\":%d,\"meter_levels\":{\"yellow_from\":%u,\"red_from\":%u}",
          process->selected_row, (int)process->selected_pid, process->offset, process->displayed_count,
          interface->options.process_sort_count ? (int)interface->options.process_sort_fields[0] : -1,
          interface->options.sort_descending_order ? "true" : "false",
          option_window_states[process->option_window.state], process->option_window.selected_row,
          interface->options.mouse_support ? "true" : "false", interface->options.update_interval,
          interface->options.meter_levels.yellow_from, interface->options.meter_levels.red_from);
  write_pending_settings(stream, interface);
  fprintf(stream, ",\"setup\":{\"visible\":%s,\"section\":%d,\"level\":%u,\"selected\":[%u,%u],\"bounds\":",
          interface->setup_win.visible ? "true" : "false", (int)interface->setup_win.selected_section,
          interface->setup_win.indentation_level, interface->setup_win.options_selected[0],
          interface->setup_win.options_selected[1]);
  write_preview_window(stream, interface->setup_win.clean_space);
  fputs("},\"shortcuts\":", stream);
  write_preview_window(stream, interface_shortcut_bar_visible(interface) ? interface->shortcut_window : NULL);
  fputc('}', stream);
  bool failed = ferror(stream);
  if (fclose(stream) || failed) {
    free(report);
    return NULL;
  }
  return report;
}

int main(int argc, char **argv) {
  unsigned gpu_count = 4, metric_counts[MAX_CHARTS] = {2}, metric_count = 1, extra_rows = 0;
  unsigned sriov_vfs[MAX_CHARTS] = {0}, sriov_vfs_count = 0;
  bool original_layout = false, hide_processes = false, hide_headers = false, hide_plots = false;
  bool hide_function_bar = false, no_mouse = false;
  static const struct option options[] = {{"gpus", required_argument, NULL, 'g'},
                                          {"metrics", required_argument, NULL, 'm'},
                                          {"extra-rows", required_argument, NULL, 'e'},
                                          {"sriov-vfs", required_argument, NULL, 'v'},
                                          {"legacy-layout", no_argument, NULL, 'l'},
                                          {"no-headers", no_argument, NULL, 'H'},
                                          {"no-plot", no_argument, NULL, 'p'},
                                          {"no-processes", no_argument, NULL, 'P'},
                                          {"no-function-bar", no_argument, NULL, 'F'},
                                          {"no-mouse", no_argument, NULL, 'M'},
                                          {"help", no_argument, NULL, 'h'},
                                          {NULL, 0, NULL, 0}};
  int option;
  while ((option = getopt_long(argc, argv, "pP", options, NULL)) != -1) {
    switch (option) {
    case 'g':
      if (!parse_unsigned(optarg, 1, MAX_CHARTS, &gpu_count))
        goto invalid_arguments;
      break;
    case 'm':
      if (!parse_metrics(optarg, metric_counts, &metric_count))
        goto invalid_arguments;
      break;
    case 'e':
      if (!parse_unsigned(optarg, 0, 3, &extra_rows))
        goto invalid_arguments;
      break;
    case 'v':
      if (!parse_sriov_vfs(optarg, sriov_vfs, &sriov_vfs_count))
        goto invalid_arguments;
      break;
    case 'l':
      original_layout = true;
      break;
    case 'p':
      hide_plots = true;
      break;
    case 'P':
      hide_processes = true;
      break;
    case 'F': // --no-function-bar
      hide_function_bar = true;
      break;
    case 'H': // --no-headers
      hide_headers = true;
      break;
    case 'M': // --no-mouse
      no_mouse = true;
      break;
    case 'h':
      fputs(help, stdout);
      return EXIT_SUCCESS;
    default:
      goto invalid_arguments;
    }
  }
  if (optind != argc)
    goto invalid_arguments;
  if (!isatty(STDIN_FILENO) || !isatty(STDOUT_FILENO)) {
    fputs("Run the layout preview in an interactive terminal.\n", stderr);
    return EXIT_FAILURE;
  }

  setlocale(LC_CTYPE, "");
  setenv("ESCDELAY", "10", 1);
  struct sigaction action = {.sa_handler = handle_signal};
  sigemptyset(&action.sa_mask);
  if (sigaction(SIGINT, &action, NULL) || sigaction(SIGTERM, &action, NULL) || sigaction(SIGWINCH, &action, NULL)) {
    perror("Cannot install preview signal handlers");
    return EXIT_FAILURE;
  }

  struct simulated_gpu *gpus = calloc(gpu_count, sizeof(*gpus));
  if (!gpus) {
    perror("Cannot allocate simulated GPUs");
    return EXIT_FAILURE;
  }
  LIST_HEAD(monitored);
  LIST_HEAD(unmonitored);
  for (unsigned i = 0; i < gpu_count; ++i) {
    initialize_simulated_gpu(&gpus[i], i, extra_rows);
    if (i < sriov_vfs_count)
      initialize_simulated_sriov(&gpus[i], i, sriov_vfs[i]);
    update_simulated_gpu(&gpus[i], i, 0.0);
    list_add_tail(&gpus[i].info.list, &monitored);
  }

  nvtop_interface_option interface_options = {0};
  alloc_interface_options_internals(NULL, gpu_count, &monitored, &interface_options);
  free(interface_options.config_file_location);
  interface_options.config_file_location = NULL;
  interface_options.group_headers_with_plots = !original_layout;
  interface_options.hide_processes_list = hide_processes;
  interface_options.hide_device_headers = hide_headers;
  interface_options.hide_plots = hide_plots;
  interface_options.hide_function_bar = hide_function_bar;
  interface_options.mouse_support = !no_mouse;
  interface_options.process_fields_displayed = process_default_displayed_field();
  interface_options.has_gpu_info_bar = extra_rows > 0;
  interface_options.has_all_info_bar = extra_rows > 1;
  interface_options.update_interval = 200;
  static const enum plot_information metrics[] = {plot_gpu_rate, plot_gpu_mem_rate, plot_gpu_temperature,
                                                  plot_gpu_power_draw_rate};
  for (unsigned i = 0; i < gpu_count; ++i) {
    for (unsigned metric = 0; metric < metric_counts[i % metric_count]; ++metric)
      interface_options.gpu_specific_opts[i].to_draw =
          plot_add_draw_info(metrics[metric], interface_options.gpu_specific_opts[i].to_draw);
  }

  unsigned monitored_count = gpu_count;
  struct nvtop_interface *interface =
      initialize_curses(gpu_count, gpu_count, interface_largest_gpu_name(&monitored), interface_options);
  // Fill the charts before the first frame so the preview is useful immediately.
  for (unsigned sample = 0; sample < 180; ++sample) {
    for (unsigned i = 0; i < gpu_count; ++i)
      update_simulated_gpu(&gpus[i], i, (double)sample * 0.2 - SIMULATED_HISTORY_SECONDS);
    save_current_data_to_ring(&monitored, interface);
  }
  nvtop_time start, last_sample;
  nvtop_get_current_time(&start);
  last_sample = start;
  bool dump_requested = false;
  char *report = NULL;
  enum preview_input_state input_state = preview_input_key;
  while (!exit_requested) {
    if (resize_requested) {
      resize_requested = 0;
      update_window_size_to_terminal_size(interface);
    }
    interface_check_monitored_gpu_change(&interface, gpu_count, &monitored_count, &monitored, &unmonitored);
    nvtop_time now;
    nvtop_get_current_time(&now);
    unsigned interval = interface_update_interval(interface);
    if (nvtop_difftime(last_sample, now) * 1000 >= interval) {
      for (unsigned i = 0; i < gpu_count; ++i)
        update_simulated_gpu(&gpus[i], i, nvtop_difftime(start, now));
      save_current_data_to_ring(&monitored, interface);
      last_sample = now;
    }
    draw_gpu_info_ncurses(monitored_count, &monitored, interface);
    draw_preview_shortcuts(interface, monitored_count);
    int key = read_preview_key(&input_state, interval);
    // A click can stand for a key, then handled as typed or as a preview shortcut
    key = interface_decode_key(key, interface);
    if (key == KEY_RESIZE) {
      // Refreshing after the signal handler's rebuild can queue another resize.
      // Avoid restoring cooked terminal input a second time as typing resumes.
      if (getbegy(interface->shortcut_window) != getmaxy(stdscr) - 1 ||
          getmaxx(interface->shortcut_window) != getmaxx(stdscr))
        update_window_size_to_terminal_size(interface);
      continue;
    }
    if (!interface->help_visible && !interface_is_typing_text(interface)) {
      if (key == 'd') {
        dump_requested = true;
        report = capture_preview_report(interface, extra_rows);
        break;
      }
      if (key == 't' && !interface->setup_win.visible) {
        interface->options.group_headers_with_plots = !interface->options.group_headers_with_plots;
        update_window_size_to_terminal_size(interface);
        continue;
      }
    }
    // Simulated PIDs must never reach the signal menu
    if (interface_dispatch_key(key, interface, 0) == interface_input_quit)
      break;
  }
  clean_ncurses(interface, false);
  free(gpus);
  if (dump_requested) {
    if (!report) {
      fputs("Cannot capture the preview layout report.\n", stderr);
      return EXIT_FAILURE;
    }
    printf("\nPaste the following line with a description of the problem:\nNVTOP_LAYOUT_REPORT %s\n", report);
    free(report);
  }
  return EXIT_SUCCESS;

invalid_arguments:
  fputs(help, stderr);
  return EXIT_FAILURE;
}
