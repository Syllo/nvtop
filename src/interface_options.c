/*
 *
 * Copyright (C) 2021 Maxime Schmitt <maxime.schmitt91@gmail.com>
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

#include "nvtop/interface_options.h"
#include "ini.h"
#include "nvtop/extract_gpuinfo.h"
#include "nvtop/interface_common.h"

#include <assert.h>
#include <ctype.h>
#include <errno.h>
#include <fcntl.h>
#include <libgen.h>
#include <limits.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <strings.h>
#include <sys/stat.h>
#include <unistd.h>

char config_file_path[PATH_MAX];
const char config_file_location[] = "nvtop/interface.ini";
const char config_conf_path[] = ".config";

static const char *default_config_path(void) {
  char *xdg_config_dir = getenv("XDG_CONFIG_HOME");
  size_t conf_path_length = 0;
  if (!xdg_config_dir) {
    // XDG config dir not set, default to $HOME/.config
    xdg_config_dir = getenv("HOME");
    if (!xdg_config_dir)
            return NULL;
    conf_path_length = sizeof(config_conf_path);
  }
  size_t xdg_path_length = strlen(xdg_config_dir);
  if (xdg_path_length < PATH_MAX - conf_path_length - sizeof(config_file_location)) {
    strcpy(config_file_path, xdg_config_dir);
    config_file_path[xdg_path_length] = '/';
    if (conf_path_length) {
      strcpy(config_file_path + xdg_path_length + 1, config_conf_path);
      config_file_path[xdg_path_length + conf_path_length] = '/';
    }
    strcpy(config_file_path + xdg_path_length + 1 + conf_path_length, config_file_location);
    return config_file_path;
  } else {
    return NULL;
  }
}

unsigned interface_check_and_fix_monitored_gpus(unsigned num_devices, struct list_head *monitoredGpu,
                                                struct list_head *nonMonitoredGpu, nvtop_interface_option *options) {
  // The array in options->gpu_specifi_opts is kept in sync with the lists
  unsigned idx = 0;
  struct gpu_info *device, *list_tmp;
  list_for_each_entry_safe(device, list_tmp, monitoredGpu, list) {
    assert(idx <= num_devices);
    if (options->gpu_specific_opts[idx].doNotMonitor) {
      list_move_tail(&device->list, nonMonitoredGpu);
      nvtop_interface_gpu_opts saveInfo = options->gpu_specific_opts[idx];
      memmove(&options->gpu_specific_opts[idx], &options->gpu_specific_opts[idx + 1],
              (num_devices - idx - 1) * sizeof(*options->gpu_specific_opts));
      options->gpu_specific_opts[num_devices - 1] = saveInfo;
    } else {
      idx++;
    }
  }
  unsigned numMonitored = idx;
  // The devices that become monitored start being refreshed
  nvtop_time now;
  nvtop_get_current_time(&now);
  list_for_each_entry_safe(device, list_tmp, nonMonitoredGpu, list) {
    assert(idx <= num_devices);
    if (!options->gpu_specific_opts[idx].doNotMonitor) {
      list_move_tail(&device->list, monitoredGpu);
      gpuinfo_start_device_pacing(device, now);
      nvtop_interface_gpu_opts saveInfo = options->gpu_specific_opts[idx];
      for (unsigned nonMonPred = idx; nonMonPred > numMonitored; --nonMonPred) {
        options->gpu_specific_opts[nonMonPred] = options->gpu_specific_opts[nonMonPred - 1];
      }
      options->gpu_specific_opts[numMonitored] = saveInfo;
      numMonitored++;
    }
    idx++;
  }
  assert(idx == num_devices);
  // We keep at least one monitored gpu at all times
  if (num_devices > 0 && numMonitored == 0) {
    assert(list_empty(monitoredGpu));
    struct gpu_info *first = list_first_entry(nonMonitoredGpu, struct gpu_info, list);
    list_move(&first->list, monitoredGpu);
    gpuinfo_start_device_pacing(first, now);
    options->gpu_specific_opts[0].doNotMonitor = false;
    numMonitored++;
  }
  list_for_each_entry(device, monitoredGpu, list) { gpuinfo_set_device_monitored(device, true); }
  list_for_each_entry(device, nonMonitoredGpu, list) {
    gpuinfo_set_device_monitored(device, false);
    device->processes_count = 0;
  }
  return numMonitored;
}

void alloc_interface_options_internals(char *config_location, unsigned num_devices, struct list_head *devices,
                                       nvtop_interface_option *options) {
  options->gpu_specific_opts = calloc(num_devices, sizeof(*options->gpu_specific_opts));
  if (!options->gpu_specific_opts) {
    perror("Cannot allocate memory: ");
    exit(EXIT_FAILURE);
  }
  unsigned idx = 0;
  struct gpu_info *device;
  list_for_each_entry(device, devices, list) { options->gpu_specific_opts[idx++].linkedGpu = device; }
  options->plot_left_to_right = false;
  options->use_color = true;
  options->encode_decode_hiding_timer = 30.;
  options->temperature_in_fahrenheit = false;
  options->show_hotspot_temperature = true;
  options->config_file_location = NULL;
  interface_set_process_sort(options, process_memory);
  options->sort_descending_order = true;
  options->update_interval = 1000;
  options->update_interval_edited = false;
  options->stream_update_interval = 0;
  options->process_fields_displayed = 0;
  options->has_monitored_set_changed = false;
  options->group_headers_with_plots = true;
  options->hide_device_headers = false;
  options->hide_plots = false;
  options->hide_function_bar = false;
  options->show_hostname = false;
  options->mouse_support = true;
  options->let_devices_sleep = true;
  options->sleep_after = DEVICE_PM_DEFAULT_HOLD_S;
  options->filter_nvtop_pid = true;
  options->imported_processes = false;
  options->hide_processes_list = false;
  options->show_graphical_processes = true;
  options->show_compute_processes = true;
  options->show_video_processes = true;
  options->show_idle_processes = true;
  options->show_unknown_processes = true;
  options->filter_user_name[0] = '\0';
  options->hide_user_names[0] = '\0';
  options->has_gpu_info_bar = false;
  options->has_all_info_bar = false;
  options->dynamic_memory_units = false;
  options->process_tree = nvtop_process_tree_auto;
  options->plot_legend_values = false;
  options->gpu_plot_color_idx[0] = 1;  // Cyan
  options->gpu_plot_color_idx[1] = 3;  // Yellow
  options->gpu_plot_color_idx[2] = 2;  // Green
  options->gpu_plot_color_idx[3] = 4;  // Blue
  options->plot_style = nvtop_plot_style_braille;
  options->meter_style = nvtop_meter_style_graphical;
  options->meter_effective_load = true;
  options->sriov_details = nvtop_sriov_details_full;
  options->meter_levels = (struct nvtop_meter_levels){.yellow = true, .red = true, .yellow_from = 75, .red_from = 90};
  options->foreign_devices = false;
  options->config_state = NULL;
  if (config_location) {
    options->config_file_location = malloc(strlen(config_location) + 1);
    if (!options->config_file_location) {
      perror("Cannot allocate memory: ");
      exit(EXIT_FAILURE);
    }
    strcpy(options->config_file_location, config_location);
  } else {
    const char *default_path = default_config_path();
    if (default_path) {
      options->config_file_location = malloc(strlen(default_path) + 1);
      if (!options->config_file_location) {
	perror("Cannot allocate memory: ");
	exit(EXIT_FAILURE);
      }
      strcpy(options->config_file_location, default_path);
    }
  }
}

int interface_effective_update_interval(const nvtop_interface_option *options) {
  return options->update_interval > options->stream_update_interval ? options->update_interval
                                                                    : options->stream_update_interval;
}

unsigned interface_clamp_sleep_after(unsigned seconds) {
  if (seconds < DEVICE_PM_MIN_HOLD_S)
    return DEVICE_PM_MIN_HOLD_S;
  return seconds > DEVICE_PM_MAX_HOLD_S ? DEVICE_PM_MAX_HOLD_S : seconds;
}

bool interface_set_hidden_users(nvtop_interface_option *options, const char *input) {
  char normalized[sizeof(options->hide_user_names)];
  size_t used = 0;
  while (isspace((unsigned char)*input))
    input++;
  if (!*input) {
    options->hide_user_names[0] = '\0';
    return true;
  }
  for (;;) {
    while (isspace((unsigned char)*input))
      input++;
    const char *end = input + strcspn(input, ",");
    const char *name_end = end;
    while (name_end > input && isspace((unsigned char)name_end[-1]))
      name_end--;
    if (name_end == input)
      return false;
    for (const char *p = input; p < name_end; p++)
      if (isspace((unsigned char)*p) || iscntrl((unsigned char)*p))
        return false;
    size_t length = name_end - input;
    size_t separator = used ? 1 : 0;
    if (length >= sizeof(normalized) - used - separator)
      return false;
    if (separator)
      normalized[used++] = ',';
    memcpy(normalized + used, input, length);
    used += length;
    if (!*end)
      break;
    input = end + 1;
  }
  normalized[used] = '\0';
  memcpy(options->hide_user_names, normalized, used + 1);
  return true;
}

bool interface_set_filter_user(nvtop_interface_option *options, const char *input) {
  while (isspace((unsigned char)*input))
    input++;
  size_t length = strlen(input);
  while (length && isspace((unsigned char)input[length - 1]))
    length--;
  if (length >= sizeof(options->filter_user_name))
    return false;
  for (size_t i = 0; i < length; i++)
    if (isspace((unsigned char)input[i]) || iscntrl((unsigned char)input[i]))
      return false;
  memcpy(options->filter_user_name, input, length);
  options->filter_user_name[length] = '\0';
  return true;
}

void interface_set_process_sort(nvtop_interface_option *options, enum process_field field) {
  memset(options->process_sort_fields, 0, sizeof(options->process_sort_fields));
  options->process_sort_count = field >= process_pid && field < process_field_count ? 1 : 0;
  if (options->process_sort_count)
    options->process_sort_fields[0] = field;
}

unsigned interface_process_sort_priority(const nvtop_interface_option *options, enum process_field field) {
  for (unsigned i = 0; i < options->process_sort_count; ++i)
    if (options->process_sort_fields[i] == field)
      return i + 1;
  return 0;
}

void interface_toggle_process_sort(nvtop_interface_option *options, enum process_field field) {
  if (field < process_pid || field >= process_field_count ||
      !process_is_field_displayed(field, options->process_fields_displayed))
    return;
  unsigned priority = interface_process_sort_priority(options, field);
  if (priority) {
    if (options->process_sort_count == 1)
      return;
    memmove(&options->process_sort_fields[priority - 1], &options->process_sort_fields[priority],
            (options->process_sort_count - priority) * sizeof(*options->process_sort_fields));
    options->process_sort_count--;
  } else if (options->process_sort_count < process_field_count) {
    options->process_sort_fields[options->process_sort_count++] = field;
  }
}

void interface_move_process_sort(nvtop_interface_option *options, enum process_field field, bool higher) {
  unsigned priority = interface_process_sort_priority(options, field);
  if (!priority || (higher && priority == 1) || (!higher && priority == options->process_sort_count))
    return;
  unsigned other = higher ? priority - 2 : priority;
  options->process_sort_fields[priority - 1] = options->process_sort_fields[other];
  options->process_sort_fields[other] = field;
}

void interface_normalize_process_sort(nvtop_interface_option *options, process_field_displayed displayed_fields) {
  unsigned kept = 0;
  process_field_displayed seen = 0;
  for (unsigned i = 0; i < options->process_sort_count && i < process_field_count; ++i) {
    enum process_field field = options->process_sort_fields[i];
    if (field < process_pid || field >= process_field_count || !process_is_field_displayed(field, displayed_fields) ||
        process_is_field_displayed(field, seen))
      continue;
    options->process_sort_fields[kept++] = field;
    seen = process_add_field_to_display(field, seen);
  }
  options->process_sort_count = kept;
  if (!kept)
    interface_set_process_sort(options, process_default_sort_by_from(displayed_fields));
}

// The keys of a [Device] section with a valid value, or those to write
struct nvtop_config_device_keys {
  bool monitor;
  bool show_system_memory;
  bool plots; // ShownInfo, all its values together
};

static bool any_device_key(struct nvtop_config_device_keys keys) {
  return keys.monitor || keys.show_system_memory || keys.plots;
}

// The options of a [Device] section that is saved back as read: that of a
// device of the configuration that is not among those loaded, or the
// defaults without Pdev. A section without any valid key is dropped.
struct nvtop_config_kept_section {
  // Its linkedGpu is NULL. With keys.plots, to_draw holds the plots of the
  // section, possibly none.
  nvtop_interface_gpu_opts options;
  struct nvtop_config_device_keys keys;
};

struct nvtop_config_other_device {
  char pdev[PDEV_LEN];
  struct nvtop_config_kept_section section;
};

struct nvtop_config_state {
  // The [Device] section without Pdev: each key it sets is the default of the
  // devices whose own section does not set it
  struct nvtop_config_kept_section default_device;
  // The devices of the configuration that are not loaded, or all of them for
  // foreign devices
  struct nvtop_config_other_device *other_devices;
  unsigned other_devices_count;
  // The options as the configuration gave them, then once the command line
  // changed them, when kept. Their gpu_specific_opts are copies, in the order
  // of the devices at that time, and their config_state is NULL.
  bool has_configuration, has_command_line;
  unsigned num_devices;
  nvtop_interface_option configuration, command_line;
  // The configuration as saving would write it, to tell whether anything
  // changed during the run
  char *configuration_text;
};

static void *checked_alloc(void *allocated) {
  if (!allocated) {
    perror("Cannot allocate memory: ");
    exit(EXIT_FAILURE);
  }
  return allocated;
}

static struct nvtop_config_state *config_state(nvtop_interface_option *options) {
  if (!options->config_state)
    options->config_state = checked_alloc(calloc(1, sizeof(*options->config_state)));
  return options->config_state;
}

// The index of the other device of this PCI address, added if new. The
// count of other devices when the address cannot be that of a device.
static unsigned other_device_index(nvtop_interface_option *options, const char *pdev) {
  struct nvtop_config_state *state = config_state(options);
  if (strlen(pdev) >= PDEV_LEN)
    return state->other_devices_count;
  for (unsigned i = 0; i < state->other_devices_count; ++i)
    if (strcmp(state->other_devices[i].pdev, pdev) == 0)
      return i;
  state->other_devices = checked_alloc(
      realloc(state->other_devices, (state->other_devices_count + 1) * sizeof(*state->other_devices)));
  struct nvtop_config_other_device *added = &state->other_devices[state->other_devices_count];
  *added = (struct nvtop_config_other_device){0};
  memcpy(added->pdev, pdev, strlen(pdev) + 1);
  return state->other_devices_count++;
}

// A copy of options, with a copy of their gpu_specific_opts, that has no
// config_state nor config_file_location of its own
static nvtop_interface_option copy_options(unsigned num_devices, const nvtop_interface_option *options) {
  nvtop_interface_option copy = *options;
  copy.gpu_specific_opts = checked_alloc(malloc((num_devices ? num_devices : 1) * sizeof(*copy.gpu_specific_opts)));
  memcpy(copy.gpu_specific_opts, options->gpu_specific_opts, num_devices * sizeof(*copy.gpu_specific_opts));
  copy.config_state = NULL;
  copy.config_file_location = NULL;
  return copy;
}

void free_interface_options_internals(nvtop_interface_option *options) {
  struct nvtop_config_state *state = options->config_state;
  if (state) {
    free(state->other_devices);
    free(state->configuration.gpu_specific_opts);
    free(state->command_line.gpu_specific_opts);
    free(state->configuration_text);
    free(state);
  }
  free(options->gpu_specific_opts);
  free(options->config_file_location);
  options->config_state = NULL;
  options->gpu_specific_opts = NULL;
  options->config_file_location = NULL;
}

struct nvtop_option_ini_data {
  unsigned num_devices;
  unsigned selectedGpu;
  // The [Device] section being read is that of this other device, when
  // selectedGpu is num_devices and it is less than other_devices_count
  unsigned other_device;
  nvtop_interface_option *options;
  // One per loaded device: the keys its own section set
  struct nvtop_config_device_keys *device_keys;
  // The keys of the [Device] section being read, applied once it ends: to
  // the device of its Pdev, or as the defaults without one
  struct nvtop_config_kept_section device_section_read;
  bool device_section_has_pdev;
  // The INI parser rejected a line of the section, which could be its Pdev
  bool device_section_rejected_line;
  // Its distinct ShownInfo values in their order: the limit of plots applies
  // to those of all the sections of a device, in the order of the file
  enum plot_information device_section_plots[plot_information_count + 1];
  unsigned device_section_plots_count;
};

static const char config_file_notice[] = "; nvtop writes this file on exit when a preference changed during the run.\n"
                                         "; Preferences can be edited here or in nvtop's setup window (F2).\n";

static const char general_section[] = "GeneralOption";
static const char general_value_use_color[] = "UseColor";
static const char general_value_update_interval[] = "UpdateInterval";
static const char general_group_headers_with_plots[] = "GroupHeadersWithPlots";
static const char general_hide_device_headers[] = "HideDeviceHeaders";
static const char general_hide_plots[] = "HidePlots";
static const char general_hide_function_bar[] = "HideFunctionBar";
static const char general_show_hostname[] = "ShowHostname";
static const char general_mouse_support[] = "MouseSupport";
static const char general_let_devices_sleep[] = "LetIdleDevicesSleep";
static const char general_sleep_after[] = "SleepAfterInactivity";

static const char header_section[] = "HeaderOption";
static const char header_value_use_fahrenheit[] = "UseFahrenheit";
static const char header_value_show_hotspot[] = "ShowHotspotTemperature";
static const char header_value_encode_decode_timer[] = "EncodeHideTimer";
static const char header_value_gpu_info_bar[] = "GPUInfoBar";
static const char header_value_all_info_bar[] = "AllInfoBar";
static const char header_value_meter_style[] = "MeterStyle";
static const char *header_meter_style_names[nvtop_meter_style_count] = {"graphical", "legacy"};
static const char header_value_meter_effective_load[] = "MeterEffectiveLoad";
static const char header_value_meter_yellow[] = "MeterYellow";
static const char header_value_meter_yellow_from[] = "MeterYellowFrom";
static const char header_value_meter_red[] = "MeterRed";
static const char header_value_meter_red_from[] = "MeterRedFrom";
static const char header_value_sriov_details[] = "SriovDetails";
static const char *header_sriov_details_names[nvtop_sriov_details_count] = {"full", "compact", "off"};

static const char chart_section[] = "ChartOption";
static const char chart_value_reverse[] = "ReverseChart";
static const char chart_value_graph_style[] = "GraphStyle";
static const char chart_value_legend_values[] = "LegendValues";
static const char *chart_graph_style_names[nvtop_plot_style_count] = {"fine", "legacy"};
static const char *chart_value_gpu_plot_color[MAX_LINES_PER_PLOT] = {
    "GpuPlotColor0", "GpuPlotColor1", "GpuPlotColor2", "GpuPlotColor3"};

static const char *plot_color_names[] = {
    "Red", "Cyan", "Green", "Yellow", "Blue", "Magenta", "White"};
static const unsigned plot_color_names_count = 7;

static const char process_list_section[] = "ProcessListOption";
static const char process_hide_nvtop_process_list[] = "HideNvtopProcessList";
static const char process_hide_nvtop_process[] = "HideNvtopProcess";
static const char process_value_dynamic_memory_units[] = "DynamicMemoryUnits";
static const char process_tree[] = "ProcessTree";
static const char *process_tree_names[nvtop_process_tree_count] = {"Auto", "Always"};
static const char process_show_graphical[] = "ShowGraphicalProcesses";
static const char process_show_compute[] = "ShowComputeProcesses";
static const char process_show_video[] = "ShowVideoProcesses";
static const char process_show_idle[] = "ShowIdleProcesses";
static const char process_show_unknown[] = "ShowUnknownProcesses";
static const char process_filter_user[] = "FilterUser";
static const char process_hide_users[] = "HideUsers";
static const char process_value_sortby[] = "SortBy";
static const char process_value_display_field[] = "DisplayField";
static const char *process_sortby_vals[process_field_count + 1] = {
    "pId",    "user",     "gpuId",   "type",   "gpuRate",     "encRate", "decRate",
    "memory", "cpuUsage", "cpuTime", "cpuMem", "elapsedTime", "cmdline", "none"};
static const char process_value_sort_order[] = "SortOrder";
static const char process_sort_descending[] = "descending";
static const char process_sort_ascending[] = "ascending";

static const char device_section[] = "Device";
static const char device_pdev[] = "Pdev";
static const char device_monitor[] = "Monitor";
static const char device_shown_value[] = "ShownInfo";
static const char device_show_system_memory[] = "ShowSystemMemory";
// The ShownInfo value of a plot, and "none" for plot_information_count
static const char *device_draw_val(enum plot_information info) {
  return info < plot_information_count ? plot_information_name(info) : "none";
}

static void parse_process_sort(const char *value, nvtop_interface_option *options) {
  if (strcmp(value, process_sortby_vals[process_field_count]) == 0) {
    options->process_sort_count = 0;
    return;
  }
  enum process_field fields[process_field_count];
  unsigned count = 0;
  process_field_displayed seen = 0;
  for (;;) {
    value += strspn(value, " \t");
    const char *end = value + strcspn(value, ",");
    const char *name_end = end;
    while (name_end > value && isspace((unsigned char)name_end[-1]))
      name_end--;
    enum process_field field;
    for (field = process_pid; field < process_field_count; ++field)
      if (strlen(process_sortby_vals[field]) == (size_t)(name_end - value) &&
          strncmp(value, process_sortby_vals[field], name_end - value) == 0)
        break;
    // Apply the entire list only when every name is valid and unique.
    if (field == process_field_count || process_is_field_displayed(field, seen) || count == process_field_count)
      return;
    fields[count++] = field;
    seen = process_add_field_to_display(field, seen);
    if (!*end)
      break;
    value = end + 1;
  }
  memcpy(options->process_sort_fields, fields, count * sizeof(*fields));
  options->process_sort_count = count;
}

// Values other than "true" and "false" leave the option unchanged
static void parse_boolean_value(const char *value, bool *option) {
  if (strcmp(value, "true") == 0)
    *option = true;
  else if (strcmp(value, "false") == 0)
    *option = false;
}

// Apply a key of a [Device] section other than ShownInfo to the options of
// its device, and add it to the keys of the section when the key and its
// value are valid
static void parse_device_option(const char *name, const char *value, nvtop_interface_gpu_opts *gpu_opts,
                                struct nvtop_config_device_keys *keys) {
  bool boolean_value = strcmp(value, "true") == 0 || strcmp(value, "false") == 0;
  if (strcmp(name, device_monitor) == 0) {
    bool monitor = !gpu_opts->doNotMonitor;
    parse_boolean_value(value, &monitor);
    gpu_opts->doNotMonitor = !monitor;
    keys->monitor = keys->monitor || boolean_value;
  } else if (strcmp(name, device_show_system_memory) == 0) {
    parse_boolean_value(value, &gpu_opts->show_system_memory);
    keys->show_system_memory = keys->show_system_memory || boolean_value;
  }
}

// The keys set in from replace those of options
static void apply_device_keys(nvtop_interface_gpu_opts *options, const nvtop_interface_gpu_opts *from,
                              struct nvtop_config_device_keys keys) {
  if (keys.monitor)
    options->doNotMonitor = from->doNotMonitor;
  if (keys.show_system_memory)
    options->show_system_memory = from->show_system_memory;
  if (keys.plots)
    options->to_draw = from->to_draw;
}

// The options of a device that its own [Device] section does not set: the
// defaults of nvtop, with the plots of its backend, and those that the
// [Device] section without Pdev sets. Saving writes only the options of a
// loaded device that differ from them, so that it follows the defaults
// otherwise. A foreign device is always monitored: Monitor in the defaults,
// as with only the devices of a Pdev section monitored, would hide a replay.
static nvtop_interface_gpu_opts inherited_gpu_opts(const struct nvtop_config_state *state, struct gpu_info *gpu,
                                                   bool foreign) {
  nvtop_interface_gpu_opts inherited = {.to_draw = plot_device_default_draw_info(gpu), .linkedGpu = gpu};
  if (state) {
    struct nvtop_config_device_keys keys = state->default_device.keys;
    keys.monitor = keys.monitor && !foreign;
    apply_device_keys(&inherited, &state->default_device.options, keys);
  }
  return inherited;
}

nvtop_interface_gpu_opts interface_options_device_defaults(const nvtop_interface_option *options,
                                                           struct gpu_info *gpu) {
  return inherited_gpu_opts(options->config_state, gpu, options->foreign_devices);
}

// A ShownInfo value of the [Device] section being read
static void read_device_plot(struct nvtop_option_ini_data *ini_data, const char *value) {
  for (enum plot_information j = plot_gpu_rate; j < plot_information_count + 1; ++j) {
    if (strcmp(value, device_draw_val(j)) == 0) {
      ini_data->device_section_read.keys.plots = true;
      for (unsigned i = 0; i < ini_data->device_section_plots_count; ++i)
        if (ini_data->device_section_plots[i] == j)
          return;
      ini_data->device_section_plots[ini_data->device_section_plots_count++] = j;
      return;
    }
  }
}

// The keys read replace the options of to, but the plots of several
// sections of the same device add up, up to the limit of plots
static void merge_device_section(nvtop_interface_gpu_opts *to, struct nvtop_config_device_keys *to_keys,
                                 const struct nvtop_option_ini_data *ini_data) {
  const struct nvtop_config_kept_section *read = &ini_data->device_section_read;
  struct nvtop_config_device_keys other_keys = read->keys;
  other_keys.plots = false;
  apply_device_keys(to, &read->options, other_keys);
  if (read->keys.plots) {
    plot_info_to_draw to_draw = to_keys->plots ? to->to_draw : 0;
    for (unsigned i = 0; i < ini_data->device_section_plots_count; ++i)
      if (ini_data->device_section_plots[i] < plot_information_count)
        to_draw = plot_add_draw_info(ini_data->device_section_plots[i], to_draw);
    to->to_draw = to_draw;
  }
  to_keys->monitor = to_keys->monitor || read->keys.monitor;
  to_keys->show_system_memory = to_keys->show_system_memory || read->keys.show_system_memory;
  to_keys->plots = to_keys->plots || read->keys.plots;
}

// Apply the keys read since the [Device] section or its last Pdev started
static void flush_device_section(struct nvtop_option_ini_data *ini_data) {
  struct nvtop_config_state *state = config_state(ini_data->options);
  if (!ini_data->device_section_has_pdev) {
    // Rather than make the options of a device the defaults of all, a section
    // that may have lost its Pdev is dropped
    if (!ini_data->device_section_rejected_line)
      merge_device_section(&state->default_device.options, &state->default_device.keys, ini_data);
  } else if (ini_data->selectedGpu < ini_data->num_devices)
    merge_device_section(&ini_data->options->gpu_specific_opts[ini_data->selectedGpu],
                         &ini_data->device_keys[ini_data->selectedGpu], ini_data);
  else if (ini_data->other_device < state->other_devices_count)
    merge_device_section(&state->other_devices[ini_data->other_device].section.options,
                         &state->other_devices[ini_data->other_device].section.keys, ini_data);
  ini_data->device_section_read = (struct nvtop_config_kept_section){0};
  ini_data->device_section_plots_count = 0;
}

// The keys before the first Pdev of a section also belong to its device, and
// those after another Pdev to that of this one
static void select_pdev_device(struct nvtop_option_ini_data *ini_data, const char *pdev) {
  if (ini_data->device_section_has_pdev)
    flush_device_section(ini_data);
  ini_data->device_section_has_pdev = true;
  ini_data->selectedGpu = ini_data->num_devices;
  for (unsigned i = 0; !ini_data->options->foreign_devices && i < ini_data->num_devices; ++i) {
    if (strcmp(ini_data->options->gpu_specific_opts[i].linkedGpu->pdev, pdev) == 0) {
      ini_data->selectedGpu = i;
      break;
    }
  }
  if (ini_data->selectedGpu == ini_data->num_devices)
    ini_data->other_device = other_device_index(ini_data->options, pdev);
}

static int nvtop_option_ini_handler(void *user, const char *section, const char *name, const char *value) {
  struct nvtop_option_ini_data *ini_data = (struct nvtop_option_ini_data *)user;
  if (!name) {
    // The parser rejected a line of the current section
    if (value) {
      ini_data->device_section_rejected_line = true;
      return 1;
    }
    // A new section starts: apply the keys of the previous [Device] section
    flush_device_section(ini_data);
    ini_data->device_section_has_pdev = false;
    ini_data->device_section_rejected_line = false;
    return 1;
  }
  // Per-Device Sections: with a Pdev, those of its device, and without, the
  // defaults of the options a device does not set
  if (strcmp(section, device_section) == 0) {
    if (strcmp(name, device_pdev) == 0)
      select_pdev_device(ini_data, value);
    else if (strcmp(name, device_shown_value) == 0)
      read_device_plot(ini_data, value);
    // A misspelled Pdev, or one without '=' that the parser split at the
    // first ':' of its address, may have lost the Pdev of the section
    else if (strncasecmp(name, device_pdev, strlen(device_pdev)) == 0)
      ini_data->device_section_rejected_line = true;
    else
      parse_device_option(name, value, &ini_data->device_section_read.options, &ini_data->device_section_read.keys);
    return 1;
  }
  // General Options
  if (strcmp(section, general_section) == 0) {
    if (strcmp(name, general_hide_device_headers) == 0) {
      parse_boolean_value(value, &ini_data->options->hide_device_headers);
    }
    if (strcmp(name, general_hide_plots) == 0) {
      parse_boolean_value(value, &ini_data->options->hide_plots);
    }
    if (strcmp(name, general_hide_function_bar) == 0) {
      parse_boolean_value(value, &ini_data->options->hide_function_bar);
    }
    if (strcmp(name, general_show_hostname) == 0) {
      parse_boolean_value(value, &ini_data->options->show_hostname);
    }
    if (strcmp(name, general_mouse_support) == 0) {
      parse_boolean_value(value, &ini_data->options->mouse_support);
    }
    if (strcmp(name, general_let_devices_sleep) == 0) {
      parse_boolean_value(value, &ini_data->options->let_devices_sleep);
    }
    if (strcmp(name, general_sleep_after) == 0) {
      unsigned seconds;
      if (sscanf(value, "%u", &seconds) == 1)
        ini_data->options->sleep_after = interface_clamp_sleep_after(seconds);
    }
    if (strcmp(name, general_group_headers_with_plots) == 0) {
      parse_boolean_value(value, &ini_data->options->group_headers_with_plots);
    }
    if (strcmp(name, general_value_use_color) == 0) {
      parse_boolean_value(value, &ini_data->options->use_color);
    }
    if (strcmp(name, general_value_update_interval) == 0) {
      int update_interval;
      if (sscanf(value, "%d", &update_interval) == 1)
        ini_data->options->update_interval = update_interval;
    }
  }
  // Header Options
  if (strcmp(section, header_section) == 0) {
    if (strcmp(name, header_value_use_fahrenheit) == 0) {
      parse_boolean_value(value, &ini_data->options->temperature_in_fahrenheit);
    }
    if (strcmp(name, header_value_show_hotspot) == 0) {
      parse_boolean_value(value, &ini_data->options->show_hotspot_temperature);
    }
    if (strcmp(name, header_value_encode_decode_timer) == 0) {
      double value_double;
      if (sscanf(value, "%le", &value_double) == 1)
        ini_data->options->encode_decode_hiding_timer = value_double;
    }
    if (strcmp(name, header_value_gpu_info_bar) == 0) {
      parse_boolean_value(value, &ini_data->options->has_gpu_info_bar);
    }
    if (strcmp(name, header_value_all_info_bar) == 0) {
      parse_boolean_value(value, &ini_data->options->has_all_info_bar);
    }
    if (strcmp(name, header_value_meter_style) == 0) {
      for (unsigned i = 0; i < nvtop_meter_style_count; ++i) {
        if (strcmp(value, header_meter_style_names[i]) == 0)
          ini_data->options->meter_style = (enum nvtop_meter_style)i;
      }
    }
    if (strcmp(name, header_value_meter_effective_load) == 0) {
      parse_boolean_value(value, &ini_data->options->meter_effective_load);
    }
    if (strcmp(name, header_value_sriov_details) == 0) {
      for (unsigned i = 0; i < nvtop_sriov_details_count; ++i) {
        if (strcmp(value, header_sriov_details_names[i]) == 0)
          ini_data->options->sriov_details = (enum nvtop_sriov_details)i;
      }
    }
    if (strcmp(name, header_value_meter_yellow) == 0 || strcmp(name, header_value_meter_red) == 0) {
      bool *enabled = strcmp(name, header_value_meter_yellow) == 0 ? &ini_data->options->meter_levels.yellow
                                                                   : &ini_data->options->meter_levels.red;
      parse_boolean_value(value, enabled);
    }
    if (strcmp(name, header_value_meter_yellow_from) == 0 || strcmp(name, header_value_meter_red_from) == 0) {
      unsigned *from = strcmp(name, header_value_meter_yellow_from) == 0 ? &ini_data->options->meter_levels.yellow_from
                                                                         : &ini_data->options->meter_levels.red_from;
      unsigned percentage;
      char extra;
      if (sscanf(value, "%u%c", &percentage, &extra) == 1 && percentage <= 100)
        *from = percentage;
    }
  }
  // Chart Options
  if (strcmp(section, chart_section) == 0) {
    if (strcmp(name, chart_value_reverse) == 0) {
      parse_boolean_value(value, &ini_data->options->plot_left_to_right);
    }
    if (strcmp(name, chart_value_graph_style) == 0) {
      for (unsigned i = 0; i < nvtop_plot_style_count; ++i) {
        if (strcmp(value, chart_graph_style_names[i]) == 0)
          ini_data->options->plot_style = (enum nvtop_plot_style)i;
      }
    }
    if (strcmp(name, chart_value_legend_values) == 0)
      parse_boolean_value(value, &ini_data->options->plot_legend_values);
    for (unsigned s = 0; s < MAX_LINES_PER_PLOT; ++s) {
      if (strcmp(name, chart_value_gpu_plot_color[s]) == 0) {
        for (unsigned i = 0; i < plot_color_names_count; ++i) {
          if (strcmp(value, plot_color_names[i]) == 0)
            ini_data->options->gpu_plot_color_idx[s] = i;
        }
      }
    }
  }
  // Process List Options
  if (strcmp(section, process_list_section) == 0) {
    if (strcmp(name, process_hide_nvtop_process_list) == 0) {
      parse_boolean_value(value, &ini_data->options->hide_processes_list);
    }
    if (strcmp(name, process_hide_nvtop_process) == 0) {
      parse_boolean_value(value, &ini_data->options->filter_nvtop_pid);
    }
    if (strcmp(name, process_value_dynamic_memory_units) == 0) {
      parse_boolean_value(value, &ini_data->options->dynamic_memory_units);
    }
    if (strcmp(name, process_tree) == 0) {
      for (unsigned i = 0; i < nvtop_process_tree_count; ++i) {
        if (strcmp(value, process_tree_names[i]) == 0)
          ini_data->options->process_tree = (enum nvtop_process_tree)i;
      }
    }
    if (strcmp(name, process_show_graphical) == 0) {
      if (strcmp(value, "true") == 0) {
        ini_data->options->show_graphical_processes = true;
      }
      if (strcmp(value, "false") == 0) {
        ini_data->options->show_graphical_processes = false;
      }
    }
    if (strcmp(name, process_show_compute) == 0) {
      if (strcmp(value, "true") == 0) {
        ini_data->options->show_compute_processes = true;
      }
      if (strcmp(value, "false") == 0) {
        ini_data->options->show_compute_processes = false;
      }
    }
    if (strcmp(name, process_show_video) == 0) {
      if (strcmp(value, "true") == 0) {
        ini_data->options->show_video_processes = true;
      }
      if (strcmp(value, "false") == 0) {
        ini_data->options->show_video_processes = false;
      }
    }
    if (strcmp(name, process_show_idle) == 0) {
      if (strcmp(value, "true") == 0) {
        ini_data->options->show_idle_processes = true;
      }
      if (strcmp(value, "false") == 0) {
        ini_data->options->show_idle_processes = false;
      }
    }
    if (strcmp(name, process_show_unknown) == 0) {
      if (strcmp(value, "true") == 0) {
        ini_data->options->show_unknown_processes = true;
      }
      if (strcmp(value, "false") == 0) {
        ini_data->options->show_unknown_processes = false;
      }
    }
    if (strcmp(name, process_filter_user) == 0) {
      interface_set_filter_user(ini_data->options, value);
    }
    if (strcmp(name, process_hide_users) == 0) {
      interface_set_hidden_users(ini_data->options, value);
    }
    if (strcmp(name, process_value_sortby) == 0) {
      parse_process_sort(value, ini_data->options);
    }
    if (strcmp(name, process_value_display_field) == 0) {
      for (enum process_field i = process_pid; i < process_field_count + 1; ++i) {
        if (strcmp(value, process_sortby_vals[i]) == 0) {
          ini_data->options->process_fields_displayed =
              process_add_field_to_display(i, ini_data->options->process_fields_displayed);
          ini_data->options->process_fields_displayed =
              process_add_field_to_display(process_field_count, ini_data->options->process_fields_displayed);
        }
      }
    }
    if (strcmp(name, process_value_sort_order) == 0) {
      if (strcmp(value, process_sort_descending) == 0) {
        ini_data->options->sort_descending_order = true;
      }
      if (strcmp(value, process_sort_ascending) == 0) {
        ini_data->options->sort_descending_order = false;
      }
    }
  }
  return 1;
}

bool load_interface_options_from_config_file(unsigned num_devices, nvtop_interface_option *options) {
  struct nvtop_config_state *state = config_state(options);
  free(state->other_devices);
  state->other_devices = NULL;
  state->other_devices_count = 0;
  state->default_device = (struct nvtop_config_kept_section){0};
  // Before the configuration, the options of the devices are the defaults
  // of nvtop: monitored, without the system memory, and with the plots of
  // their backend
  for (unsigned i = 0; i < num_devices; ++i) {
    struct gpu_info *gpu = options->gpu_specific_opts[i].linkedGpu;
    options->gpu_specific_opts[i] =
        (nvtop_interface_gpu_opts){.to_draw = plot_device_default_draw_info(gpu), .linkedGpu = gpu};
  }
  if (!options->config_file_location)
    return false;
  FILE *option_file = fopen(options->config_file_location, "r");
  if (!option_file)
    return false;
  struct nvtop_option_ini_data ini_data = {
      .num_devices = num_devices,
      .selectedGpu = num_devices,
      .other_device = 0,
      .options = options,
      .device_keys = checked_alloc(calloc(num_devices ? num_devices : 1, sizeof(*ini_data.device_keys))),
  };
  int retval = ini_parse_file_notify_sections(option_file, nvtop_option_ini_handler, &ini_data);
  flush_device_section(&ini_data);
  fclose(option_file);
  // Each option of a device comes from its own section, else from the
  // section without Pdev, else from the defaults of nvtop. Foreign devices
  // have no section of their own.
  for (unsigned i = 0; i < num_devices; ++i) {
    nvtop_interface_gpu_opts *gpu_opts = &options->gpu_specific_opts[i];
    nvtop_interface_gpu_opts own = *gpu_opts;
    *gpu_opts = inherited_gpu_opts(state, own.linkedGpu, options->foreign_devices);
    apply_device_keys(gpu_opts, &own, ini_data.device_keys[i]);
  }
  free(ini_data.device_keys);
  process_field_displayed displayed_fields =
      process_is_field_displayed(process_field_count, options->process_fields_displayed)
          ? options->process_fields_displayed
          : process_default_displayed_field();
  interface_normalize_process_sort(options, displayed_fields);
  return retval >= 0;
}

static bool create_config_directory_rec(char *config_directory) {
  for (char *index = config_directory + 1; *index != '\0'; ++index) {
    if (*index == '/') {
      *index = '\0';
      if (mkdir(config_directory, S_IRWXU | S_IRGRP | S_IXGRP | S_IROTH | S_IXOTH)) {
        if (errno != EEXIST) {
          char *error_str = strerror(errno);
          fprintf(stderr, "Could not create directory \"%s\": %s\n", config_directory, error_str);
          return false;
        }
      }
      *index = '/';
    }
  }
  if (mkdir(config_directory, S_IRWXU | S_IRGRP | S_IXGRP | S_IROTH | S_IXOTH)) {
    if (errno != EEXIST) {
      char *error_str = strerror(errno);
      fprintf(stderr, "Could not create directory \"%s\": %s\n", config_directory, error_str);
      return false;
    }
  }
  return true;
}

static const char *boolean_string(bool value) { return value ? "true" : "false"; }

// A [Device] section with the keys given, none when there are none. Without
// pdev, that of the defaults.
static void write_device_section(FILE *config_file, const char *pdev, const nvtop_interface_gpu_opts *gpu_opts,
                                 struct nvtop_config_device_keys keys) {
  if (!any_device_key(keys))
    return;
  fprintf(config_file, "\n[%s]\n", device_section);
  if (pdev)
    fprintf(config_file, "%s = %s\n", device_pdev, pdev);
  if (keys.monitor)
    fprintf(config_file, "%s = %s\n", device_monitor, boolean_string(!gpu_opts->doNotMonitor));
  if (keys.show_system_memory)
    fprintf(config_file, "%s = %s\n", device_show_system_memory, boolean_string(gpu_opts->show_system_memory));
  if (!keys.plots)
    return;
  bool draw_any = false;
  for (enum plot_information j = plot_gpu_rate; j < plot_information_count; ++j) {
    if (plot_isset_draw_info(j, gpu_opts->to_draw)) {
      fprintf(config_file, "%s = %s\n", device_shown_value, device_draw_val(j));
      draw_any = true;
    }
  }
  if (!draw_any)
    fprintf(config_file, "%s = %s\n", device_shown_value, device_draw_val(plot_information_count));
}

// The options of a loaded device to save: those that differ from the ones it
// inherited, or all of them without a configuration read
static struct nvtop_config_device_keys changed_device_keys(const nvtop_interface_gpu_opts *gpu_opts,
                                                           const struct nvtop_config_state *state) {
  if (!state)
    return (struct nvtop_config_device_keys){.monitor = true, .show_system_memory = true, .plots = true};
  nvtop_interface_gpu_opts inherited = inherited_gpu_opts(state, gpu_opts->linkedGpu, false);
  return (struct nvtop_config_device_keys){
      .monitor = gpu_opts->doNotMonitor != inherited.doNotMonitor,
      .show_system_memory = gpu_opts->show_system_memory != inherited.show_system_memory,
      .plots = gpu_opts->to_draw != inherited.to_draw,
  };
}

static void write_interface_options(FILE *config_file, unsigned dev_count, const nvtop_interface_option *options,
                                    const struct nvtop_config_state *state) {
  fprintf(config_file, "%s", config_file_notice);
  // General Options
  fprintf(config_file, "[%s]\n", general_section);
  fprintf(config_file, "%s = %s\n", general_value_use_color, boolean_string(options->use_color));
  fprintf(config_file, "%s = %d\n", general_value_update_interval, options->update_interval);
  fprintf(config_file, "%s = %s\n", general_group_headers_with_plots,
          boolean_string(options->group_headers_with_plots));
  fprintf(config_file, "%s = %s\n", general_hide_device_headers, boolean_string(options->hide_device_headers));
  fprintf(config_file, "%s = %s\n", general_hide_plots, boolean_string(options->hide_plots));
  fprintf(config_file, "%s = %s\n", general_hide_function_bar, boolean_string(options->hide_function_bar));
  fprintf(config_file, "%s = %s\n", general_show_hostname, boolean_string(options->show_hostname));
  fprintf(config_file, "%s = %s\n", general_mouse_support, boolean_string(options->mouse_support));
  fprintf(config_file, "%s = %s\n", general_let_devices_sleep, boolean_string(options->let_devices_sleep));
  fprintf(config_file, "%s = %u\n", general_sleep_after, options->sleep_after);

  // Header Options
  fprintf(config_file, "\n[%s]\n", header_section);
  fprintf(config_file, "%s = %s\n", header_value_use_fahrenheit, boolean_string(options->temperature_in_fahrenheit));
  fprintf(config_file, "%s = %s\n", header_value_show_hotspot, boolean_string(options->show_hotspot_temperature));
  fprintf(config_file, "%s = %e\n", header_value_encode_decode_timer, options->encode_decode_hiding_timer);
  fprintf(config_file, "%s = %s\n", header_value_gpu_info_bar, boolean_string(options->has_gpu_info_bar));
  fprintf(config_file, "%s = %s\n", header_value_all_info_bar, boolean_string(options->has_all_info_bar));
  fprintf(config_file, "%s = %s\n", header_value_meter_style, header_meter_style_names[options->meter_style]);
  fprintf(config_file, "%s = %s\n", header_value_meter_effective_load, boolean_string(options->meter_effective_load));
  fprintf(config_file, "%s = %s\n", header_value_meter_yellow, boolean_string(options->meter_levels.yellow));
  fprintf(config_file, "%s = %u\n", header_value_meter_yellow_from, options->meter_levels.yellow_from);
  fprintf(config_file, "%s = %s\n", header_value_meter_red, boolean_string(options->meter_levels.red));
  fprintf(config_file, "%s = %u\n", header_value_meter_red_from, options->meter_levels.red_from);
  fprintf(config_file, "%s = %s\n", header_value_sriov_details, header_sriov_details_names[options->sriov_details]);

  // Chart Options
  fprintf(config_file, "\n[%s]\n", chart_section);
  fprintf(config_file, "%s = %s\n", chart_value_reverse, boolean_string(options->plot_left_to_right));
  fprintf(config_file, "%s = %s\n", chart_value_graph_style, chart_graph_style_names[options->plot_style]);
  fprintf(config_file, "%s = %s\n", chart_value_legend_values, boolean_string(options->plot_legend_values));
  for (unsigned s = 0; s < MAX_LINES_PER_PLOT; ++s)
    fprintf(config_file, "%s = %s\n", chart_value_gpu_plot_color[s],
            plot_color_names[options->gpu_plot_color_idx[s]]);

  // Process Options
  fprintf(config_file, "\n[%s]\n", process_list_section);
  fprintf(config_file, "%s = %s\n", process_hide_nvtop_process_list, boolean_string(options->hide_processes_list));
  fprintf(config_file, "%s = %s\n", process_hide_nvtop_process, boolean_string(options->filter_nvtop_pid));
  fprintf(config_file, "%s = %s\n", process_value_dynamic_memory_units, boolean_string(options->dynamic_memory_units));
  fprintf(config_file, "%s = %s\n", process_tree, process_tree_names[options->process_tree]);
  fprintf(config_file, "%s = %s\n", process_show_graphical, boolean_string(options->show_graphical_processes));
  fprintf(config_file, "%s = %s\n", process_show_compute, boolean_string(options->show_compute_processes));
  fprintf(config_file, "%s = %s\n", process_show_video, boolean_string(options->show_video_processes));
  fprintf(config_file, "%s = %s\n", process_show_idle, boolean_string(options->show_idle_processes));
  fprintf(config_file, "%s = %s\n", process_show_unknown, boolean_string(options->show_unknown_processes));
  fprintf(config_file, "%s = %s\n", process_filter_user, options->filter_user_name);
  fprintf(config_file, "%s = %s\n", process_hide_users, options->hide_user_names);
  fprintf(config_file, "%s = %s\n", process_value_sort_order,
          options->sort_descending_order ? process_sort_descending : process_sort_ascending);
  fprintf(config_file, "%s = ", process_value_sortby);
  for (unsigned i = 0; i < options->process_sort_count; ++i)
    fprintf(config_file, "%s%s", i ? "," : "", process_sortby_vals[options->process_sort_fields[i]]);
  if (!options->process_sort_count)
    fputs(process_sortby_vals[process_field_count], config_file);
  fputc('\n', config_file);
  bool display_any_field = false;
  for (enum process_field field = process_pid; field < process_field_count; ++field) {
    if (process_is_field_displayed(field, options->process_fields_displayed)) {
      fprintf(config_file, "%s = %s\n", process_value_display_field, process_sortby_vals[field]);
      display_any_field = true;
    }
  }
  if (!display_any_field)
    fprintf(config_file, "%s = %s\n", process_value_display_field, process_sortby_vals[process_field_count]);

  // Per-Device Sections: the defaults without Pdev, then those of the devices
  // of options, unless they are foreign, then those of the other devices of
  // the configuration
  if (state)
    write_device_section(config_file, NULL, &state->default_device.options, state->default_device.keys);
  for (unsigned i = 0; !options->foreign_devices && i < dev_count; ++i)
    write_device_section(config_file, options->gpu_specific_opts[i].linkedGpu->pdev, &options->gpu_specific_opts[i],
                         changed_device_keys(&options->gpu_specific_opts[i], state));
  for (unsigned i = 0; state && i < state->other_devices_count; ++i)
    write_device_section(config_file, state->other_devices[i].pdev, &state->other_devices[i].section.options,
                         state->other_devices[i].section.keys);
}

// The configuration as written, NULL if it cannot be allocated
static char *interface_options_text(unsigned dev_count, const nvtop_interface_option *options,
                                    const struct nvtop_config_state *state) {
  char *text = NULL;
  size_t length;
  FILE *memory = open_memstream(&text, &length);
  if (!memory)
    return NULL;
  write_interface_options(memory, dev_count, options, state);
  if (fclose(memory) != 0) {
    free(text);
    return NULL;
  }
  return text;
}

static plot_info_to_draw changed_plot(plot_info_to_draw to_draw, enum plot_information plot, bool shown) {
  return shown ? plot_add_draw_info(plot, to_draw) : plot_remove_draw_info(plot, to_draw);
}

void interface_options_change_plot_of_all_devices(nvtop_interface_option *options, unsigned num_devices,
                                                  enum plot_information plot, bool shown) {
  for (unsigned i = 0; i < num_devices; ++i)
    options->gpu_specific_opts[i].to_draw = changed_plot(options->gpu_specific_opts[i].to_draw, plot, shown);
  struct nvtop_config_state *state = options->config_state;
  if (options->foreign_devices || !state)
    return;
  // The defaults get the same change, starting from those of nvtop when the
  // configuration has none
  struct nvtop_config_kept_section *defaults = &state->default_device;
  plot_info_to_draw default_plots = defaults->keys.plots ? defaults->options.to_draw : plot_default_draw_info();
  default_plots = changed_plot(default_plots, plot, shown);
  // Back to the plots of nvtop, the configuration has no default plots again,
  // so that each device has those of its backend, as an NPU. Hiding a plot
  // that only the backends of some devices show by default, as HVX with only
  // NPUs monitored, is taken alike: the devices present get it as their own
  // change, and a device seen later still shows it. Not worth a default per
  // kind of device for now.
  defaults->keys.plots = default_plots != plot_default_draw_info();
  defaults->options.to_draw = defaults->keys.plots ? default_plots : 0;
}

void interface_options_keep_configuration(unsigned num_devices, nvtop_interface_option *options) {
  struct nvtop_config_state *state = config_state(options);
  free(state->configuration.gpu_specific_opts);
  free(state->configuration_text);
  state->num_devices = num_devices;
  state->configuration = copy_options(num_devices, options);
  state->has_configuration = true;
  state->configuration_text = interface_options_text(num_devices, &state->configuration, state);
}

void interface_options_keep_command_line(unsigned num_devices, nvtop_interface_option *options) {
  struct nvtop_config_state *state = config_state(options);
  assert(state->has_configuration && num_devices == state->num_devices);
  free(state->command_line.gpu_specific_opts);
  state->command_line = copy_options(num_devices, options);
  state->has_command_line = true;
}

// Each option the command line or the environment changes for the run only
#define RUN_ONLY_OPTIONS(SCALAR, STRING)                                                                               \
  SCALAR(use_color)                                                                                                    \
  SCALAR(mouse_support)                                                                                                \
  SCALAR(let_devices_sleep)                                                                                            \
  SCALAR(sleep_after)                                                                                                  \
  SCALAR(hide_plots)                                                                                                   \
  SCALAR(hide_device_headers)                                                                                          \
  SCALAR(hide_function_bar)                                                                                            \
  SCALAR(hide_processes_list)                                                                                          \
  SCALAR(show_graphical_processes)                                                                                     \
  SCALAR(show_compute_processes)                                                                                       \
  SCALAR(show_video_processes)                                                                                         \
  SCALAR(show_idle_processes)                                                                                          \
  SCALAR(show_unknown_processes)                                                                                       \
  STRING(filter_user_name)                                                                                             \
  STRING(hide_user_names)                                                                                              \
  SCALAR(encode_decode_hiding_timer)                                                                                   \
  SCALAR(plot_left_to_right)                                                                                           \
  SCALAR(show_hostname)                                                                                                \
  SCALAR(plot_style)                                                                                                   \
  SCALAR(meter_style)                                                                                                  \
  SCALAR(temperature_in_fahrenheit)                                                                                    \
  SCALAR(has_gpu_info_bar)                                                                                             \
  SCALAR(has_all_info_bar)                                                                                             \
  SCALAR(dynamic_memory_units)

// The option holds the value of the same option in a copy, bit for bit: also
// for a double, which takes no other value than the one copied
#define same_value(option, copied) (memcmp(&(option), &(copied), sizeof(option)) == 0)

// The kept device options of the device of gpu_opts, NULL if none
static nvtop_interface_gpu_opts *kept_gpu_opts(const nvtop_interface_option *kept, unsigned num_devices,
                                               const nvtop_interface_gpu_opts *gpu_opts) {
  for (unsigned i = 0; i < num_devices; ++i)
    if (kept->gpu_specific_opts[i].linkedGpu == gpu_opts->linkedGpu)
      return &kept->gpu_specific_opts[i];
  return NULL;
}

nvtop_interface_option interface_options_before_setup_change(unsigned num_devices,
                                                             const nvtop_interface_option *options) {
  return copy_options(num_devices, options);
}

void interface_options_note_setup_change(unsigned num_devices, nvtop_interface_option *before,
                                         const nvtop_interface_option *after) {
  struct nvtop_config_state *state = after->config_state;
  if (state && state->has_command_line) {
    // A choice of the setup window becomes that of the configuration, and the
    // command line no longer changes it
#define NOTE_CHANGE(field)                                                                                             \
  if (!same_value(before->field, after->field))                                                                        \
    state->configuration.field = state->command_line.field = after->field;
#define NOTE_STRING_CHANGE(field)                                                                                      \
  if (strcmp(before->field, after->field) != 0) {                                                                      \
    memcpy(state->configuration.field, after->field, sizeof(after->field));                                            \
    memcpy(state->command_line.field, after->field, sizeof(after->field));                                             \
  }
    RUN_ONLY_OPTIONS(NOTE_CHANGE, NOTE_STRING_CHANGE)
#undef NOTE_CHANGE
#undef NOTE_STRING_CHANGE
    for (unsigned j = 0; j < num_devices; ++j) {
      const nvtop_interface_gpu_opts *changed = &after->gpu_specific_opts[j];
      nvtop_interface_gpu_opts *configured = kept_gpu_opts(&state->configuration, state->num_devices, changed);
      nvtop_interface_gpu_opts *command_line = kept_gpu_opts(&state->command_line, state->num_devices, changed);
      if (!configured || !command_line)
        continue;
      if (before->gpu_specific_opts[j].show_system_memory != changed->show_system_memory)
        configured->show_system_memory = command_line->show_system_memory = changed->show_system_memory;
      if (before->gpu_specific_opts[j].doNotMonitor != changed->doNotMonitor)
        configured->doNotMonitor = command_line->doNotMonitor = changed->doNotMonitor;
    }
  }
  free(before->gpu_specific_opts);
  before->gpu_specific_opts = NULL;
}

static void note_text_choice(char *configured, char *command_line, const char *chosen, size_t size) {
  memcpy(configured, chosen, size);
  memcpy(command_line, chosen, size);
}

void interface_options_note_filter_user_choice(nvtop_interface_option *options) {
  struct nvtop_config_state *state = options->config_state;
  if (state && state->has_command_line)
    note_text_choice(state->configuration.filter_user_name, state->command_line.filter_user_name,
                     options->filter_user_name, sizeof(options->filter_user_name));
}

void interface_options_note_hidden_users_choice(nvtop_interface_option *options) {
  struct nvtop_config_state *state = options->config_state;
  if (state && state->has_command_line)
    note_text_choice(state->configuration.hide_user_names, state->command_line.hide_user_names,
                     options->hide_user_names, sizeof(options->hide_user_names));
}

// The options to save: those of the run, but where an option is still at the
// value the command line gave it, that of the configuration. The devices are
// those of the configuration, in its order. The gpu_specific_opts of the
// result are to be freed.
static nvtop_interface_option options_to_save(unsigned total_dev_count, const nvtop_interface_option *options,
                                              unsigned *dev_count) {
  const struct nvtop_config_state *state = options->config_state;
  if (!state || !state->has_configuration) {
    *dev_count = total_dev_count;
    return copy_options(total_dev_count, options);
  }
  const nvtop_interface_option *configured = &state->configuration;
  const nvtop_interface_option *command_line = state->has_command_line ? &state->command_line : configured;
  nvtop_interface_option saved = *options;
#define KEEP_CONFIGURED(field)                                                                                         \
  if (same_value(options->field, command_line->field))                                                                 \
    saved.field = configured->field;
#define KEEP_CONFIGURED_STRING(field)                                                                                  \
  if (strcmp(options->field, command_line->field) == 0)                                                                \
    memcpy(saved.field, configured->field, sizeof(saved.field));
  RUN_ONLY_OPTIONS(KEEP_CONFIGURED, KEEP_CONFIGURED_STRING)
  // A replay also follows the interval of its stream: only the setup window
  // changes the saved one
  if (!options->update_interval_edited)
    saved.update_interval = configured->update_interval;
  saved.gpu_specific_opts = checked_alloc(malloc((state->num_devices ? state->num_devices : 1) *
                                                 sizeof(*saved.gpu_specific_opts)));
  for (unsigned i = 0; i < state->num_devices; ++i) {
    const nvtop_interface_gpu_opts *configured_gpu = &configured->gpu_specific_opts[i];
    nvtop_interface_gpu_opts *saved_gpu = &saved.gpu_specific_opts[i];
    *saved_gpu = *configured_gpu;
    // The options of the run follow the order of the monitored devices
    for (unsigned j = 0; j < total_dev_count; ++j) {
      if (options->gpu_specific_opts[j].linkedGpu == configured_gpu->linkedGpu) {
        *saved_gpu = options->gpu_specific_opts[j];
        break;
      }
    }
    if (saved_gpu->show_system_memory == command_line->gpu_specific_opts[i].show_system_memory)
      saved_gpu->show_system_memory = configured_gpu->show_system_memory;
    // Only the setup window changes which devices are monitored: nvtop
    // monitoring a device when none of those present was is for the run
    saved_gpu->doNotMonitor = configured_gpu->doNotMonitor;
  }
#undef KEEP_CONFIGURED
#undef KEEP_CONFIGURED_STRING
  *dev_count = state->num_devices;
  return saved;
}

// Like htop: replace only a regular file of this user that the user may
// write, or create a missing one. Gives the mode of the file to keep.
static bool config_file_may_be_written(const char *path, mode_t *mode) {
  *mode = S_IRUSR | S_IWUSR;
  int fd = open(path, O_RDONLY | O_NOFOLLOW | O_NOCTTY | O_NONBLOCK);
  if (fd < 0)
    return errno == ENOENT;
  struct stat file_stat;
  bool writable = fstat(fd, &file_stat) == 0 && S_ISREG(file_stat.st_mode) && (file_stat.st_mode & S_IWUSR) &&
                  file_stat.st_uid == geteuid();
  close(fd);
  if (writable)
    *mode = file_stat.st_mode & 07777;
  return writable;
}

static bool write_config_file(const char *path, const char *text, mode_t mode) {
  char folder_path[PATH_MAX];
  snprintf(folder_path, sizeof(folder_path), "%s", path);
  if (!create_config_directory_rec(dirname(folder_path)))
    return false;
  // Written aside, then renamed over the configuration: an interrupted write
  // leaves the previous one
  static const char temporary_suffix[] = ".XXXXXX";
  size_t path_length = strlen(path);
  char *temporary = checked_alloc(malloc(path_length + sizeof(temporary_suffix)));
  memcpy(temporary, path, path_length);
  memcpy(temporary + path_length, temporary_suffix, sizeof(temporary_suffix));
  int fd = mkstemp(temporary);
  FILE *config_file = fd < 0 ? NULL : fdopen(fd, "w");
  int error = 0;
  if (!config_file) {
    error = errno;
    if (fd >= 0) {
      close(fd);
      unlink(temporary);
    }
  } else {
    if (fchmod(fd, mode) != 0 || fputs(text, config_file) == EOF || fflush(config_file) != 0)
      error = errno ? errno : EIO;
    if (fclose(config_file) != 0 && !error)
      error = errno;
    if (!error && rename(temporary, path) != 0)
      error = errno;
    if (error)
      unlink(temporary);
  }
  free(temporary);
  if (error)
    fprintf(stderr, "Could not save the configuration to \"%s\": %s\n", path, strerror(error));
  return !error;
}

// The whole configuration is written, as kept when the run started with the
// changes of the run: an instance of nvtop that exits after another replaces
// what the other saved meanwhile. The last one to exit wins, as with htop,
// which is intended.
bool save_interface_options_to_config_file(unsigned total_dev_count, const nvtop_interface_option *options) {
  if (!options->config_file_location)
    return false;
  const struct nvtop_config_state *state = options->config_state;
  unsigned dev_count;
  nvtop_interface_option saved = options_to_save(total_dev_count, options, &dev_count);
  char *text = interface_options_text(dev_count, &saved, state);
  free(saved.gpu_specific_opts);
  if (!text) {
    fprintf(stderr, "Could not save the configuration to \"%s\": %s\n", options->config_file_location,
            strerror(ENOMEM));
    return false;
  }
  bool success = true;
  if (!state || !state->configuration_text || strcmp(text, state->configuration_text) != 0) {
    // Like htop: a configuration reached through a symbolic link is that of
    // its target. A link that cannot be resolved, as one to a file that does
    // not exist yet or one past the links the system follows, is not written
    // through and nothing is saved. Such a configuration is very unlikely,
    // and htop does not handle it either.
    char resolved[PATH_MAX];
    const char *path = realpath(options->config_file_location, resolved) ? resolved : options->config_file_location;
    mode_t mode;
    if (config_file_may_be_written(path, &mode))
      success = write_config_file(path, text, mode);
  }
  free(text);
  return success;
}

extern inline plot_info_to_draw plot_add_draw_info(enum plot_information set_info, plot_info_to_draw to_draw);

extern inline plot_info_to_draw plot_remove_draw_info(enum plot_information set_info, plot_info_to_draw to_draw);

extern inline plot_info_to_draw plot_default_draw_info(void);

plot_info_to_draw plot_device_default_draw_info(const struct gpu_info *gpu_info) {
  unsigned count = 0;
  const enum plot_information *plots = gpu_info ? gpuinfo_default_plots(gpu_info, &count) : NULL;
  if (!plots)
    return plot_default_draw_info();
  plot_info_to_draw to_draw = 0;
  for (unsigned i = 0; i < count; ++i)
    if (plots[i] < plot_information_count)
      to_draw = plot_add_draw_info(plots[i], to_draw);
  return to_draw;
}

extern inline bool plot_isset_draw_info(enum plot_information check_info, plot_info_to_draw to_draw);

extern inline unsigned plot_count_draw_info(plot_info_to_draw to_draw);

extern inline bool process_is_field_displayed(enum process_field field, process_field_displayed cols_displayed);

extern inline process_field_displayed process_remove_field_to_display(enum process_field field,
                                                                      process_field_displayed cols_displayed);

extern inline process_field_displayed process_add_field_to_display(enum process_field field,
                                                                   process_field_displayed cols_displayed);

extern inline process_field_displayed process_default_displayed_field(void);

extern inline unsigned process_field_displayed_count(process_field_displayed fields_displayed);

enum process_field process_default_sort_by_from(process_field_displayed fields_displayed) {
  if (process_is_field_displayed(process_memory, fields_displayed))
    return process_memory;
  if (process_is_field_displayed(process_cpu_mem_usage, fields_displayed))
    return process_cpu_mem_usage;
  if (process_is_field_displayed(process_gpu_rate, fields_displayed))
    return process_gpu_rate;
  if (process_is_field_displayed(process_cpu_usage, fields_displayed))
    return process_cpu_usage;
  if (process_is_field_displayed(process_cpu_time, fields_displayed))
    return process_cpu_time;
  if (process_is_field_displayed(process_elapsed_time, fields_displayed))
    return process_elapsed_time;
  if (process_is_field_displayed(process_command, fields_displayed))
    return process_command;
  if (process_is_field_displayed(process_type, fields_displayed))
    return process_type;
  if (process_is_field_displayed(process_enc_rate, fields_displayed))
    return process_enc_rate;
  if (process_is_field_displayed(process_dec_rate, fields_displayed))
    return process_dec_rate;
  if (process_is_field_displayed(process_user, fields_displayed))
    return process_user;
  if (process_is_field_displayed(process_gpu_id, fields_displayed))
    return process_gpu_id;
  if (process_is_field_displayed(process_pid, fields_displayed))
    return process_pid;
  return process_field_count;
}
