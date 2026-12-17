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
#include <libgen.h>
#include <limits.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>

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
  list_for_each_entry_safe(device, list_tmp, nonMonitoredGpu, list) {
    assert(idx <= num_devices);
    if (!options->gpu_specific_opts[idx].doNotMonitor) {
      list_move_tail(&device->list, monitoredGpu);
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
    list_move(&list_first_entry(nonMonitoredGpu, struct gpu_info, list)->list, monitoredGpu);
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
  options->saved_update_interval = 0;
  options->update_interval_edited = false;
  options->stream_update_interval = 0;
  options->process_fields_displayed = 0;
  options->has_monitored_set_changed = false;
  options->show_startup_messages = true;
  options->group_headers_with_plots = true;
  options->hide_device_headers = false;
  options->hide_plots = false;
  options->show_hostname = false;
  options->saved_show_hostname = false;
  options->mouse_support = true;
  options->saved_mouse_support = true;
  options->filter_nvtop_pid = true;
  options->imported_processes = false;
  options->hide_processes_list = false;
  options->show_graphical_processes = true;
  options->show_compute_processes = true;
  options->filter_user_name[0] = '\0';
  options->hide_user_names[0] = '\0';
  interface_keep_process_filters_for_saving(options);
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

void interface_keep_process_filters_for_saving(nvtop_interface_option *options) {
  options->saved_process_filters.show_graphical_processes = options->show_graphical_processes;
  options->saved_process_filters.show_compute_processes = options->show_compute_processes;
  memcpy(options->saved_process_filters.filter_user_name, options->filter_user_name,
         sizeof(options->saved_process_filters.filter_user_name));
  memcpy(options->saved_process_filters.hide_user_names, options->hide_user_names,
         sizeof(options->saved_process_filters.hide_user_names));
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

struct nvtop_option_ini_data {
  unsigned num_devices;
  unsigned selectedGpu;
  nvtop_interface_option *options;
};

static const char do_not_modify_notice[] = "; Please do not edit this file.\n"
                                           "; The file is automatically generated and modified by nvtop by pressing "
                                           "F12.\n"
                                           "; If you wish to modify an option, use nvtop's setup window (F2) and "
                                           "follow "
                                           "up by saving the preference (F12).\n";

static const char general_section[] = "GeneralOption";
static const char general_value_use_color[] = "UseColor";
static const char general_value_update_interval[] = "UpdateInterval";
static const char general_show_messages[] = "ShowInfoMessages";
static const char general_group_headers_with_plots[] = "GroupHeadersWithPlots";
static const char general_hide_device_headers[] = "HideDeviceHeaders";
static const char general_hide_plots[] = "HidePlots";
static const char general_show_hostname[] = "ShowHostname";
static const char general_mouse_support[] = "MouseSupport";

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
static const char process_filter_user[] = "FilterUser";
static const char process_hide_users[] = "HideUsers";
static const char process_value_sortby[] = "SortBy";
static const char process_value_display_field[] = "DisplayField";
static const char *process_sortby_vals[process_field_count + 1] = {
    "pId", "user", "gpuId", "type", "gpuRate", "encRate", "decRate", "memory", "cpuUsage", "cpuMem", "cmdline", "none"};
static const char process_value_sort_order[] = "SortOrder";
static const char process_sort_descending[] = "descending";
static const char process_sort_ascending[] = "ascending";

static const char device_section[] = "Device";
static const char device_pdev[] = "Pdev";
static const char device_monitor[] = "Monitor";
static const char device_shown_value[] = "ShownInfo";
static const char device_show_system_memory[] = "ShowSystemMemory";
static const char *device_draw_vals[plot_information_count + 1] = {
    "gpuRate",       "gpuMemRate", "encodeRate",   "decodeRate",      "temperature",
    "powerDrawRate", "fanSpeed",   "gpuClockRate", "gpuMemClockRate", "effectiveLoadRate",
    "pcieRxRate",    "pcieTxRate", "hvxUtilRate",  "hmxUtilRate",     "none"};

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

static int nvtop_option_ini_handler(void *user, const char *section, const char *name, const char *value) {
  struct nvtop_option_ini_data *ini_data = (struct nvtop_option_ini_data *)user;
  // General Options
  if (strcmp(section, general_section) == 0) {
    if (strcmp(name, general_hide_device_headers) == 0) {
      parse_boolean_value(value, &ini_data->options->hide_device_headers);
    }
    if (strcmp(name, general_hide_plots) == 0) {
      parse_boolean_value(value, &ini_data->options->hide_plots);
    }
    if (strcmp(name, general_show_hostname) == 0) {
      parse_boolean_value(value, &ini_data->options->show_hostname);
      ini_data->options->saved_show_hostname = ini_data->options->show_hostname;
    }
    if (strcmp(name, general_mouse_support) == 0) {
      parse_boolean_value(value, &ini_data->options->mouse_support);
      ini_data->options->saved_mouse_support = ini_data->options->mouse_support;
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
    if (strcmp(name, general_show_messages) == 0) {
      parse_boolean_value(value, &ini_data->options->show_startup_messages);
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
  // Per-Device Sections
  if (strcmp(section, device_section) == 0) {
    if (strcmp(name, device_pdev) == 0) {
      ini_data->selectedGpu = ini_data->num_devices;
      for (unsigned i = 0; i < ini_data->num_devices; ++i) {
        if (strcmp(ini_data->options->gpu_specific_opts[i].linkedGpu->pdev, value) == 0) {
          ini_data->selectedGpu = i;
          break;
        }
      }
    }
    if (ini_data->selectedGpu < ini_data->num_devices) {
      if (strcmp(name, device_shown_value) == 0) {
        for (enum plot_information j = plot_gpu_rate; j < plot_information_count + 1; ++j) {
          if (strcmp(value, device_draw_vals[j]) == 0) {
            ini_data->options->gpu_specific_opts[ini_data->selectedGpu].to_draw =
                plot_add_draw_info(j, ini_data->options->gpu_specific_opts[ini_data->selectedGpu].to_draw);
            ini_data->options->gpu_specific_opts[ini_data->selectedGpu].to_draw = plot_add_draw_info(
                plot_information_count, ini_data->options->gpu_specific_opts[ini_data->selectedGpu].to_draw);
          }
        }
      }
      if (strcmp(name, device_monitor) == 0) {
        if (strcmp(value, "true") == 0)
          ini_data->options->gpu_specific_opts[ini_data->selectedGpu].doNotMonitor = false;
        if (strcmp(value, "false") == 0)
          ini_data->options->gpu_specific_opts[ini_data->selectedGpu].doNotMonitor = true;
      }
      if (strcmp(name, device_show_system_memory) == 0) {
        parse_boolean_value(value, &ini_data->options->gpu_specific_opts[ini_data->selectedGpu].show_system_memory);
      }
    }
  }
  return 1;
}

bool load_interface_options_from_config_file(unsigned num_devices, nvtop_interface_option *options) {
  FILE *option_file = fopen(options->config_file_location, "r");
  if (!option_file)
    return false;
  struct nvtop_option_ini_data ini_data = {num_devices, num_devices, options};
  int retval = ini_parse_file(option_file, nvtop_option_ini_handler, &ini_data);
  fclose(option_file);
  process_field_displayed displayed_fields =
      process_is_field_displayed(process_field_count, options->process_fields_displayed)
          ? options->process_fields_displayed
          : process_default_displayed_field();
  interface_normalize_process_sort(options, displayed_fields);
  interface_keep_process_filters_for_saving(options);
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

bool save_interface_options_to_config_file(unsigned total_dev_count, const nvtop_interface_option *options) {
  if (!options->config_file_location)
    return false;

  char folder_path[PATH_MAX];
  strcpy(folder_path, options->config_file_location);
  char *config_directory = dirname(folder_path);
  if (!create_config_directory_rec(config_directory))
    return false;

  FILE *config_file = fopen(options->config_file_location, "w");
  if (!config_file) {
    char *error_str = strerror(errno);
    fprintf(stderr, "Could not create config file \"%s\": %s\n", options->config_file_location, error_str);
    return false;
  }

  fprintf(config_file, "%s", do_not_modify_notice);
  // General Options
  fprintf(config_file, "[%s]\n", general_section);
  fprintf(config_file, "%s = %s\n", general_value_use_color, boolean_string(options->use_color));
  fprintf(config_file, "%s = %d\n", general_value_update_interval,
          options->saved_update_interval > 0 && !options->update_interval_edited ? options->saved_update_interval
                                                                                 : options->update_interval);
  fprintf(config_file, "%s = %s\n", general_show_messages, boolean_string(options->show_startup_messages));
  fprintf(config_file, "%s = %s\n", general_group_headers_with_plots,
          boolean_string(options->group_headers_with_plots));
  fprintf(config_file, "%s = %s\n", general_hide_device_headers, boolean_string(options->hide_device_headers));
  fprintf(config_file, "%s = %s\n", general_hide_plots, boolean_string(options->hide_plots));
  fprintf(config_file, "%s = %s\n", general_show_hostname, boolean_string(options->saved_show_hostname));
  fprintf(config_file, "%s = %s\n", general_mouse_support, boolean_string(options->saved_mouse_support));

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
  // Save the configured filters, not those the command line set for this run.
  fprintf(config_file, "%s = %s\n", process_show_graphical,
          boolean_string(options->saved_process_filters.show_graphical_processes));
  fprintf(config_file, "%s = %s\n", process_show_compute,
          boolean_string(options->saved_process_filters.show_compute_processes));
  fprintf(config_file, "%s = %s\n", process_filter_user, options->saved_process_filters.filter_user_name);
  fprintf(config_file, "%s = %s\n", process_hide_users, options->saved_process_filters.hide_user_names);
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

  // Per-Device Sections
  for (unsigned i = 0; i < total_dev_count; ++i) {
    fprintf(config_file, "\n[%s]\n", device_section);
    fprintf(config_file, "%s = %s\n", device_pdev, options->gpu_specific_opts[i].linkedGpu->pdev);
    fprintf(config_file, "%s = %s\n", device_monitor, boolean_string(!options->gpu_specific_opts[i].doNotMonitor));
    fprintf(config_file, "%s = %s\n", device_show_system_memory,
            boolean_string(options->gpu_specific_opts[i].show_system_memory));
    bool draw_any = false;
    for (enum plot_information j = plot_gpu_rate; j < plot_information_count; ++j) {
      if (plot_isset_draw_info(j, options->gpu_specific_opts[i].to_draw)) {
        fprintf(config_file, "%s = %s\n", device_shown_value, device_draw_vals[j]);
        draw_any = true;
      }
    }
    if (!draw_any)
      fprintf(config_file, "%s = %s\n", device_shown_value, device_draw_vals[plot_information_count]);
    fprintf(config_file, "\n");
  }

  fclose(config_file);
  return true;
}

extern inline plot_info_to_draw plot_add_draw_info(enum plot_information set_info, plot_info_to_draw to_draw);

extern inline plot_info_to_draw plot_remove_draw_info(enum plot_information set_info, plot_info_to_draw to_draw);

extern inline plot_info_to_draw plot_default_draw_info(void);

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
