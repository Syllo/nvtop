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

#ifndef INTERFACE_OPTIONS_H__
#define INTERFACE_OPTIONS_H__

#include "nvtop/common.h"
#include "nvtop/extract_gpuinfo_common.h"
#include "nvtop/interface_common.h"

#include <limits.h>
#include <stdbool.h>

typedef struct {
  plot_info_to_draw to_draw;  // The set of metrics to draw for this gpu
  bool doNotMonitor;          // True if this GPU should not be monitored
  bool show_system_memory;    // Show the system RAM rather than the device memory
                              // derived from its processes, if the device shares
                              // its memory with the host
  struct gpu_info *linkedGpu; // The gpu to which this option apply
} nvtop_interface_gpu_opts;

// When the process list is a tree, each device with a row of its own and its
// processes below it
enum nvtop_process_tree {
  nvtop_process_tree_auto = 0, // Only when a monitored device has SR-IOV virtual functions
  nvtop_process_tree_always,   // Also without virtual functions, in the same display
  nvtop_process_tree_count,
};

// How much of its SR-IOV virtual functions a device header shows, from the
// most to the least. The interface falls back to less when the terminal is too
// small for the chosen one.
enum nvtop_sriov_details {
  nvtop_sriov_details_full = 0, // A cell with utilization and memory bars per function
  nvtop_sriov_details_compact,  // A short cell with the utilization and memory values per function
  nvtop_sriov_details_off,      // Only the header of the physical function
  nvtop_sriov_details_count,
};

typedef struct nvtop_interface_option_struct {
  bool
      plot_left_to_right; // true to reverse the plot refresh direction defines inactivity (0 use rate) before hiding it
  bool temperature_in_fahrenheit;                   // Switch from celsius to fahrenheit temperature scale
  bool show_hotspot_temperature;                    // Show the GPU hotspot rather than the die/edge temperature
  bool use_color;                                   // Name self explanatory
  double encode_decode_hiding_timer;                // Negative to always display, positive
  nvtop_interface_gpu_opts *gpu_specific_opts;      // GPU specific options
  char *config_file_location;                       // Location of the config file
  enum process_field process_sort_fields[process_field_count]; // Sort keys, in priority order
  unsigned process_sort_count;                     // Number of active sort keys
  bool sort_descending_order;                       // Sort in descending order
  int update_interval;                              // Interval between interface update in milliseconds
  // When positive, what the configuration file gets in place of
  // update_interval: in replay mode, the interval of the configuration,
  // rather than that of -d or of the replay
  int saved_update_interval;
  // The update interval was changed in the setup window: it is kept, and
  // saved in place of saved_update_interval
  bool update_interval_edited;
  // In replay mode, the interval of the stream replayed, 0 when unknown or
  // when not replaying: the interface refreshes no more often, as nothing
  // new would come, and the time axis of the charts would be wrong
  int stream_update_interval;
  process_field_displayed process_fields_displayed; // Which columns of the
                                                    // process list are displayed
  bool show_startup_messages;                       // True to show the startup messages
  bool group_headers_with_plots;                    // Place each device header above its chart
  bool hide_device_headers;                         // Hide the device information panels
  bool hide_plots;                                  // Hide charts while keeping the selected metrics
  // Show the name of this machine at the end of the shortcut bar. A replay
  // always shows what it replays.
  bool show_hostname;
  // What F12 saves for show_hostname: that of the configuration, or the one
  // chosen in the setup window, not the one NVTOP_HOSTNAME turned on
  bool saved_show_hostname;
  // Clicks and the wheel act on the interface. Capturing the mouse leaves the
  // terminal's own text selection to Shift and drag.
  bool mouse_support;
  // What F12 saves for mouse_support: that of the configuration, or the one
  // chosen in the setup window, not the one --no-mouse turned off
  bool saved_mouse_support;
  bool filter_nvtop_pid;                            // Do not show nvtop pid in the processes list
  // The processes come from another system (replay): their PIDs are not those
  // of local processes, so nothing may signal them or compare them with the
  // PID of nvtop. Not saved to the config file.
  bool imported_processes;
  bool show_graphical_processes;                    // Show the processes doing graphics work
  bool show_compute_processes;                      // Show the processes doing compute work
  char filter_user_name[64];                        // Show only this user processes, empty string for all users
  char hide_user_names[256];                        // Comma separated users whose processes are hidden
  // The process filters F12 saves, as loaded from the configuration file or set
  // in setup. The command line filters only override the fields above for the
  // current run, so they are never saved.
  struct {
    bool show_graphical_processes;
    bool show_compute_processes;
    char filter_user_name[64];
    char hide_user_names[256];
  } saved_process_filters;
  bool has_monitored_set_changed;                   // True if the set of monitored gpu was modified through the interface
  bool has_gpu_info_bar;                            // Show the dynamic GPU parameters (clock domains, NVLink errors)
  bool has_all_info_bar;                            // Show the static specs and the secondary clock domains
  bool plot_legend_values;                          // Append the latest value to each plot legend
  bool hide_processes_list;                         // Hide processes list
  bool dynamic_memory_units;                        // Scale process memory units automatically
  enum nvtop_process_tree process_tree;             // When the process list is a tree
  unsigned char gpu_plot_color_idx[MAX_LINES_PER_PLOT]; // index into plot_color_names[] per plot slot
  enum nvtop_plot_style plot_style;                     // How the graph lines are rendered
  enum nvtop_meter_style meter_style;                   // How the utilization meters are rendered
  struct nvtop_meter_levels meter_levels;               // Where the graphical meters turn yellow, then red
  bool meter_effective_load;                            // Overlay the effective load on the utilization meter
  enum nvtop_sriov_details sriov_details;               // SR-IOV virtual functions in the device headers
} nvtop_interface_option;

inline bool plot_isset_draw_info(enum plot_information check_info, plot_info_to_draw to_draw) {
  return (to_draw & (1 << check_info)) > 0;
}

inline unsigned plot_count_draw_info(plot_info_to_draw to_draw) {
  unsigned count = 0;
  for (int i = plot_gpu_rate; i < plot_information_count; ++i) {
    count += plot_isset_draw_info((enum plot_information)i, to_draw);
  }
  return count;
}

inline plot_info_to_draw plot_add_draw_info(enum plot_information set_info, plot_info_to_draw to_draw) {
  if (plot_count_draw_info(to_draw) < MAX_LINES_PER_PLOT)
    return to_draw | (1 << set_info);
  else
    return to_draw;
}

inline plot_info_to_draw plot_remove_draw_info(enum plot_information reset_info, plot_info_to_draw to_draw) {
  return to_draw & (~(1 << reset_info));
}

inline plot_info_to_draw plot_default_draw_info(void) { return (1 << plot_gpu_rate) | (1 << plot_gpu_mem_rate); }

// Default plots for NPU backends that expose HVX/HMX. Built through
// plot_add_draw_info() so the MAX_LINES_PER_PLOT limit is always respected.
static inline plot_info_to_draw plot_npu_default_draw_info(void) {
  plot_info_to_draw to_draw = plot_default_draw_info();
  to_draw = plot_add_draw_info(plot_hvx_util_rate, to_draw);
  to_draw = plot_add_draw_info(plot_hmx_util_rate, to_draw);
  return to_draw;
}

void alloc_interface_options_internals(char *config_file_location, unsigned num_devices, struct list_head *devices,
                                       nvtop_interface_option *options);

unsigned interface_check_and_fix_monitored_gpus(unsigned num_devices, struct list_head *monitoredGpus,
                                                struct list_head *nonMonitoredGpus, nvtop_interface_option *options);

bool load_interface_options_from_config_file(unsigned num_devices, nvtop_interface_option *options);

// Normalize a comma separated list of nonempty names without internal whitespace.
// Empty input clears the list. Invalid or overlong input leaves it unchanged.
bool interface_set_hidden_users(nvtop_interface_option *options, const char *input);

// The interval the interface refreshes at: update_interval, or
// stream_update_interval if longer
int interface_effective_update_interval(const nvtop_interface_option *options);

// Set the only user whose processes are shown, trimming surrounding whitespace.
// Empty input shows all users. A name with whitespace, control characters or
// too long to fit leaves the option unchanged and returns false.
bool interface_set_filter_user(nvtop_interface_option *options, const char *input);

// Make the process filters in effect the ones F12 saves.
void interface_keep_process_filters_for_saving(nvtop_interface_option *options);

void interface_set_process_sort(nvtop_interface_option *options, enum process_field field);

// One-based priority of a selected sort key, or zero when it is unselected.
unsigned interface_process_sort_priority(const nvtop_interface_option *options, enum process_field field);

// Append an unselected key or remove a selected key, keeping at least one key.
void interface_toggle_process_sort(nvtop_interface_option *options, enum process_field field);

// Swap a selected sort key with the next higher (toward [1]) or lower priority key.
// Unselected fields and keys already at that end are left unchanged.
void interface_move_process_sort(nvtop_interface_option *options, enum process_field field, bool higher);

// Remove hidden/invalid/duplicate keys and choose a default if none remain.
void interface_normalize_process_sort(nvtop_interface_option *options, process_field_displayed displayed_fields);

bool save_interface_options_to_config_file(unsigned total_dev_count, const nvtop_interface_option *options);

inline bool process_is_field_displayed(enum process_field field, process_field_displayed fields_displayed) {
  return (fields_displayed & (1 << field)) > 0;
}

inline process_field_displayed process_remove_field_to_display(enum process_field field,
                                                               process_field_displayed fields_displayed) {
  return fields_displayed & (~(1 << field));
}

inline process_field_displayed process_add_field_to_display(enum process_field field,
                                                            process_field_displayed fields_displayed) {
  return fields_displayed | (1 << field);
}

inline process_field_displayed process_default_displayed_field(void) {
  process_field_displayed to_display = 0;
  for (int field = process_pid; field < process_field_count; ++field) {
    to_display = process_add_field_to_display((enum process_field)field, to_display);
  }
  to_display = process_remove_field_to_display(process_enc_rate, to_display);
  to_display = process_remove_field_to_display(process_dec_rate, to_display);
  return to_display;
}

inline unsigned process_field_displayed_count(process_field_displayed fields_displayed) {
  unsigned displayed_count = 0;
  for (int field = process_pid; field < process_field_count; ++field) {
    if (process_is_field_displayed((enum process_field)field, fields_displayed))
      displayed_count++;
  }
  return displayed_count;
}

enum process_field process_default_sort_by_from(process_field_displayed fields_displayed);

#endif // INTERFACE_OPTIONS_H__
