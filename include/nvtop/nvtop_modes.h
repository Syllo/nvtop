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

#ifndef NVTOP_MODES_H__
#define NVTOP_MODES_H__

// The modes nvtop runs in, and what they share: the command line, the
// signals, and the setup of the interface and its keys

#include "list.h"
#include "nvtop/interface.h"
#include "nvtop/interface_options.h"

#include <signal.h>
#include <stdbool.h>

// Everything the command line can ask for, before any mode is chosen
struct nvtop_cli_options {
  bool update_interval_set;
  int update_interval; // In milliseconds
  bool no_color;
  bool no_mouse;
  bool use_fahrenheit;
  bool hide_plot;
  bool hide_headers;
  bool hide_processes;
  bool hide_function_bar;
  bool show_system_memory;
  bool reverse_plot_direction;
  bool legacy_plot;
  bool legacy_bars;
  bool encode_decode_timer_set;
  double encode_decode_hide_time;
  bool show_gpu_info_bar;
  bool show_all_info_bar;
  bool enable_amdgpu_pcie_bw;
  // --sleep-after: SECONDS, or never to keep reading idle devices
  bool sleep_after_set;
  bool let_devices_sleep;
  unsigned sleep_after;
  bool dynamic_memory_units;
  bool show_snapshot;
  bool loop_snapshot;
  char *replay_path; // Path of the snapshots to show, "-" for stdin
  char *custom_config_file_path;
  char *filter_user;
  char *hide_users;
  bool filter_type_set;
  // Holds the parsed process type, user and hidden users filters
  nvtop_interface_option process_filter;
};

// Set by the signal handlers, and by a key asking to quit (signal_exit)
extern volatile sig_atomic_t signal_exit;
extern volatile sig_atomic_t signal_resize_win;
extern volatile sig_atomic_t signal_cont_received;

// Load the saved preferences of the devices, then apply the command line on
// top of them
void setup_interface_options(const struct nvtop_cli_options *cli, unsigned allDevCount, struct list_head *monitoredGpus,
                             nvtop_interface_option *allDevicesOptions);

// Do not keep the system memory option set on dedicated devices. Needs the
// static info of the devices.
void apply_system_memory_option(const struct nvtop_cli_options *cli, unsigned allDevCount,
                                nvtop_interface_option *allDevicesOptions);

// Apply a key read from the terminal. A key requesting to quit sets
// signal_exit.
void handle_input_key(int input_char, struct nvtop_interface *interface);

// Resize the windows after SIGWINCH or SIGCONT
void handle_pending_resize(struct nvtop_interface *interface);

// nvtop_monitor.c: the stats of the local devices as JSON, once (-s) or at
// every interval (-l)
int run_snapshot_mode(const struct nvtop_cli_options *cli);
// nvtop_monitor.c: the ncurses interface monitoring the local devices
int run_interactive_mode(const struct nvtop_cli_options *cli);
// nvtop_replay.c: the interface, showing the devices of the snapshots read
// from a file, a named pipe or stdin
int run_replay_mode(const struct nvtop_cli_options *cli);

#endif // NVTOP_MODES_H__
