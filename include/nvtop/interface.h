/*
 *
 * Copyright (C) 2017-2021 Maxime Schmitt <maxime.schmitt91@gmail.com>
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

#ifndef INTERFACE_H_
#define INTERFACE_H_

#include "nvtop/interface_options.h"

#include <stdbool.h>
#include <stdio.h>

struct nvtop_interface;

struct nvtop_interface *initialize_curses(unsigned total_devices, unsigned num_devices, unsigned largest_device_name,
                                          nvtop_interface_option options);

void clean_ncurses(struct nvtop_interface *interface);

void interface_check_monitored_gpu_change(struct nvtop_interface **interface, unsigned allDevCount,
                                          unsigned *num_monitored_gpus, struct list_head *monitoredGpus,
                                          struct list_head *nonMonitoredGpus);

unsigned interface_largest_gpu_name(struct list_head *devices);

void draw_gpu_info_ncurses(unsigned monitored_dev_count, struct list_head *devices, struct nvtop_interface *interface);

void save_current_data_to_ring(struct list_head *devices, struct nvtop_interface *interface);

void update_window_size_to_terminal_size(struct nvtop_interface *inter);

void interface_key(int keyId, struct nvtop_interface *inter);

bool is_escape_for_quit(struct nvtop_interface *inter);

// Whether Esc clears an applied process filter shown on screen instead of quitting.
bool interface_escape_clears_filter(const struct nvtop_interface *interface);

bool interface_freeze_processes(struct nvtop_interface *interface);

// True while the process filter query is being typed and swallows every keypress
bool interface_is_typing_filter(const struct nvtop_interface *interface);

// True while a text editor should consume keys before the main shortcuts.
bool interface_is_typing_text(const struct nvtop_interface *interface);

int interface_update_interval(const struct nvtop_interface *interface);

// Replaces the hostname shown at the right end of the shortcut bar; an empty
// label shows nothing there
void interface_set_shortcut_bar_label(const char *label);

bool show_information_messages(unsigned num_messages, const char **messages);

// The nvtop_snapshot_format_version that print_snapshot writes. It changes
// only when a reader cannot tell the difference on its own: a key removed or
// renamed, a value with another unit or meaning. A key added keeps the
// version, since its absence tells the snapshots written before it.
#define NVTOP_SNAPSHOT_FORMAT_VERSION 1

// The record separator (RS) written before and after each snapshot of
// nvtop -l, making the output a JSON text sequence (RFC 7464). A JSON text
// cannot hold a raw RS, so a reader finds the next snapshot even after one cut
// short.
#define NVTOP_SNAPSHOT_RECORD_SEPARATOR '\x1e'

// Writes the devices as one JSON object,
// {"nvtop_snapshot_format_version": ..., "devices": [...]}, followed by a
// newline
void print_snapshot(FILE *output, struct list_head *devices, bool use_fahrenheit_option, bool hide_processes_option,
                    const nvtop_interface_option *process_filter_options);

void apply_plot_colors(const unsigned char plot_color_idx[MAX_LINES_PER_PLOT]);

#endif // INTERFACE_H_
