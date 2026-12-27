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

#include "nvtop/device_runtime_pm.h"
#include "nvtop/interface_options.h"

#include <stdbool.h>
#include <stdio.h>

struct nvtop_interface;

struct nvtop_interface *initialize_curses(unsigned total_devices, unsigned num_devices, unsigned largest_device_name,
                                          nvtop_interface_option options);

// Restore the terminal and free the interface. Save preferences on a clean
// exit; leave save_options false for errors, layout rebuilds and the preview.
void clean_ncurses(struct nvtop_interface *interface, bool save_options);

// Whether the interface can take more devices now: not while setup or help is open
bool interface_can_add_devices(const struct nvtop_interface *interface);

// Monitors the devices of added_opts (their linkedGpu), with these options,
// after those monitored, which keep the history of their charts. Returns
// false, leaving the interface and the lists as they were, when out of memory.
bool interface_add_monitored_devices(struct nvtop_interface **interface, const nvtop_interface_gpu_opts *added_opts,
                                     unsigned added, unsigned *num_monitored_gpus, struct list_head *monitoredGpus,
                                     struct list_head *nonMonitoredGpus);

void interface_check_monitored_gpu_change(struct nvtop_interface **interface, unsigned allDevCount,
                                          unsigned *num_monitored_gpus, struct list_head *monitoredGpus,
                                          struct list_head *nonMonitoredGpus);

unsigned interface_largest_gpu_name(struct list_head *devices);

void draw_gpu_info_ncurses(unsigned monitored_dev_count, struct list_head *devices, struct nvtop_interface *interface);

void save_current_data_to_ring(struct list_head *devices, struct nvtop_interface *interface);

void update_window_size_to_terminal_size(struct nvtop_interface *inter);

void interface_key(int keyId, struct nvtop_interface *inter);

// After getch returned KEY_MOUSE: applies the click or the turn of the wheel
// to the interface. Returns the key it stands for, to be handled as if it had
// been typed (a shortcut of the bottom bar, Enter for a double-click), or ERR.
int interface_mouse_event(struct nvtop_interface *interface);

// Translates a key read from getch: KEY_MOUSE becomes the key its click stands
// for, or ERR when the mouse event had no key equivalent. Other keys are
// returned unchanged.
int interface_decode_key(int key, struct nvtop_interface *interface);

// What applying a key to the interface asks the caller to do.
enum interface_input_result {
  interface_input_ignored, // No interface action; the caller may handle the key
  interface_input_handled,
  interface_input_quit, // The key asks to leave the interface
};

// Interface shortcuts some modes disable, such as the layout preview.
enum interface_input_flags {
  interface_input_allow_signal = 1u << 0, // F9 opens the signal window
};

// Applies a key, decoded by interface_decode_key, to the interface, text
// entries included. Help and text editors consume keys before quit actions;
// resize applies to every screen.
// F9 only applies when the flags allow it.
enum interface_input_result interface_dispatch_key(int key, struct nvtop_interface *interface, unsigned flags);

bool is_escape_for_quit(struct nvtop_interface *inter);

// Whether Esc clears an applied process filter shown on screen instead of quitting.
bool interface_escape_clears_filter(const struct nvtop_interface *interface);

bool interface_freeze_processes(struct nvtop_interface *interface);

// True while the process filter query is being typed and swallows every keypress
bool interface_is_typing_filter(const struct nvtop_interface *interface);

// True while a text editor should consume keys before the main shortcuts.
bool interface_is_typing_text(const struct nvtop_interface *interface);

// The interval the interface refreshes at: the one chosen, or that of the
// stream replayed if longer
int interface_update_interval(const struct nvtop_interface *interface);
// The interval chosen, in milliseconds: the interface refreshes at it from
// now on, or at that of the stream replayed if longer. The configuration
// saves it only once changed in the setup window.
void interface_set_update_interval(struct nvtop_interface *interface, int interval);
// Whether the update interval was changed in the setup window
bool interface_update_interval_edited(const struct nvtop_interface *interface);
// In replay mode, the interval of the stream replayed, 0 for unknown
void interface_set_stream_update_interval(struct nvtop_interface *interface, int interval);

// Whether to let idle devices sleep, and after how long, as chosen
struct device_pm_policy interface_device_sleep_policy(const struct nvtop_interface *interface);

// Replaces the hostname shown at the right end of the shortcut bar; an empty
// label shows nothing there
void interface_set_shortcut_bar_label(const char *label);

void apply_plot_colors(const unsigned char plot_color_idx[MAX_LINES_PER_PLOT]);

#endif // INTERFACE_H_
