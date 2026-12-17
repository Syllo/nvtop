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

#include "nvtop/process_filter.h"

#include <string.h>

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

bool process_filter_set_types(nvtop_interface_option *options, const char *list) {
  static const char *names[] = {"graphics", "compute", "video", "idle", "unknown", "all"};
  enum { names_count = sizeof(names) / sizeof(names[0]) };
  bool shown[names_count] = {false};
  // Each name, empty ones included, must be one of the names
  for (const char *name = list;; ++name) {
    size_t length = strcspn(name, ",");
    unsigned type = 0;
    while (type < names_count && (strlen(names[type]) != length || strncmp(name, names[type], length) != 0))
      ++type;
    if (type == names_count)
      return false;
    shown[type] = true;
    name += length;
    if (!*name)
      break;
  }
  bool all = shown[5];
  options->show_graphical_processes = all || shown[0];
  options->show_compute_processes = all || shown[1];
  options->show_video_processes = all || shown[2];
  options->show_idle_processes = all || shown[3];
  options->show_unknown_processes = all || shown[4];
  return true;
}

bool process_matches_options(const struct gpu_process *process, const nvtop_interface_option *options) {
  if (!options)
    return true;
  bool shown_type;
  switch (process->type) {
  case gpu_process_unknown:
    shown_type = options->show_unknown_processes;
    break;
  case gpu_process_idle:
    shown_type = options->show_idle_processes;
    break;
  default:
    // A process doing several kinds of work shows while any of them is shown
    shown_type =
        (options->show_graphical_processes && gpu_process_type_includes(process->type, gpu_process_graphical)) ||
        (options->show_compute_processes && gpu_process_type_includes(process->type, gpu_process_compute)) ||
        (options->show_video_processes && gpu_process_type_includes(process->type, gpu_process_video));
    break;
  }
  if (!shown_type)
    return false;
  if (options->filter_user_name[0] && (!GPUINFO_PROCESS_FIELD_VALID(process, user_name) || !process->user_name ||
                                       strcmp(process->user_name, options->filter_user_name) != 0))
    return false;
  if (options->hide_user_names[0] && GPUINFO_PROCESS_FIELD_VALID(process, user_name) && process->user_name &&
      user_in_list(process->user_name, options->hide_user_names))
    return false;
  return true;
}
