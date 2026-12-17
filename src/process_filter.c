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

bool process_matches_options(const struct gpu_process *process, const nvtop_interface_option *options) {
  if (!options)
    return true;
  // Video processes have no filter of their own: always shown
  unsigned type_mask = (options->show_graphical_processes ? gpu_process_graphical : 0) |
                       (options->show_compute_processes ? gpu_process_compute : 0) | gpu_process_video;
  // Processes of unknown type are always shown, there is nothing to filter on.
  // Idle processes are neither graphical nor compute: they are shown unless a type is filtered out.
  if (process->type == gpu_process_idle) {
    if ((type_mask & gpu_process_graphical_compute) != gpu_process_graphical_compute)
      return false;
  } else if (process->type != gpu_process_unknown && !(process->type & type_mask))
    return false;
  if (options->filter_user_name[0] && (!GPUINFO_PROCESS_FIELD_VALID(process, user_name) || !process->user_name ||
                                       strcmp(process->user_name, options->filter_user_name) != 0))
    return false;
  if (options->hide_user_names[0] && GPUINFO_PROCESS_FIELD_VALID(process, user_name) && process->user_name &&
      user_in_list(process->user_name, options->hide_user_names))
    return false;
  return true;
}
