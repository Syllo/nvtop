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

#ifndef NVTOP_PROCESS_FILTER_H__
#define NVTOP_PROCESS_FILTER_H__

#include "nvtop/extract_gpuinfo_common.h"
#include "nvtop/interface_options.h"

#include <stdbool.h>

// Whether the process passes the type and user filters of the options; every
// process does without options
bool process_matches_options(const struct gpu_process *process, const nvtop_interface_option *options);

// Shows only the process types of the comma separated list, of graphics,
// compute, video, idle, unknown and all, as -t does. Returns false, leaving
// the options unchanged, when the list holds anything else or no type.
bool process_filter_set_types(nvtop_interface_option *options, const char *list);

#endif // NVTOP_PROCESS_FILTER_H__
