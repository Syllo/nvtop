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

#ifndef NVTOP_SNAPSHOT_WRITER_H__
#define NVTOP_SNAPSHOT_WRITER_H__

#include "nvtop/extract_gpuinfo_common.h"
#include "nvtop/interface_options.h"
#include "nvtop/json/json_shared.h"

#include <stdbool.h>
#include <stdio.h>

// When a snapshot is written, in milliseconds. time is read on
// CLOCK_MONOTONIC: its origin means nothing, only the time between two
// snapshots of one writer does, and it does not jump when the clock of the
// machine is set. unix_time is since 1970-01-01 UTC. update_interval is how
// often the writer writes a snapshot, 0 when it writes only one (-s).
struct snapshot_time {
  unsigned long long time, unix_time;
  unsigned update_interval;
};

struct snapshot_time snapshot_time_now(unsigned update_interval);

// Writes the devices as one JSON object, {"nvtop_snapshot_format_version":
// ..., "time": ..., "unix_time": ..., "update_interval": ..., "host": ...,
// "devices": [...]}, followed by a newline. The times are left out when time
// is NULL. The host
// is the machine of the devices, left out when NULL or empty.
void print_snapshot(FILE *output, const struct snapshot_time *time, const char *host, struct list_head *devices,
                    bool hide_processes_option, const nvtop_interface_option *process_filter_options);

// Writes the snapshot as one element of a JSON text sequence, as nvtop -l
// does: RS, the snapshot, then RS again, so that a reader knows the snapshot
// whole as soon as it arrives, without waiting for the next one
void print_snapshot_record(FILE *output, const struct snapshot_time *time, const char *host, struct list_head *devices,
                           bool hide_processes_option, const nvtop_interface_option *process_filter_options);

#endif // NVTOP_SNAPSHOT_WRITER_H__
