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

#include <stdbool.h>
#include <stdio.h>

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

// Writes the snapshot as one element of a JSON text sequence, as nvtop -l
// does: RS, the snapshot, then RS again, so that a reader knows the snapshot
// whole as soon as it arrives, without waiting for the next one
void print_snapshot_record(FILE *output, struct list_head *devices, bool use_fahrenheit_option,
                           bool hide_processes_option, const nvtop_interface_option *process_filter_options);

#endif // NVTOP_SNAPSHOT_WRITER_H__
