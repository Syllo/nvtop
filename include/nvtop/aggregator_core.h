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

#ifndef NVTOP_AGGREGATOR_CORE_H__
#define NVTOP_AGGREGATOR_CORE_H__

// What nvtop-aggregate takes from nvtop, behind opaque types: the C++ of the
// aggregator does not include the headers of nvtop.

#include <stdbool.h>
#include <stddef.h>
#include <stdio.h>

#ifdef __cplusplus
extern "C" {
#endif

// The nvtop_snapshot_format_version the aggregator reads and writes
unsigned aggregator_format_version(void);

// Splits the bytes of a source into documents (see struct snapshot_framer)
struct aggregator_framer;

enum aggregator_frame {
  aggregator_frame_none,      // No complete document yet
  aggregator_frame_ready,     // A document is available
  aggregator_frame_too_large, // A document longer than the limit was dropped
  aggregator_frame_cut_short, // A document that never ended was dropped
};

struct aggregator_framer *aggregator_framer_new(size_t max_length);
void aggregator_framer_delete(struct aggregator_framer *framer);
// Returns false when out of memory
bool aggregator_framer_append(struct aggregator_framer *framer, const char *data, size_t size);
enum aggregator_frame aggregator_framer_next(struct aggregator_framer *framer, const char **document, size_t *length);
// The bytes received outside of any document, other than whitespace, so far
size_t aggregator_framer_skipped(const struct aggregator_framer *framer);

// The devices of one update of a source
struct aggregator_snapshot;

struct aggregator_snapshot *aggregator_snapshot_new(void);
void aggregator_snapshot_delete(struct aggregator_snapshot *snapshot);
// Replaces the snapshot with the document. Returns false, with a message in
// *error, when the document is not a snapshot.
bool aggregator_snapshot_parse(struct aggregator_snapshot *snapshot, const char *document, size_t length,
                               const char **error);
unsigned aggregator_snapshot_format_version(const struct aggregator_snapshot *snapshot);
// The host written by the source, empty when null
const char *aggregator_snapshot_host(const struct aggregator_snapshot *snapshot);
unsigned aggregator_snapshot_device_count(const struct aggregator_snapshot *snapshot);
// What snapshot_parse left out past its limits
void aggregator_snapshot_dropped(const struct aggregator_snapshot *snapshot, unsigned *devices, unsigned *processes,
                                 unsigned *functions);
// Appends " @label" to the name of each device, shortening the name rather
// than the label when it does not fit. A device without a name is named
// "@label".
void aggregator_snapshot_label_devices(struct aggregator_snapshot *snapshot, const char *label);
// Leaves what describes the devices and drops all their readings, processes
// included: nvtop shows them without readings and records no chart sample.
void aggregator_snapshot_clear_readings(struct aggregator_snapshot *snapshot);

// The merged snapshot: the devices of the snapshots added, in their order
struct aggregator_output;

struct aggregator_output *aggregator_output_new(void);
void aggregator_output_delete(struct aggregator_output *output);
// The snapshot must stay unchanged until the output is written
void aggregator_output_add(struct aggregator_output *output, struct aggregator_snapshot *snapshot);
// Writes the snapshot, with no host, and forgets the snapshots added.
// Returns false when writing failed.
bool aggregator_output_write(struct aggregator_output *output, FILE *stream);

#ifdef __cplusplus
}
#endif

#endif // NVTOP_AGGREGATOR_CORE_H__
