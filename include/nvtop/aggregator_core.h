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
// The longest update nvtop --replay reads, and the aggregator from a source
size_t aggregator_max_update_length(void);
// The most devices of an update nvtop --replay shows
unsigned aggregator_max_devices(void);
// The length of string, of at least length bytes, cut to at most length bytes
// without cutting a UTF-8 character
size_t aggregator_utf8_cut(const char *string, size_t length);

// Splits the JSON text sequence of a source into its updates (see struct
// snapshot_framer)
struct aggregator_framer;

enum aggregator_frame {
  aggregator_frame_none,         // No complete update yet
  aggregator_frame_ready,        // An update is available
  aggregator_frame_too_large,    // An update longer than the limit was dropped
  aggregator_frame_not_sequence, // The source sends no JSON text sequence
};

struct aggregator_framer *aggregator_framer_new(size_t max_length);
void aggregator_framer_delete(struct aggregator_framer *framer);
// Returns false when out of memory
bool aggregator_framer_append(struct aggregator_framer *framer, const char *data, size_t size);
// The source ended cleanly: what came after its last RS is an update too, for
// a writer that put none after it. Returns false when out of memory.
bool aggregator_framer_end(struct aggregator_framer *framer);
enum aggregator_frame aggregator_framer_next(struct aggregator_framer *framer, const char **document, size_t *length);

// The devices of one update of a source
struct aggregator_snapshot;

struct aggregator_snapshot *aggregator_snapshot_new(void);
void aggregator_snapshot_delete(struct aggregator_snapshot *snapshot);
// Replaces the snapshot with the document. Returns false, with a message in
// *error, when the document is not a snapshot.
bool aggregator_snapshot_parse(struct aggregator_snapshot *snapshot, const char *document, size_t length,
                               const char **error);
unsigned aggregator_snapshot_format_version(const struct aggregator_snapshot *snapshot);
// The "time" written by the source, in milliseconds. Returns false when it
// wrote none.
bool aggregator_snapshot_time(const struct aggregator_snapshot *snapshot, unsigned long long *time);
// The "update_interval" written by the source, in milliseconds. Returns false
// when it wrote none, or one outside the range of nvtop -d.
bool aggregator_snapshot_update_interval(const struct aggregator_snapshot *snapshot, unsigned *interval);
// The longest gap between two updates of a source writing every
// update_interval milliseconds, 0 for unknown, past which the pace of its
// updates starts again
unsigned long long aggregator_longest_gap(unsigned update_interval);
// The host written by the source, empty when it wrote none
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
enum aggregator_write {
  aggregator_write_done,
  aggregator_write_without_processes, // Too long with them: written without
  aggregator_write_too_large,         // Too long even without them: not written
  aggregator_write_failed,            // errno tells why
};

// The snapshot, with no host, with the times of the aggregator and its
// update_interval in milliseconds, as one element of a JSON text sequence
// like nvtop -l (RS, the snapshot, RS), into *record, to be freed, of
// *length bytes. The snapshots added are forgotten. An update longer than
// nvtop --replay reads would be skipped by it: the processes are left out of
// it, and if that is not enough, there is no record (aggregator_write_too_large).
// aggregator_write_failed is out of memory.
enum aggregator_write aggregator_output_record(struct aggregator_output *output, unsigned update_interval,
                                               char **record, size_t *length);
// The record of aggregator_output_record, written to the stream
enum aggregator_write aggregator_output_write(struct aggregator_output *output, unsigned update_interval, FILE *stream);

#ifdef __cplusplus
}
#endif

#endif // NVTOP_AGGREGATOR_CORE_H__
