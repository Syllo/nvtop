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

#ifndef NVTOP_SNAPSHOT_READER_H__
#define NVTOP_SNAPSHOT_READER_H__

#include "nvtop/extract_gpuinfo_common.h"

#include <stdbool.h>
#include <stddef.h>

// Reads back the JSON text sequence written by nvtop -l: a stream of
// objects, one per update, each with its nvtop_snapshot_format_version and
// the list of the devices of that update.

// What an update can hold, far above real systems, so that the memory used
// for an update stays bounded whatever the input. What is past these limits is
// dropped (see struct snapshot).
#define SNAPSHOT_MAX_DEVICES 64
#define SNAPSHOT_MAX_SRIOV_FUNCTIONS 64 // A PF and its 63 VFs
#define SNAPSHOT_MAX_PROCESSES 2048     // Per device

// Splits a JSON text sequence (RFC 7464) into its updates: the bytes between
// two record separators (RS). A JSON text cannot hold a raw RS, so an update
// cut short, e.g. by a writer killed in the middle of it, ends at the next RS
// without taking the next updates with it. nvtop -l writes an RS after each
// update too, so that an update is whole as soon as it arrives. What holds
// only whitespace, e.g. between two RS in a row, is no update. The bytes can
// arrive in pieces of any size, and only the update being received is kept.
// A JSON text sequence starts with an RS: any other input, e.g. the single
// JSON text of nvtop -s, is refused rather than guessed at.
struct snapshot_framer {
  char *buffer;
  size_t length;   // Bytes in buffer
  size_t capacity; // Allocated size of buffer
  size_t start;    // Offset of the update being received
  size_t scanned;  // Bytes of buffer searched for an RS so far
  size_t max_length;
  bool discarding;   // The current update is too large: drop it until it ends
  bool started;      // The first byte of the input was checked
  bool not_sequence; // The input does not start with an RS: nothing of it is read
};

enum snapshot_frame_result {
  snapshot_frame_none,         // No complete update yet
  snapshot_frame_ready,        // An update is available
  snapshot_frame_too_large,    // An update longer than max_length was dropped
  snapshot_frame_not_sequence, // The input is no JSON text sequence, from then on
};

// Largest update nvtop --replay and nvtop-aggregate keep, far above what
// nvtop writes for real systems (about 360 KiB for 8 GPUs of 100 processes
// each), which bounds the memory a malformed or hostile input can take
#define SNAPSHOT_MAX_UPDATE_LENGTH (4u << 20)

// The update_interval read, in milliseconds: that of nvtop -d
#define SNAPSHOT_MIN_UPDATE_INTERVAL 100u
#define SNAPSHOT_MAX_UPDATE_INTERVAL 99900u

// A reader pacing the updates by their time starts the pace again after a
// gap of more than that many update_interval of the writer, or of
// SNAPSHOT_LONGEST_GAP_WITHOUT_INTERVAL milliseconds without one
#define SNAPSHOT_GAP_INTERVALS 10u
#define SNAPSHOT_LONGEST_GAP_WITHOUT_INTERVAL 5000u

void snapshot_framer_init(struct snapshot_framer *framer, size_t max_length);
void snapshot_framer_free(struct snapshot_framer *framer);
// Adds received bytes. Returns false when out of memory.
bool snapshot_framer_append(struct snapshot_framer *framer, const char *data, size_t size);
// Looks for the next complete update. When ready, *document and *length
// describe it until the next call to the framer. It is given as is, for
// snapshot_parse to check.
enum snapshot_frame_result snapshot_framer_next(struct snapshot_framer *framer, const char **document, size_t *length);

// The devices of one update, in their order of the document. Each device owns
// its processes (with their command line and user name), SR-IOV functions and
// imported answers of its backend (gpu_info.imported); its list and vendor are
// left unset.
struct snapshot {
  unsigned format_version; // nvtop_snapshot_format_version
  // When the writer wrote it, and how often it writes, in milliseconds (see
  // struct snapshot_time). An update_interval outside the range of nvtop -d
  // is left out.
  bool has_time, has_unix_time, has_update_interval;
  unsigned long long time, unix_time;
  unsigned update_interval;
  char host[256]; // The machine of the devices, empty when not given
  unsigned device_count;
  struct gpu_info *devices;
  // Left out past the limits: devices of the update, and the most processes
  // and SR-IOV functions of one of its devices
  unsigned dropped_devices, dropped_processes, dropped_functions;
};

// Parses one update. Returns false, with a message in *error, when the
// update is not a snapshot object, with its nvtop_snapshot_format_version and
// its list of device objects, followed by nothing but JSON whitespace. Values that
// are missing, null or of an unexpected kind are left invalid, like a backend
// that cannot read them.
bool snapshot_parse(const char *document, size_t length, struct snapshot *snapshot, const char **error);
void snapshot_free(struct snapshot *snapshot);

// Replaces the data of destination, freeing what it held, with that of
// source, which is left empty. Keeps the list and vendor of destination.
void snapshot_move_device(struct gpu_info *destination, struct gpu_info *source);
// Frees what a device filled by snapshot_parse or snapshot_move_device owns,
// including processes past processes_count.
void snapshot_clear_device(struct gpu_info *device);

#endif // NVTOP_SNAPSHOT_READER_H__
