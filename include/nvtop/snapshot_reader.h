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

// Reads back the JSON written by nvtop -s and -l: a stream of top-level
// objects, one per update, each with its nvtop_snapshot_format_version and
// the list of the devices of that update.

// What an update can hold, far above real systems, so that the memory used
// for an update stays bounded whatever the input. What is past these limits is
// dropped (see struct snapshot).
#define SNAPSHOT_MAX_DEVICES 64
#define SNAPSHOT_MAX_SRIOV_FUNCTIONS 64 // A PF and its 63 VFs
#define SNAPSHOT_MAX_PROCESSES 2048     // Per device

// Splits a stream of bytes into its top-level JSON documents. The bytes can
// arrive in pieces of any size: the framer keeps its state between them and
// examines each byte once. Only the document being received is kept.
//
// A document cut short, e.g. by a writer killed in the middle of an update,
// never closes, and when cut inside a string it also leaves the framer on the
// wrong side of every quote that follows. nvtop starts each update with a '{'
// at the beginning of a line and indents everything else, and a valid JSON
// string cannot hold a raw newline: a '{' right after a newline always starts
// a new document, ending the one being received as cut short.
struct snapshot_framer {
  char *buffer;
  size_t length;   // Bytes in buffer
  size_t capacity; // Allocated size of buffer
  size_t start;    // Offset of the document being received
  size_t scanned;  // Bytes of buffer examined so far
  size_t max_length;
  unsigned depth; // Arrays and objects open in the current document
  bool in_string, escaped;
  bool line_start; // The next byte begins a line
  bool discarding; // The current document is too large: drop it until it ends
  size_t skipped;  // Bytes outside of any document, other than whitespace
};

enum snapshot_frame_result {
  snapshot_frame_none,      // No complete document yet
  snapshot_frame_ready,     // A document is available
  snapshot_frame_too_large, // A document longer than max_length was dropped
  snapshot_frame_cut_short, // A document that never ended was dropped
};

void snapshot_framer_init(struct snapshot_framer *framer, size_t max_length);
void snapshot_framer_free(struct snapshot_framer *framer);
// Adds received bytes. Returns false when out of memory.
bool snapshot_framer_append(struct snapshot_framer *framer, const char *data, size_t size);
// Looks for the next complete document. When ready, *document and *length
// describe it until the next call to the framer.
enum snapshot_frame_result snapshot_framer_next(struct snapshot_framer *framer, const char **document, size_t *length);
// True while the bytes of an unfinished document are pending, e.g. to report
// a stream ending in the middle of an update.
bool snapshot_framer_has_partial(const struct snapshot_framer *framer);

// The devices of one update, in their order of the document. Each device owns
// its processes (with their command line and user name), SR-IOV functions and
// imported answers of its backend (gpu_info.imported); its list and vendor are
// left unset.
struct snapshot {
  unsigned format_version; // nvtop_snapshot_format_version
  char host[256];          // The machine of the devices, empty when null
  unsigned device_count;
  struct gpu_info *devices;
  // Left out past the limits: devices of the update, and the most processes
  // and SR-IOV functions of one of its devices
  unsigned dropped_devices, dropped_processes, dropped_functions;
};

// Parses one document. Returns false, with a message in *error, when the
// document is not a snapshot object with its nvtop_snapshot_format_version
// and its list of device objects. Values that are missing, null or of an
// unexpected kind are left invalid, like a backend that cannot read them.
bool snapshot_parse(const char *document, size_t length, struct snapshot *snapshot, const char **error);
void snapshot_free(struct snapshot *snapshot);

// Replaces the data of destination, freeing what it held, with that of
// source, which is left empty. Keeps the list and vendor of destination.
void snapshot_move_device(struct gpu_info *destination, struct gpu_info *source);
// Frees what a device filled by snapshot_parse or snapshot_move_device owns,
// including processes past processes_count.
void snapshot_clear_device(struct gpu_info *device);

#endif // NVTOP_SNAPSHOT_READER_H__
