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

#include "nvtop/aggregator_core.h"
#include "nvtop/json/nvtop_json.h"

#include <errno.h>
#include <stdlib.h>
#include <string.h>

unsigned aggregator_format_version(void) { return NVTOP_SNAPSHOT_FORMAT_VERSION; }

size_t aggregator_max_update_length(void) { return SNAPSHOT_MAX_UPDATE_LENGTH; }

unsigned aggregator_max_devices(void) { return SNAPSHOT_MAX_DEVICES; }

size_t aggregator_utf8_cut(const char *string, size_t length) {
  // The bytes after the first of a character are 10xxxxxx
  while (length > 0 && ((unsigned char)string[length] & 0xC0) == 0x80)
    length--;
  return length;
}

struct aggregator_framer {
  struct snapshot_framer framer;
};

struct aggregator_framer *aggregator_framer_new(size_t max_length) {
  struct aggregator_framer *framer = malloc(sizeof(*framer));
  if (framer)
    snapshot_framer_init(&framer->framer, max_length);
  return framer;
}

void aggregator_framer_delete(struct aggregator_framer *framer) {
  if (!framer)
    return;
  snapshot_framer_free(&framer->framer);
  free(framer);
}

bool aggregator_framer_append(struct aggregator_framer *framer, const char *data, size_t size) {
  return snapshot_framer_append(&framer->framer, data, size);
}

bool aggregator_framer_end(struct aggregator_framer *framer) {
  static const char separator = NVTOP_SNAPSHOT_RECORD_SEPARATOR;
  return snapshot_framer_append(&framer->framer, &separator, 1);
}

enum aggregator_frame aggregator_framer_next(struct aggregator_framer *framer, const char **document, size_t *length) {
  switch (snapshot_framer_next(&framer->framer, document, length)) {
  case snapshot_frame_ready:
    return aggregator_frame_ready;
  case snapshot_frame_too_large:
    return aggregator_frame_too_large;
  case snapshot_frame_not_sequence:
    return aggregator_frame_not_sequence;
  case snapshot_frame_none:
  default:
    return aggregator_frame_none;
  }
}

struct aggregator_snapshot {
  struct snapshot snapshot;
};

struct aggregator_snapshot *aggregator_snapshot_new(void) { return calloc(1, sizeof(struct aggregator_snapshot)); }

void aggregator_snapshot_delete(struct aggregator_snapshot *snapshot) {
  if (!snapshot)
    return;
  snapshot_free(&snapshot->snapshot);
  free(snapshot);
}

bool aggregator_snapshot_parse(struct aggregator_snapshot *snapshot, const char *document, size_t length,
                               const char **error) {
  snapshot_free(&snapshot->snapshot);
  return snapshot_parse(document, length, &snapshot->snapshot, error);
}

unsigned aggregator_snapshot_format_version(const struct aggregator_snapshot *snapshot) {
  return snapshot->snapshot.format_version;
}

bool aggregator_snapshot_time(const struct aggregator_snapshot *snapshot, unsigned long long *time) {
  *time = snapshot->snapshot.time;
  return snapshot->snapshot.has_time;
}

bool aggregator_snapshot_update_interval(const struct aggregator_snapshot *snapshot, unsigned *interval) {
  *interval = snapshot->snapshot.update_interval;
  return snapshot->snapshot.has_update_interval;
}

unsigned long long aggregator_longest_gap(unsigned update_interval) {
  return update_interval ? (unsigned long long)SNAPSHOT_GAP_INTERVALS * update_interval
                         : SNAPSHOT_LONGEST_GAP_WITHOUT_INTERVAL;
}

const char *aggregator_snapshot_host(const struct aggregator_snapshot *snapshot) { return snapshot->snapshot.host; }

unsigned aggregator_snapshot_device_count(const struct aggregator_snapshot *snapshot) {
  return snapshot->snapshot.device_count;
}

void aggregator_snapshot_dropped(const struct aggregator_snapshot *snapshot, unsigned *devices, unsigned *processes,
                                 unsigned *functions) {
  *devices = snapshot->snapshot.dropped_devices;
  *processes = snapshot->snapshot.dropped_processes;
  *functions = snapshot->snapshot.dropped_functions;
}

void aggregator_snapshot_label_devices(struct aggregator_snapshot *snapshot, const char *label) {
  for (unsigned i = 0; i < snapshot->snapshot.device_count; ++i) {
    struct gpuinfo_static_info *static_info = &snapshot->snapshot.devices[i].static_info;
    char *name = static_info->device_name;
    const size_t size = sizeof(static_info->device_name);
    // " @" and the label, with its terminating NUL, are kept whole
    size_t suffix_length = strlen(label) + 2;
    if (suffix_length >= size)
      suffix_length = size - 1;
    size_t name_length = GPUINFO_STATIC_FIELD_VALID(static_info, device_name) ? strlen(name) : 0;
    if (name_length + suffix_length >= size)
      name_length = aggregator_utf8_cut(name, size - 1 - suffix_length);
    if (name_length) {
      snprintf(name + name_length, size - name_length, " @%s", label);
    } else {
      snprintf(name, size, "@%s", label);
      SET_VALID(gpuinfo_device_name_valid, static_info->valid);
    }
  }
}

void aggregator_snapshot_clear_readings(struct aggregator_snapshot *snapshot) {
  for (unsigned i = 0; i < snapshot->snapshot.device_count; ++i) {
    struct gpu_info *device = &snapshot->snapshot.devices[i];
    RESET_ALL(device->dynamic_info.valid);
    device->dynamic_info.extra_clock_count = 0;
    // Whether it sleeps is a reading too
    device->runtime_state = gpu_runtime_state_running;
    for (unsigned j = 0; j < device->processes_array_size; ++j) {
      free(device->processes[j].cmdline);
      free(device->processes[j].user_name);
    }
    free(device->processes);
    device->processes = NULL;
    device->processes_count = 0;
    device->processes_array_size = 0;
    device->processes_query_succeeded = false;
    // The functions stay, without their readings
    for (unsigned j = 0; j < device->sriov_function_count; ++j) {
      struct gpu_sriov_function *function = &device->sriov_functions[j];
      function->gpu_util_valid = function->encoder_valid = function->decoder_valid = false;
      // The total of a VF is its share of the memory, read at each refresh
      // as the total of the device is
      function->memory_valid = function->total_memory_valid = false;
    }
  }
}

struct aggregator_output {
  struct list_head devices;
};

struct aggregator_output *aggregator_output_new(void) {
  struct aggregator_output *output = malloc(sizeof(*output));
  if (output)
    INIT_LIST_HEAD(&output->devices);
  return output;
}

void aggregator_output_delete(struct aggregator_output *output) { free(output); }

void aggregator_output_add(struct aggregator_output *output, struct aggregator_snapshot *snapshot) {
  for (unsigned i = 0; i < snapshot->snapshot.device_count; ++i)
    list_add_tail(&snapshot->snapshot.devices[i].list, &output->devices);
}

// The record of the devices, in memory, NULL when out of memory. What a
// reader takes for the update is all of it but the two RS.
static char *output_record(const struct snapshot_time *time, struct list_head *devices, bool hide_processes,
                           size_t *length) {
  char *record = NULL;
  FILE *memory = open_memstream(&record, length);
  if (!memory)
    return NULL;
  print_snapshot_record(memory, time, NULL, devices, hide_processes, NULL);
  if (fclose(memory) != 0) {
    free(record);
    return NULL;
  }
  return record;
}

enum aggregator_write aggregator_output_record(struct aggregator_output *output, unsigned update_interval,
                                               char **record_out, size_t *length_out) {
  enum aggregator_write result = aggregator_write_done;
  // The sources have clocks of their own: the merged snapshot is timed by
  // the aggregator, so that nvtop paces a recording of it too
  const struct snapshot_time time = snapshot_time_now(update_interval);
  size_t length;
  char *record = output_record(&time, &output->devices, false, &length);
  if (record && length - 2 > SNAPSHOT_MAX_UPDATE_LENGTH) {
    free(record);
    result = aggregator_write_without_processes;
    record = output_record(&time, &output->devices, true, &length);
    if (record && length - 2 > SNAPSHOT_MAX_UPDATE_LENGTH) {
      free(record);
      INIT_LIST_HEAD(&output->devices);
      return aggregator_write_too_large;
    }
  }
  INIT_LIST_HEAD(&output->devices);
  if (!record) {
    errno = ENOMEM;
    return aggregator_write_failed;
  }
  *record_out = record;
  *length_out = length;
  return result;
}

enum aggregator_write aggregator_output_write(struct aggregator_output *output, unsigned update_interval,
                                              FILE *stream) {
  char *record;
  size_t length;
  enum aggregator_write result = aggregator_output_record(output, update_interval, &record, &length);
  if (result == aggregator_write_too_large || result == aggregator_write_failed)
    return result;
  bool written = fwrite(record, 1, length, stream) == length && fflush(stream) == 0;
  free(record);
  return written ? result : aggregator_write_failed;
}
