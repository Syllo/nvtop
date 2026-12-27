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

#include "nvtop/common.h"
#include "nvtop/json/json_shared.h"
#include "nvtop/json/snapshot_reader.h"

#include "cJSON.h"

#include <errno.h>
#include <limits.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

void snapshot_framer_init(struct snapshot_framer *framer, size_t max_length) {
  *framer = (struct snapshot_framer){.max_length = max_length};
}

void snapshot_framer_free(struct snapshot_framer *framer) {
  free(framer->buffer);
  snapshot_framer_init(framer, framer->max_length);
}

// Forget the bytes before the update being received, which also ends the
// lifetime of the update last returned by snapshot_framer_next
static void framer_drop_consumed(struct snapshot_framer *framer) {
  if (!framer->start)
    return;
  memmove(framer->buffer, framer->buffer + framer->start, framer->length - framer->start);
  framer->length -= framer->start;
  framer->scanned -= framer->start;
  framer->start = 0;
}

bool snapshot_framer_append(struct snapshot_framer *framer, const char *data, size_t size) {
  framer_drop_consumed(framer);
  if (size > framer->capacity - framer->length) {
    if (size > SIZE_MAX / 2 - framer->length)
      return false;
    size_t capacity = framer->capacity ? framer->capacity : 4096;
    while (capacity < framer->length + size)
      capacity *= 2;
    char *buffer = realloc(framer->buffer, capacity);
    if (!buffer)
      return false;
    framer->buffer = buffer;
    framer->capacity = capacity;
  }
  memcpy(framer->buffer + framer->length, data, size);
  framer->length += size;
  return true;
}

// The whitespace JSON allows around a text
static bool json_whitespace(char c) { return c == ' ' || c == '\t' || c == '\n' || c == '\r'; }

static bool blank(const char *text, size_t length) {
  for (size_t i = 0; i < length; ++i)
    if (!json_whitespace(text[i]))
      return false;
  return true;
}

enum snapshot_frame_result snapshot_framer_next(struct snapshot_framer *framer, const char **document, size_t *length) {
  framer_drop_consumed(framer);
  if (!framer->started && framer->length > 0) {
    framer->started = true;
    framer->not_sequence = framer->buffer[0] != NVTOP_SNAPSHOT_RECORD_SEPARATOR;
  }
  if (framer->not_sequence) {
    framer->start = framer->scanned = framer->length;
    return snapshot_frame_not_sequence;
  }
  while (framer->scanned < framer->length) {
    const char *separator =
        memchr(framer->buffer + framer->scanned, NVTOP_SNAPSHOT_RECORD_SEPARATOR, framer->length - framer->scanned);
    if (!separator)
      break;
    size_t start = framer->start, end = (size_t)(separator - framer->buffer);
    bool discarding = framer->discarding;
    framer->start = framer->scanned = end + 1;
    framer->discarding = false;
    if (discarding || end - start > framer->max_length)
      return snapshot_frame_too_large;
    if (!blank(framer->buffer + start, end - start)) {
      *document = framer->buffer + start;
      *length = end - start;
      return snapshot_frame_ready;
    }
  }
  framer->scanned = framer->length;
  // Keep at most max_length bytes of an update: past that, drop its bytes
  // until the next RS
  if (framer->length - framer->start > framer->max_length) {
    framer->discarding = true;
    framer->start = framer->length;
  }
  return snapshot_frame_none;
}

/*
 * The values of the snapshot are JSON numbers in SI units (see
 * docs/snapshot-format.md), converted back to the units of the device data.
 */

static const cJSON *member(const cJSON *object, const char *key) {
  return cJSON_GetObjectItemCaseSensitive(object, key);
}

// A value rounded to the nearest integer, when it is not negative and that
// integer is at most max
static bool round_in_range(double value, unsigned long long max, unsigned long long *rounded) {
  if (!(value >= 0.))
    return false;
  // The limits are either ULLONG_MAX, whose double rounds to 2^64, or integers
  // below 2^53 where both max and max + 1 are exact in a double
  double nearest = value + 0.5;
  if (!(nearest < (double)max + 1.))
    return false;
  *rounded = (unsigned long long)nearest;
  return true;
}

// A number divided by unit and rounded to the nearest integer
static bool read_scaled(const cJSON *item, double unit, unsigned long long max, unsigned long long *value) {
  return cJSON_IsNumber(item) && round_in_range(item->valuedouble / unit, max, value);
}

static bool read_in_unit(const cJSON *object, const char *key, double unit, unsigned *value) {
  unsigned long long scaled;
  if (!read_scaled(member(object, key), unit, UINT_MAX, &scaled))
    return false;
  *value = (unsigned)scaled;
  return true;
}

// A count, or a value in the unit of the device data already: milliwatts,
// RPM, or a percentage that can go above 100 like the CPU usage of a process
// using several cores
static bool read_number(const cJSON *object, const char *key, unsigned *value) {
  return read_in_unit(object, key, 1., value);
}

static bool read_bool(const cJSON *object, const char *key) { return cJSON_IsTrue(member(object, key)); }

/*
 * The strings of a snapshot end up on the terminal, and a snapshot can come
 * from another machine. JSON escapes let a string carry any control
 * character: ncurses shows most of them as ^X, but carries out a newline, a
 * tab or a backspace, and some terminals take the C1 controls (U+0080 to
 * U+009F) as the start of an escape sequence. Each of them becomes a '?'.
 */
static void replace_control_characters(char *string) {
  char *write = string;
  for (const unsigned char *read = (const unsigned char *)string; *read;) {
    if (*read < 0x20 || *read == 0x7f) {
      *write++ = '?';
      read++;
    } else if (read[0] == 0xc2 && read[1] >= 0x80 && read[1] <= 0x9f) {
      *write++ = '?';
      read += 2;
    } else {
      *write++ = (char)*read++;
    }
  }
  *write = '\0';
}

// Copies a string value, truncated to the destination
static bool read_string(const cJSON *object, const char *key, char *destination, size_t size) {
  const cJSON *item = member(object, key);
  if (!cJSON_IsString(item))
    return false;
  snprintf(destination, size, "%s", item->valuestring);
  replace_control_characters(destination);
  return true;
}

static char *read_string_copy(const cJSON *object, const char *key) {
  const cJSON *item = member(object, key);
  char *copy = cJSON_IsString(item) ? strdup(item->valuestring) : NULL;
  if (copy)
    replace_control_characters(copy);
  return copy;
}

// Percentages above 100 are not something the meters can show
static bool read_percent(const cJSON *object, const char *key, unsigned *value) {
  if (!read_number(object, key, value))
    return false;
  if (*value > 100)
    *value = 100;
  return true;
}

// Written in Hz, read in MHz
static bool read_mhz(const cJSON *object, const char *key, unsigned *value) {
  return read_in_unit(object, key, 1e6, value);
}

// Written in bytes per second, read in KiB/s
static bool read_kib_per_second(const cJSON *object, const char *key, unsigned *value) {
  return read_in_unit(object, key, 1024., value);
}

static bool read_kib_per_second_long(const cJSON *object, const char *key, unsigned long long *value) {
  return read_scaled(member(object, key), 1024., ULLONG_MAX, value);
}

// Byte counts, and the other counts too large for an unsigned
static bool read_bytes(const cJSON *object, const char *key, unsigned long long *value) {
  return read_scaled(member(object, key), 1., ULLONG_MAX, value);
}

static bool read_milliseconds(const cJSON *object, const char *key, double *value) {
  const cJSON *item = member(object, key);
  unsigned long long milliseconds;
  if (!cJSON_IsNumber(item) || !round_in_range(item->valuedouble, NVTOP_PROCESS_TIME_MAX_MILLISECONDS, &milliseconds))
    return false;
  *value = (double)milliseconds / 1000.;
  return true;
}

static bool read_host_memory(const cJSON *object, const char *key, unsigned long *value) {
  unsigned long long bytes;
  if (!read_scaled(member(object, key), 1., ULONG_MAX, &bytes))
    return false;
  *value = (unsigned long)bytes;
  return true;
}

// Written in millikelvin, read in degrees Celsius. Below 0°C does not fit the
// field.
static bool read_temperature(const cJSON *object, const char *key, unsigned *celsius) {
  const cJSON *item = member(object, key);
  unsigned long long value;
  if (!cJSON_IsNumber(item) || !round_in_range((item->valuedouble - 273150.) / 1000., UINT_MAX, &value))
    return false;
  *celsius = (unsigned)value;
  return true;
}

#define READ_STATIC(reader, key, field)                                                                                \
  do {                                                                                                                 \
    if (reader(object, key, &static_info->field))                                                                      \
      SET_VALID(gpuinfo_##field##_valid, static_info->valid);                                                          \
  } while (0)

#define READ_DYNAMIC(reader, key, field)                                                                               \
  do {                                                                                                                 \
    if (reader(object, key, &dynamic_info->field))                                                                     \
      SET_VALID(gpuinfo_##field##_valid, dynamic_info->valid);                                                         \
  } while (0)

#define READ_PROCESS(reader, key, field)                                                                               \
  do {                                                                                                                 \
    if (reader(object, key, &process->field))                                                                          \
      SET_VALID(gpuinfo_process_##field##_valid, process->valid);                                                      \
  } while (0)

// The "<name>_clock" keys other than those of the graphics and memory clocks
// are the vendor specific clock domains. Whether a domain is a secondary one
// is not part of the snapshot: they are all read as primary.
static void read_extra_clocks(const cJSON *object, struct gpuinfo_dynamic_info *dynamic_info) {
  static const char suffix[] = "_clock";
  const size_t suffix_length = sizeof(suffix) - 1;
  const cJSON *item;
  cJSON_ArrayForEach(item, object) {
    const char *key = item->string;
    size_t key_length = key ? strlen(key) : 0;
    if (key_length <= suffix_length || strcmp(key + key_length - suffix_length, suffix) != 0 ||
        strcmp(key, "gpu_clock") == 0 || strcmp(key, "mem_clock") == 0)
      continue;
    size_t name_length = key_length - suffix_length;
    unsigned long long speed;
    if (name_length >= EXTRA_CLOCK_NAME_LEN || dynamic_info->extra_clock_count >= MAX_EXTRA_CLOCK_DOMAINS ||
        !read_scaled(item, 1e6, UINT_MAX, &speed))
      continue;
    struct gpuinfo_extra_clock *clock = &dynamic_info->extra_clocks[dynamic_info->extra_clock_count++];
    memcpy(clock->name, key, name_length);
    clock->name[name_length] = '\0';
    replace_control_characters(clock->name);
    clock->speed = (unsigned)speed;
    clock->secondary = false;
    SET_VALID(gpuinfo_extra_clocks_valid, dynamic_info->valid);
  }
}

// The names of the clock domains that are only shown on request
static void read_secondary_clocks(const cJSON *object, struct gpuinfo_dynamic_info *dynamic_info) {
  const cJSON *names = member(object, "secondary_clocks");
  if (!cJSON_IsArray(names))
    return;
  const cJSON *name;
  cJSON_ArrayForEach(name, names) {
    if (!cJSON_IsString(name) || strlen(name->valuestring) >= EXTRA_CLOCK_NAME_LEN)
      continue;
    // Compared to the names of the domains, which had their control characters replaced
    char replaced[EXTRA_CLOCK_NAME_LEN];
    snprintf(replaced, sizeof(replaced), "%s", name->valuestring);
    replace_control_characters(replaced);
    for (unsigned i = 0; i < dynamic_info->extra_clock_count; ++i)
      if (strcmp(dynamic_info->extra_clocks[i].name, replaced) == 0)
        dynamic_info->extra_clocks[i].secondary = true;
  }
}

static void read_processing_unit(const cJSON *object, enum gpu_processing_unit *unit) {
  const cJSON *item = member(object, "processing_unit");
  if (!cJSON_IsString(item))
    return;
  for (enum gpu_processing_unit i = gpu_processing_unit_gpu; i < gpu_processing_unit_count; ++i)
    if (strcmp(item->valuestring, processing_unit_name(i)) == 0)
      *unit = i;
}

// The metrics the charts of the device show by default, the known ones once.
// A list without a known metric, as from a newer nvtop, leaves those of nvtop,
// but an empty one chooses no chart.
static void read_default_plots(const cJSON *object, struct gpuinfo_imported *imported) {
  const cJSON *names = member(object, "default_charts");
  if (!cJSON_IsArray(names))
    return;
  unsigned count = 0;
  const cJSON *name;
  cJSON_ArrayForEach(name, names) {
    if (!cJSON_IsString(name))
      continue;
    enum plot_information plot = plot_gpu_rate;
    while (plot < plot_information_count && strcmp(name->valuestring, plot_information_name(plot)) != 0)
      ++plot;
    bool seen = plot == plot_information_count;
    for (unsigned i = 0; !seen && i < count; ++i)
      seen = imported->default_plots[i] == plot;
    if (!seen)
      imported->default_plots[count++] = plot;
  }
  imported->default_plots_count = count;
  imported->has_default_plots = count > 0 || cJSON_GetArraySize(names) == 0;
}

static void read_sriov_function(const cJSON *object, bool encode_decode_shared, struct gpu_sriov_function *function) {
  read_string(object, "pci", function->pdev, sizeof(function->pdev));
  read_string(object, "driver", function->driver, sizeof(function->driver));
  function->gpu_util_valid = read_percent(object, "gpu_util", &function->gpu_util_rate);
  if (encode_decode_shared) {
    function->decoder_valid = read_percent(object, "encode_decode", &function->decoder_rate);
  } else {
    function->encoder_valid = read_percent(object, "encode", &function->encoder_rate);
    function->decoder_valid = read_percent(object, "decode", &function->decoder_rate);
  }
  function->total_memory_valid = read_bytes(object, "mem_total", &function->total_memory);
  // The used memory is only written along with the total
  function->memory_valid = function->total_memory_valid && read_bytes(object, "mem_used", &function->used_memory);
}

// Returns false for a process without a PID, which is no process to show
static bool read_process(const cJSON *object, const struct gpu_info *device, struct gpu_process *process) {
  unsigned long long pid;
  if (!read_scaled(member(object, "pid"), 1., INT_MAX, &pid))
    return false;
  process->pid = (pid_t)pid;
  process->type = gpu_process_unknown;
  unsigned function;
  if (read_number(object, "sriov_function", &function) && function < device->sriov_function_count)
    process->sriov_function = function;

  process->cmdline = read_string_copy(object, "cmdline");
  if (process->cmdline)
    SET_VALID(gpuinfo_process_cmdline_valid, process->valid);
  process->user_name = read_string_copy(object, "user");
  if (process->user_name)
    SET_VALID(gpuinfo_process_user_name_valid, process->valid);

  const cJSON *kind = member(object, "kind");
  if (cJSON_IsString(kind)) {
    // Its works joined by " & ", in this order, or idle
    static const char *works[gpu_process_all_work + 1] = {
        NULL,    "graphic",         "compute",         "graphic & compute",
        "video", "graphic & video", "compute & video", "graphic & compute & video"};
    for (unsigned work = 1; work <= gpu_process_all_work; ++work)
      if (strcmp(kind->valuestring, works[work]) == 0)
        process->type = (enum gpu_process_type)work;
    if (strcmp(kind->valuestring, "idle") == 0)
      process->type = gpu_process_idle;
  }

  READ_PROCESS(read_percent, "gpu_usage", gpu_usage);
  READ_PROCESS(read_bytes, "gpu_mem_bytes_alloc", gpu_memory_usage);
  READ_PROCESS(read_percent, "gpu_mem_usage", gpu_memory_percentage);
  READ_PROCESS(read_number, "cpu_usage", cpu_usage);
  READ_PROCESS(read_milliseconds, "cpu_time_ms", cpu_time);
  READ_PROCESS(read_host_memory, "host_mem_bytes", cpu_memory_res);
  READ_PROCESS(read_milliseconds, "elapsed_ms", elapsed_time);
  if (device->static_info.encode_decode_shared) {
    READ_PROCESS(read_percent, "encode_decode", decode_usage);
  } else {
    READ_PROCESS(read_percent, "encode", encode_usage);
    READ_PROCESS(read_percent, "decode", decode_usage);
  }
  return true;
}

// The entries of an array kept within a limit
static unsigned bounded_array_size(const cJSON *array, unsigned limit) {
  int size = cJSON_IsArray(array) ? cJSON_GetArraySize(array) : 0;
  if (size <= 0)
    return 0;
  return (unsigned)size < limit ? (unsigned)size : limit;
}

// Returns false when out of memory. What is past the limits is counted in
// snapshot.
static bool read_device(const cJSON *object, struct gpu_info *device, struct snapshot *snapshot) {
  struct gpuinfo_static_info *static_info = &device->static_info;
  struct gpuinfo_dynamic_info *dynamic_info = &device->dynamic_info;
  struct gpuinfo_imported *imported = calloc(1, sizeof(*imported));
  if (!imported)
    return false;
  device->imported = imported;
  read_string(object, "vendor", imported->vendor_name, sizeof(imported->vendor_name));
  read_processing_unit(object, &imported->processing_unit);
  read_default_plots(object, imported);

  if (read_string(object, "device_name", static_info->device_name, sizeof(static_info->device_name)))
    SET_VALID(gpuinfo_device_name_valid, static_info->valid);
  if (read_string(object, "device_architecture", static_info->device_architecture,
                  sizeof(static_info->device_architecture)))
    SET_VALID(gpuinfo_device_architecture_valid, static_info->valid);
  if (read_string(object, "memory_type", static_info->memory_type, sizeof(static_info->memory_type)))
    SET_VALID(gpuinfo_memory_type_valid, static_info->valid);
  read_string(object, "pci", device->pdev, sizeof(device->pdev));
  static_info->integrated_graphics = read_bool(object, "integrated_graphics");
  static_info->encode_decode_shared = read_bool(object, "encode_decode_shared");
  static_info->memory_shared_with_host = read_bool(object, "memory_shared_with_host");
  static_info->mem_temp_sensor = read_bool(object, "mem_temp_sensor");
  static_info->ecc_supported = read_bool(object, "ecc_supported");
  READ_STATIC(read_number, "max_pcie_gen", max_pcie_gen);
  READ_STATIC(read_number, "max_pcie_link_width", max_pcie_link_width);
  READ_STATIC(read_number, "n_shared_cores", n_shared_cores);
  READ_STATIC(read_number, "l2cache_size", l2cache_size);
  READ_STATIC(read_number, "n_exec_engines", n_exec_engines);
  READ_STATIC(read_temperature, "temp_slowdown_threshold", temperature_slowdown_threshold);
  READ_STATIC(read_temperature, "temp_hotspot_slowdown_threshold", temperature_hotspot_slowdown_threshold);
  READ_STATIC(read_temperature, "temp_shutdown_threshold", temperature_shutdown_threshold);
  READ_STATIC(read_temperature, "temp_mem_max_threshold", temperature_mem_max_threshold);
  static_info->c2c_attachment = read_bool(object, "c2c_attachment");
  READ_STATIC(read_number, "c2c_link_count", c2c_link_count);
  // Only written for the devices supporting NVLink
  READ_STATIC(read_number, "nvlink_link_count", nvlink_link_count);
  READ_STATIC(read_number, "nvlink_version", nvlink_version);
#if defined(__APPLE__)
  if (read_string(object, "apple_slot", static_info->apple_slot, sizeof(static_info->apple_slot)))
    SET_VALID(gpuinfo_apple_slot_valid, static_info->valid);
  READ_STATIC(read_number, "mpx_die_index", mpx_die_index);
#endif
  // Any other value, null included, leaves the encode and decode meters
  const cJSON *auxiliary = member(object, "auxiliary_utilization");
  if (cJSON_IsString(auxiliary) && strcmp(auxiliary->valuestring, "hvx_hmx") == 0)
    static_info->auxiliary_utilization = gpuinfo_auxiliary_utilization_hvx_hmx;

  READ_DYNAMIC(read_mhz, "gpu_clock", gpu_clock_speed);
  READ_DYNAMIC(read_mhz, "gpu_clock_max", gpu_clock_speed_max);
  READ_DYNAMIC(read_mhz, "mem_clock", mem_clock_speed);
  READ_DYNAMIC(read_mhz, "mem_clock_max", mem_clock_speed_max);
  read_extra_clocks(object, dynamic_info);
  read_secondary_clocks(object, dynamic_info);
  READ_DYNAMIC(read_temperature, "temp", gpu_temp);
  READ_DYNAMIC(read_temperature, "hotspot_temp", gpu_hotspot_temp);
  READ_DYNAMIC(read_temperature, "mem_temp", mem_temp);
  // Integrated devices without a fan of their own have neither, and show the
  // system fan from integrated_graphics
  READ_DYNAMIC(read_percent, "fan_speed", fan_speed);
  READ_DYNAMIC(read_number, "fan_rpm", fan_rpm);
  READ_DYNAMIC(read_number, "power_draw", power_draw);
  READ_DYNAMIC(read_number, "power_draw_max", power_draw_max);
  if (read_bool(object, "suspended"))
    device->runtime_state = gpu_runtime_state_suspended;
  else if (read_bool(object, "suspending"))
    device->runtime_state = gpu_runtime_state_suspending;

  READ_DYNAMIC(read_percent, "gpu_util", gpu_util_rate);
  READ_DYNAMIC(read_percent, "gpu_util_busiest_engine", gpu_util_busiest_engine_rate);
  READ_DYNAMIC(read_percent, "hvx", hvx_util_rate);
  READ_DYNAMIC(read_percent, "hmx", hmx_util_rate);
  // A shared encode/decode meter reads the decoder values
  READ_DYNAMIC(read_percent, "encode_decode", decoder_rate);
  READ_DYNAMIC(read_percent, "encode_decode_busiest_engine", decoder_busiest_engine_rate);
  READ_DYNAMIC(read_percent, "encode", encoder_rate);
  READ_DYNAMIC(read_percent, "encode_busiest_engine", encoder_busiest_engine_rate);
  READ_DYNAMIC(read_percent, "decode", decoder_rate);
  READ_DYNAMIC(read_percent, "decode_busiest_engine", decoder_busiest_engine_rate);
  READ_DYNAMIC(read_percent, "mem_util", mem_util_rate);
  READ_DYNAMIC(read_bytes, "mem_total", total_memory);
  READ_DYNAMIC(read_bytes, "mem_used", used_memory);
  READ_DYNAMIC(read_bytes, "mem_free", free_memory);
  READ_DYNAMIC(read_bytes, "mem_reserved", reserved_memory);
  const cJSON *regions = member(object, "mem_reserved_regions");
  unsigned region_count = bounded_array_size(regions, MAX_RESERVED_MEMORY_REGIONS);
  for (unsigned index = 0; index < region_count; ++index) {
    const cJSON *entry = cJSON_GetArrayItem(regions, index);
    struct gpuinfo_reserved_memory_region *region =
        &static_info->reserved_memory_regions[static_info->reserved_memory_region_count];
    if (read_number(entry, "id", &region->id) && read_string(entry, "name", region->name, sizeof(region->name)) &&
        read_bytes(entry, "size", &region->size))
      ++static_info->reserved_memory_region_count;
  }
  READ_DYNAMIC(read_bytes, "system_total_memory", system_total_memory);
  READ_DYNAMIC(read_bytes, "system_free_memory", system_free_memory);
  READ_DYNAMIC(read_number, "pcie_link_gen", pcie_link_gen);
  READ_DYNAMIC(read_number, "pcie_link_width", pcie_link_width);
  READ_DYNAMIC(read_kib_per_second, "pcie_rx", pcie_rx);
  READ_DYNAMIC(read_kib_per_second, "pcie_tx", pcie_tx);
  READ_DYNAMIC(read_kib_per_second, "pcie_throughput", pcie_throughput);
  READ_DYNAMIC(read_percent, "effective_load_rate", effective_load_rate);
  READ_DYNAMIC(read_bytes, "ecc_corrected", ecc_corrected);
  READ_DYNAMIC(read_bytes, "ecc_uncorrected", ecc_uncorrected);
  READ_DYNAMIC(read_kib_per_second_long, "nvlink_rx", nvlink_rx);
  READ_DYNAMIC(read_kib_per_second_long, "nvlink_tx", nvlink_tx);
  READ_DYNAMIC(read_bytes, "nvlink_flit_errors", nvlink_flit_errors);
  READ_DYNAMIC(read_bytes, "nvlink_crc_errors", nvlink_crc_errors);
  READ_DYNAMIC(read_bytes, "nvlink_ecc_errors", nvlink_ecc_errors);

  const cJSON *functions = member(object, "sriov_functions");
  unsigned function_count = bounded_array_size(functions, SNAPSHOT_MAX_SRIOV_FUNCTIONS);
  if (function_count > 0) {
    device->sriov_functions = calloc(function_count, sizeof(*device->sriov_functions));
    if (!device->sriov_functions)
      return false;
    unsigned dropped = 0;
    const cJSON *function;
    cJSON_ArrayForEach(function, functions) {
      if (!cJSON_IsObject(function))
        continue;
      if (device->sriov_function_count == function_count) {
        dropped++;
        continue;
      }
      read_sriov_function(function, static_info->encode_decode_shared,
                          &device->sriov_functions[device->sriov_function_count++]);
    }
    if (dropped > snapshot->dropped_functions)
      snapshot->dropped_functions = dropped;
  }

  // Written without the process list by nvtop -P
  const cJSON *processes = member(object, "processes");
  if (cJSON_IsArray(processes)) {
    device->processes_query_succeeded = true;
    unsigned process_count = bounded_array_size(processes, SNAPSHOT_MAX_PROCESSES);
    if (process_count > 0) {
      device->processes = calloc(process_count, sizeof(*device->processes));
      if (!device->processes)
        return false;
      device->processes_array_size = process_count;
      unsigned dropped = 0;
      const cJSON *process;
      cJSON_ArrayForEach(process, processes) {
        if (!cJSON_IsObject(process))
          continue;
        if (device->processes_count == process_count) {
          dropped++;
          continue;
        }
        struct gpu_process *entry = &device->processes[device->processes_count];
        if (read_process(process, device, entry)) {
          device->processes_count++;
        } else {
          free(entry->cmdline);
          free(entry->user_name);
          memset(entry, 0, sizeof(*entry));
        }
      }
      if (dropped > snapshot->dropped_processes)
        snapshot->dropped_processes = dropped;
    }
  }
  return true;
}

bool snapshot_parse(const char *document, size_t length, struct snapshot *snapshot, const char **error) {
  *snapshot = (struct snapshot){0};
  // The whole update, which the RS around it delimit, must hold one value:
  // cJSON allows any control character before it and between its tokens,
  // only JSON whitespace may follow it
  const char *end;
  cJSON *root = cJSON_ParseWithLengthOpts(document, length, &end, false);
  if (!root || !blank(end, (size_t)(document + length - end))) {
    cJSON_Delete(root);
    *error = "the update is not one valid JSON text";
    return false;
  }
  bool success = false;
  if (!cJSON_IsObject(root) || !read_number(root, "nvtop_snapshot_format_version", &snapshot->format_version)) {
    *error = "the update is not a snapshot object with its nvtop_snapshot_format_version";
    goto done;
  }
  // Below 2^53 milliseconds, some 285 000 years, a double holds them exactly
  const unsigned long long longest_time = (1ull << 53) - 1;
  snapshot->has_time = read_scaled(member(root, "time"), 1., longest_time, &snapshot->time);
  snapshot->has_unix_time = read_scaled(member(root, "unix_time"), 1., longest_time, &snapshot->unix_time);
  snapshot->has_update_interval = read_number(root, "update_interval", &snapshot->update_interval) &&
                                  snapshot->update_interval >= SNAPSHOT_MIN_UPDATE_INTERVAL &&
                                  snapshot->update_interval <= SNAPSHOT_MAX_UPDATE_INTERVAL;
  read_string(root, "host", snapshot->host, sizeof(snapshot->host));
  const cJSON *devices = member(root, "devices");
  if (!cJSON_IsArray(devices)) {
    *error = "the update has no list of devices";
    goto done;
  }
  unsigned count = bounded_array_size(devices, SNAPSHOT_MAX_DEVICES);
  if (count > 0) {
    snapshot->devices = calloc(count, sizeof(*snapshot->devices));
    if (!snapshot->devices) {
      *error = "out of memory";
      goto done;
    }
  }
  const cJSON *object;
  cJSON_ArrayForEach(object, devices) {
    if (!cJSON_IsObject(object)) {
      *error = "a device of the update is not an object";
      goto done;
    }
    if (snapshot->device_count == count) {
      snapshot->dropped_devices++;
      continue;
    }
    // Counted first, so that snapshot_free releases what a failed read allocated
    struct gpu_info *device = &snapshot->devices[snapshot->device_count++];
    if (!read_device(object, device, snapshot)) {
      *error = "out of memory";
      goto done;
    }
  }
  success = true;
done:
  cJSON_Delete(root);
  if (!success)
    snapshot_free(snapshot);
  return success;
}

void snapshot_clear_device(struct gpu_info *device) {
  // The whole array: the interface empties the process list of the devices it
  // stops monitoring by setting processes_count to 0. The entries past the
  // processes read are zeroed.
  for (unsigned i = 0; i < device->processes_array_size; ++i) {
    free(device->processes[i].cmdline);
    free(device->processes[i].user_name);
  }
  free(device->processes);
  free(device->sriov_functions);
  free(device->imported);
  device->imported = NULL;
  device->processes = NULL;
  device->processes_count = 0;
  device->processes_array_size = 0;
  device->sriov_functions = NULL;
  device->sriov_function_count = 0;
}

void snapshot_free(struct snapshot *snapshot) {
  for (unsigned i = 0; i < snapshot->device_count; ++i)
    snapshot_clear_device(&snapshot->devices[i]);
  free(snapshot->devices);
  *snapshot = (struct snapshot){0};
}

void snapshot_move_device(struct gpu_info *destination, struct gpu_info *source) {
  snapshot_clear_device(destination);
  struct list_head list = destination->list;
  struct gpu_vendor *vendor = destination->vendor;
  *destination = *source;
  destination->list = list;
  destination->vendor = vendor;
  source->processes = NULL;
  source->processes_count = 0;
  source->processes_array_size = 0;
  source->sriov_functions = NULL;
  source->sriov_function_count = 0;
  source->imported = NULL;
}
