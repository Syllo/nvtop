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

#include "nvtop/json/snapshot_writer.h"
#include "nvtop/common.h"
#include "nvtop/process_filter.h"

#include <math.h>
#include <stdio.h>
#include <string.h>
#include <time.h>

// The kind of processing unit of a device, also for one read back from a snapshot
static enum gpu_processing_unit snapshot_processing_unit(const struct gpu_info *device) {
  if (device->imported)
    return device->imported->processing_unit;
  return device->vendor ? device->vendor->processing_unit : gpu_processing_unit_gpu;
}

// The extracted temperatures are in degrees Celsius, the snapshot has them in
// millikelvin
static unsigned long long snapshot_millikelvin(unsigned int celsius) { return celsius * 1000ull + 273150; }

// The clocks are extracted in MHz, the snapshot has them in Hz
static unsigned long long snapshot_hertz(unsigned int megahertz) { return megahertz * 1000000ull; }

// The throughputs are extracted in KiB/s, the snapshot has them in bytes per second
static unsigned long long snapshot_bytes_per_second(unsigned long long kibibytes_per_second) {
  return kibibytes_per_second * 1024;
}

static unsigned long long snapshot_process_time_milliseconds(double seconds) {
  if (!(seconds > 0.) || !isfinite(seconds))
    return 0;
  if (seconds > NVTOP_PROCESS_TIME_MAX_SECONDS)
    seconds = NVTOP_PROCESS_TIME_MAX_SECONDS;
  return (unsigned long long)(seconds * 1000. + 0.5);
}

/*
 * Number of bytes of the well formed UTF-8 sequence at the start of string, or
 * 0 when the bytes there are not one.
 *
 * The bytes are decoded the way RFC 3629 describes them, and the result is then
 * checked to be a Unicode scalar value: an overlong encoding (the same
 * character written with more bytes than needed), a UTF-16 surrogate half or a
 * value above U+10FFFF is rejected. JSON requires well formed UTF-8 and strict
 * readers (CPython, Go, JavaScript) reject those, so being strict here is what
 * keeps the snapshot parseable.
 */
static size_t utf8_sequence_length(const unsigned char *string) {
  const unsigned char first = string[0];

  if (first < 0x80)
    return 1; // ASCII

  // The number of leading one bits gives the length, and with it the smallest
  // character that length may encode: 2 bytes start at U+0080 (0x80), 3 bytes
  // at U+0800, 4 bytes at U+10000. Anything below that would be overlong.
  size_t length;
  unsigned int smallest;
  if ((first & 0xE0) == 0xC0) {
    length = 2; // 110xxxxx
    smallest = 0x80;
  } else if ((first & 0xF0) == 0xE0) {
    length = 3; // 1110xxxx
    smallest = 0x800;
  } else if ((first & 0xF8) == 0xF0) {
    length = 4; // 11110xxx
    smallest = 0x10000;
  } else {
    // 0xxxxxxx and 10xxxxxx are handled above, the remaining lead bytes
    // (0xF8 to 0xFF, 11111xxx) do not occur in UTF-8
    return 0;
  }

  // Gather the six payload bits carried by each continuation byte, the lead
  // byte contributing the 7, 5, 4 or 3 bits that are left after its prefix
  unsigned int codepoint = first & (0x7F >> length);
  for (size_t i = 1; i < length; ++i) {
    const unsigned char continuation = string[i];
    if ((continuation & 0xC0) != 0x80)
      return 0; // Not a 10xxxxxx byte, or the end of the string
    codepoint = (codepoint << 6) | (continuation & 0x3F);
  }

  if (codepoint < smallest)
    return 0; // Overlong encoding
  if (codepoint > 0x10FFFF)
    return 0; // Outside the Unicode codespace
  if (codepoint >= 0xD800 && codepoint <= 0xDFFF)
    return 0; // UTF-16 surrogate half, not a character
  return length;
}

/*
 * A process command line comes from /proc and can contain any byte. JSON
 * strings can contain neither raw control characters nor invalid UTF-8:
 * escape the former and replace the bytes that are not part of a valid
 * sequence, so the document stays parseable by strict readers.
 */
static void print_json_string(FILE *output, const char *string) {
  const unsigned char *cursor = (const unsigned char *)string;
  fputc('"', output);
  while (*cursor) {
    switch (*cursor) {
    case '"':
      fputs("\\\"", output);
      ++cursor;
      continue;
    case '\\':
      fputs("\\\\", output);
      ++cursor;
      continue;
    case '\b':
      fputs("\\b", output);
      ++cursor;
      continue;
    case '\f':
      fputs("\\f", output);
      ++cursor;
      continue;
    case '\n':
      fputs("\\n", output);
      ++cursor;
      continue;
    case '\r':
      fputs("\\r", output);
      ++cursor;
      continue;
    case '\t':
      fputs("\\t", output);
      ++cursor;
      continue;
    default:
      break;
    }
    if (*cursor < 0x20 || *cursor == 0x7F) {
      fprintf(output, "\\u%04x", *cursor);
      ++cursor;
      continue;
    }
    size_t length = utf8_sequence_length(cursor);
    if (length == 0) {
      fputs("\\ufffd", output);
      ++cursor;
      continue;
    }
    fwrite(cursor, 1, length, output);
    cursor += length;
  }
  fputc('"', output);
}

/*
 * The fields of a JSON object being written. A field is written only when it
 * has a value: a key in the snapshot always has one, and a value the device
 * does not report is left out.
 */
struct json_fields {
  FILE *output;
  const char *indent; // Before each field of an object written one field per line, NULL for a single line
  bool first;
};

static void json_open(struct json_fields *fields, FILE *output, const char *indent) {
  *fields = (struct json_fields){.output = output, .indent = indent, .first = true};
  fputc('{', output);
}

// Starts the field of key, its value to be written next
static void json_key(struct json_fields *fields, const char *key) {
  if (fields->indent)
    fprintf(fields->output, "%s\n%s", fields->first ? "" : ",", fields->indent);
  else if (!fields->first)
    fputs(", ", fields->output);
  fields->first = false;
  print_json_string(fields->output, key);
  fputs(": ", fields->output);
}

// Ends the object, the closing brace of an object written one field per line
// after closing_indent
static void json_close(struct json_fields *fields, const char *closing_indent) {
  if (fields->indent && !fields->first)
    fprintf(fields->output, "\n%s", closing_indent);
  fputc('}', fields->output);
}

static void json_number(struct json_fields *fields, const char *key, bool valid, unsigned long long value) {
  if (!valid)
    return;
  json_key(fields, key);
  fprintf(fields->output, "%llu", value);
}

// A string, left out when NULL
static void json_string(struct json_fields *fields, const char *key, const char *value) {
  if (!value)
    return;
  json_key(fields, key);
  print_json_string(fields->output, value);
}

static void json_bool(struct json_fields *fields, const char *key, bool value) {
  json_key(fields, key);
  fputs(value ? "true" : "false", fields->output);
}

#define STATIC_NUMBER(fields, key, field, value)                                                                       \
  json_number(fields, key, GPUINFO_STATIC_FIELD_VALID(&device->static_info, field), value)
#define DYNAMIC_NUMBER(fields, key, field, value)                                                                      \
  json_number(fields, key, GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, field), value)

// The kind of a process: its works joined by " & ", or idle. None when unknown.
static const char *process_kind_name(enum gpu_process_type type) {
  static const char *works[gpu_process_all_work + 1] = {
      NULL,    "graphic",         "compute",         "graphic & compute",
      "video", "graphic & video", "compute & video", "graphic & compute & video"};
  if (type == gpu_process_idle)
    return "idle";
  return works[gpu_process_type_work(type)];
}

static void print_sriov_functions(FILE *output, const struct gpu_info *device) {
  for (unsigned fn = 0; fn < device->sriov_function_count; ++fn) {
    const struct gpu_sriov_function *function = &device->sriov_functions[fn];
    struct json_fields fields;
    fputs("\n     ", output);
    json_open(&fields, output, NULL);
    json_number(&fields, "function", true, fn);
    json_string(&fields, "kind", fn ? "vf" : "pf");
    json_string(&fields, "pci", function->pdev[0] ? function->pdev : NULL);
    json_string(&fields, "driver", function->driver[0] ? function->driver : NULL);
    json_number(&fields, "gpu_util", function->gpu_util_valid, function->gpu_util_rate);
    if (device->static_info.encode_decode_shared) {
      json_number(&fields, "encode_decode", function->decoder_valid, function->decoder_rate);
    } else {
      json_number(&fields, "encode", function->encoder_valid, function->encoder_rate);
      json_number(&fields, "decode", function->decoder_valid, function->decoder_rate);
    }
    json_number(&fields, "mem_total", function->total_memory_valid, function->total_memory);
    json_number(&fields, "mem_used", function->memory_valid, function->used_memory);
    json_close(&fields, "");
    if (fn + 1 < device->sriov_function_count)
      fputc(',', output);
  }
  fputs("\n   ]", output);
}

static void print_reserved_memory_regions(struct json_fields *device_fields, const struct gpuinfo_static_info *info) {
  if (!info->reserved_memory_region_count)
    return;
  FILE *output = device_fields->output;
  json_key(device_fields, "mem_reserved_regions");
  fputc('[', output);
  for (unsigned index = 0; index < info->reserved_memory_region_count; ++index) {
    const struct gpuinfo_reserved_memory_region *region = &info->reserved_memory_regions[index];
    struct json_fields fields;
    if (index)
      fputs(", ", output);
    json_open(&fields, output, NULL);
    json_number(&fields, "id", true, region->id);
    json_string(&fields, "name", region->name);
    json_number(&fields, "size", true, region->size);
    json_close(&fields, "");
  }
  fputc(']', output);
}

static void print_process(FILE *output, const struct gpu_info *device, const struct gpu_process *proc) {
  struct json_fields fields;
  fputs("     ", output);
  json_open(&fields, output, "       ");
  json_number(&fields, "pid", true, (unsigned long long)proc->pid);
  // The SR-IOV function of the process, only on a PF with VFs
  json_number(&fields, "sriov_function", device->sriov_function_count > 0, proc->sriov_function);
  if (GPUINFO_PROCESS_FIELD_VALID(proc, cmdline))
    json_string(&fields, "cmdline", proc->cmdline);
  json_string(&fields, "kind", process_kind_name(proc->type));
  if (GPUINFO_PROCESS_FIELD_VALID(proc, user_name))
    json_string(&fields, "user", proc->user_name);
  json_number(&fields, "gpu_usage", GPUINFO_PROCESS_FIELD_VALID(proc, gpu_usage), proc->gpu_usage);
  json_number(&fields, "gpu_mem_bytes_alloc", GPUINFO_PROCESS_FIELD_VALID(proc, gpu_memory_usage),
              proc->gpu_memory_usage);
  json_number(&fields, "gpu_mem_usage", GPUINFO_PROCESS_FIELD_VALID(proc, gpu_memory_percentage),
              proc->gpu_memory_percentage);
  // CPU usage, above 100% when using several cores, and resident host memory
  json_number(&fields, "cpu_usage", GPUINFO_PROCESS_FIELD_VALID(proc, cpu_usage), proc->cpu_usage);
  json_number(&fields, "cpu_time_ms", GPUINFO_PROCESS_FIELD_VALID(proc, cpu_time),
              snapshot_process_time_milliseconds(proc->cpu_time));
  json_number(&fields, "host_mem_bytes", GPUINFO_PROCESS_FIELD_VALID(proc, cpu_memory_res), proc->cpu_memory_res);
  // Time since the process started, as of this snapshot
  json_number(&fields, "elapsed_ms", GPUINFO_PROCESS_FIELD_VALID(proc, elapsed_time),
              snapshot_process_time_milliseconds(proc->elapsed_time));
  if (device->static_info.encode_decode_shared) {
    json_number(&fields, "encode_decode", GPUINFO_PROCESS_FIELD_VALID(proc, decode_usage), proc->decode_usage);
  } else {
    json_number(&fields, "encode", GPUINFO_PROCESS_FIELD_VALID(proc, encode_usage), proc->encode_usage);
    json_number(&fields, "decode", GPUINFO_PROCESS_FIELD_VALID(proc, decode_usage), proc->decode_usage);
  }
  json_close(&fields, "     ");
}

static void print_device(FILE *output, struct gpu_info *device, bool hide_processes_option,
                         const nvtop_interface_option *process_filter_options) {
  const struct gpuinfo_static_info *static_info = &device->static_info;
  const struct gpuinfo_dynamic_info *dynamic_info = &device->dynamic_info;
  struct json_fields fields;
  fputs("  ", output);
  json_open(&fields, output, "   ");

  if (GPUINFO_STATIC_FIELD_VALID(static_info, device_name))
    json_string(&fields, "device_name", static_info->device_name);
  if (GPUINFO_STATIC_FIELD_VALID(static_info, device_architecture))
    json_string(&fields, "device_architecture", static_info->device_architecture);
  // The vendor, as the backend calls it, and the kind of processing unit of its devices
  json_string(&fields, "vendor", gpuinfo_vendor_name(device));
  json_string(&fields, "processing_unit", processing_unit_name(snapshot_processing_unit(device)));
  // The metrics its charts show by default, only when they are not those of nvtop
  unsigned default_plots_count;
  const enum plot_information *default_plots = gpuinfo_default_plots(device, &default_plots_count);
  if (default_plots) {
    json_key(&fields, "default_charts");
    fputc('[', output);
    bool first_plot = true;
    for (unsigned i = 0; i < default_plots_count; ++i) {
      if (default_plots[i] >= plot_information_count)
        continue;
      if (!first_plot)
        fputs(", ", output);
      print_json_string(output, plot_information_name(default_plots[i]));
      first_plot = false;
    }
    fputc(']', output);
  }
  if (GPUINFO_STATIC_FIELD_VALID(static_info, memory_type))
    json_string(&fields, "memory_type", static_info->memory_type);
  // PCI address, unset for devices that are not on a PCI bus
  json_string(&fields, "pci", device->pdev[0] ? device->pdev : NULL);
  // The SR-IOV functions of a PF with VFs, only on such devices. Function 0 is
  // the PF's own work, function N is VF N.
  if (device->sriov_function_count) {
    json_key(&fields, "sriov_functions");
    fputc('[', output);
    print_sriov_functions(output, device);
  }

  json_bool(&fields, "integrated_graphics", static_info->integrated_graphics);
  json_bool(&fields, "encode_decode_shared", static_info->encode_decode_shared);
  json_bool(&fields, "memory_shared_with_host", static_info->memory_shared_with_host);
  json_bool(&fields, "mem_temp_sensor", static_info->mem_temp_sensor);
  // The meters of the two auxiliary engine classes, as the backend chose them
  json_string(&fields, "auxiliary_utilization",
              static_info->auxiliary_utilization == gpuinfo_auxiliary_utilization_hvx_hmx ? "hvx_hmx"
                                                                                          : "encode_decode");
  STATIC_NUMBER(&fields, "max_pcie_gen", max_pcie_gen, static_info->max_pcie_gen);
  STATIC_NUMBER(&fields, "max_pcie_link_width", max_pcie_link_width, static_info->max_pcie_link_width);
  STATIC_NUMBER(&fields, "n_shared_cores", n_shared_cores, static_info->n_shared_cores);
  STATIC_NUMBER(&fields, "l2cache_size", l2cache_size, static_info->l2cache_size);
  STATIC_NUMBER(&fields, "n_exec_engines", n_exec_engines, static_info->n_exec_engines);

  DYNAMIC_NUMBER(&fields, "gpu_clock", gpu_clock_speed, snapshot_hertz(dynamic_info->gpu_clock_speed));
  DYNAMIC_NUMBER(&fields, "gpu_clock_max", gpu_clock_speed_max, snapshot_hertz(dynamic_info->gpu_clock_speed_max));
  DYNAMIC_NUMBER(&fields, "mem_clock", mem_clock_speed, snapshot_hertz(dynamic_info->mem_clock_speed));
  DYNAMIC_NUMBER(&fields, "mem_clock_max", mem_clock_speed_max, snapshot_hertz(dynamic_info->mem_clock_speed_max));
  // Vendor specific clock domains, keyed by the name the vendor gives them
  unsigned extra_clock_count =
      GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, extra_clocks) ? dynamic_info->extra_clock_count : 0;
  for (unsigned i = 0; i < extra_clock_count; ++i) {
    const struct gpuinfo_extra_clock *clock = &dynamic_info->extra_clocks[i];
    // The name comes from the vendor: the key is escaped like any other string
    char clock_key[EXTRA_CLOCK_NAME_LEN + sizeof("_clock")];
    snprintf(clock_key, sizeof(clock_key), "%s_clock", clock->name);
    json_number(&fields, clock_key, true, snapshot_hertz(clock->speed));
  }
  // The names of the domains only shown on request (-X), only when there are some
  bool first_secondary_clock = true;
  for (unsigned i = 0; i < extra_clock_count; ++i) {
    const struct gpuinfo_extra_clock *clock = &dynamic_info->extra_clocks[i];
    if (!clock->secondary)
      continue;
    if (first_secondary_clock) {
      json_key(&fields, "secondary_clocks");
      fputc('[', output);
    } else {
      fputs(", ", output);
    }
    print_json_string(output, clock->name);
    first_secondary_clock = false;
  }
  if (!first_secondary_clock)
    fputc(']', output);

  DYNAMIC_NUMBER(&fields, "temp", gpu_temp, snapshot_millikelvin(dynamic_info->gpu_temp));
  STATIC_NUMBER(&fields, "temp_slowdown_threshold", temperature_slowdown_threshold,
                snapshot_millikelvin(static_info->temperature_slowdown_threshold));
  // Hotspot (hottest point of the die) temperature and its slowdown threshold
  DYNAMIC_NUMBER(&fields, "hotspot_temp", gpu_hotspot_temp, snapshot_millikelvin(dynamic_info->gpu_hotspot_temp));
  STATIC_NUMBER(&fields, "temp_hotspot_slowdown_threshold", temperature_hotspot_slowdown_threshold,
                snapshot_millikelvin(static_info->temperature_hotspot_slowdown_threshold));
  STATIC_NUMBER(&fields, "temp_shutdown_threshold", temperature_shutdown_threshold,
                snapshot_millikelvin(static_info->temperature_shutdown_threshold));
  // Device memory temperature and its max operating threshold
  DYNAMIC_NUMBER(&fields, "mem_temp", mem_temp, snapshot_millikelvin(dynamic_info->mem_temp));
  STATIC_NUMBER(&fields, "temp_mem_max_threshold", temperature_mem_max_threshold,
                snapshot_millikelvin(static_info->temperature_mem_max_threshold));

  // Fan speed as a percentage, and in RPM on its own or on top of it
  DYNAMIC_NUMBER(&fields, "fan_speed", fan_speed, dynamic_info->fan_speed > 100 ? 100 : dynamic_info->fan_speed);
  DYNAMIC_NUMBER(&fields, "fan_rpm", fan_rpm, dynamic_info->fan_rpm);
  DYNAMIC_NUMBER(&fields, "power_draw", power_draw, dynamic_info->power_draw);
  DYNAMIC_NUMBER(&fields, "power_draw_max", power_draw_max, dynamic_info->power_draw_max);
  // During runtime suspend, the readings that would wake the device up are left out
  json_bool(&fields, "suspended", device->runtime_state == gpu_runtime_state_suspended);
  json_bool(&fields, "suspending", device->runtime_state == gpu_runtime_state_suspending);

  DYNAMIC_NUMBER(&fields, "gpu_util", gpu_util_rate, dynamic_info->gpu_util_rate);
  DYNAMIC_NUMBER(&fields, "gpu_util_busiest_engine", gpu_util_busiest_engine_rate,
                 dynamic_info->gpu_util_busiest_engine_rate);
  // The backend chooses which auxiliary engine classes this device exposes
  if (static_info->auxiliary_utilization == gpuinfo_auxiliary_utilization_hvx_hmx) {
    DYNAMIC_NUMBER(&fields, "hvx", hvx_util_rate, dynamic_info->hvx_util_rate);
    DYNAMIC_NUMBER(&fields, "hmx", hmx_util_rate, dynamic_info->hmx_util_rate);
  } else if (static_info->encode_decode_shared) {
    DYNAMIC_NUMBER(&fields, "encode_decode", decoder_rate, dynamic_info->decoder_rate);
    DYNAMIC_NUMBER(&fields, "encode_decode_busiest_engine", decoder_busiest_engine_rate,
                   dynamic_info->decoder_busiest_engine_rate);
  } else {
    DYNAMIC_NUMBER(&fields, "encode", encoder_rate, dynamic_info->encoder_rate);
    DYNAMIC_NUMBER(&fields, "encode_busiest_engine", encoder_busiest_engine_rate,
                   dynamic_info->encoder_busiest_engine_rate);
    DYNAMIC_NUMBER(&fields, "decode", decoder_rate, dynamic_info->decoder_rate);
    DYNAMIC_NUMBER(&fields, "decode_busiest_engine", decoder_busiest_engine_rate,
                   dynamic_info->decoder_busiest_engine_rate);
  }

  DYNAMIC_NUMBER(&fields, "mem_util", mem_util_rate, dynamic_info->mem_util_rate);
  DYNAMIC_NUMBER(&fields, "mem_total", total_memory, dynamic_info->total_memory);
  DYNAMIC_NUMBER(&fields, "mem_used", used_memory, dynamic_info->used_memory);
  DYNAMIC_NUMBER(&fields, "mem_free", free_memory, dynamic_info->free_memory);
  DYNAMIC_NUMBER(&fields, "mem_reserved", reserved_memory, dynamic_info->reserved_memory);
  print_reserved_memory_regions(&fields, static_info);
#if defined(__APPLE__)
  // Apple chassis metadata. The PCI address is reported through the shared
  // "pci" field above, so only the Apple-specific slot label lives here.
  // For multi-die cards the two dies share the label; mpx_die_index tells
  // them apart (parsed from the GD<nn> ACPI segment).
  if (GPUINFO_STATIC_FIELD_VALID(static_info, apple_slot))
    json_string(&fields, "apple_slot", static_info->apple_slot);
  STATIC_NUMBER(&fields, "mpx_die_index", mpx_die_index, static_info->mpx_die_index);
#endif
  // Keep system RAM counters distinct from GPU allocation accounting.
  DYNAMIC_NUMBER(&fields, "system_total_memory", system_total_memory, dynamic_info->system_total_memory);
  DYNAMIC_NUMBER(&fields, "system_free_memory", system_free_memory, dynamic_info->system_free_memory);

  // PCIe link status and throughput. Both directions together only for the
  // devices that do not report them apart.
  DYNAMIC_NUMBER(&fields, "pcie_link_gen", pcie_link_gen, dynamic_info->pcie_link_gen);
  DYNAMIC_NUMBER(&fields, "pcie_link_width", pcie_link_width, dynamic_info->pcie_link_width);
  DYNAMIC_NUMBER(&fields, "pcie_rx", pcie_rx, snapshot_bytes_per_second(dynamic_info->pcie_rx));
  DYNAMIC_NUMBER(&fields, "pcie_tx", pcie_tx, snapshot_bytes_per_second(dynamic_info->pcie_tx));
  DYNAMIC_NUMBER(&fields, "pcie_throughput", pcie_throughput, snapshot_bytes_per_second(dynamic_info->pcie_throughput));

  // NVLink-C2C attachment, when the device uses one instead of a PCIe link
  json_bool(&fields, "c2c_attachment", static_info->c2c_attachment);
  STATIC_NUMBER(&fields, "c2c_link_count", c2c_link_count, static_info->c2c_link_count);

  // NVLink, only on the devices supporting it. The error counts are those
  // since nvtop started.
  if (GPUINFO_STATIC_FIELD_VALID(static_info, nvlink_link_count)) {
    json_number(&fields, "nvlink_link_count", true, static_info->nvlink_link_count);
    STATIC_NUMBER(&fields, "nvlink_version", nvlink_version, static_info->nvlink_version);
    DYNAMIC_NUMBER(&fields, "nvlink_rx", nvlink_rx, snapshot_bytes_per_second(dynamic_info->nvlink_rx));
    DYNAMIC_NUMBER(&fields, "nvlink_tx", nvlink_tx, snapshot_bytes_per_second(dynamic_info->nvlink_tx));
    DYNAMIC_NUMBER(&fields, "nvlink_flit_errors", nvlink_flit_errors, dynamic_info->nvlink_flit_errors);
    DYNAMIC_NUMBER(&fields, "nvlink_crc_errors", nvlink_crc_errors, dynamic_info->nvlink_crc_errors);
    DYNAMIC_NUMBER(&fields, "nvlink_ecc_errors", nvlink_ecc_errors, dynamic_info->nvlink_ecc_errors);
  }

  DYNAMIC_NUMBER(&fields, "effective_load_rate", effective_load_rate, dynamic_info->effective_load_rate);
  // ECC error counters, and whether the device has them at all
  json_bool(&fields, "ecc_supported", static_info->ecc_supported);
  DYNAMIC_NUMBER(&fields, "ecc_corrected", ecc_corrected, dynamic_info->ecc_corrected);
  DYNAMIC_NUMBER(&fields, "ecc_uncorrected", ecc_uncorrected, dynamic_info->ecc_uncorrected);

  // The processes, left out with -P
  if (!hide_processes_option) {
    json_key(&fields, "processes");
    fputc('[', output);
    bool first_process = true;
    for (unsigned i = 0; i < device->processes_count; ++i) {
      struct gpu_process *proc = &device->processes[i];
      if (!process_matches_options(proc, process_filter_options))
        continue;
      fputs(first_process ? "\n" : ",\n", output);
      first_process = false;
      print_process(output, device, proc);
    }
    fputs(first_process ? "]" : "\n   ]", output);
  }
  json_close(&fields, "  ");
}

static unsigned long long milliseconds_on(clockid_t clock) {
  struct timespec now;
  if (clock_gettime(clock, &now) != 0)
    return 0;
  return (unsigned long long)now.tv_sec * 1000ull + (unsigned long long)now.tv_nsec / 1000000ull;
}

struct snapshot_time snapshot_time_now(unsigned update_interval) {
  return (struct snapshot_time){.time = milliseconds_on(CLOCK_MONOTONIC),
                                .unix_time = milliseconds_on(CLOCK_REALTIME),
                                .update_interval = update_interval};
}

void print_snapshot(FILE *output, const struct snapshot_time *time, const char *host, struct list_head *devices,
                    bool hide_processes_option, const nvtop_interface_option *process_filter_options) {
  struct json_fields fields;
  json_open(&fields, output, " ");
  json_number(&fields, "nvtop_snapshot_format_version", true, NVTOP_SNAPSHOT_FORMAT_VERSION);
  json_number(&fields, "time", time != NULL, time ? time->time : 0);
  json_number(&fields, "unix_time", time != NULL, time ? time->unix_time : 0);
  json_number(&fields, "update_interval", time && time->update_interval, time ? time->update_interval : 0);
  json_string(&fields, "host", host && host[0] ? host : NULL);
  json_key(&fields, "devices");
  fputc('[', output);
  struct gpu_info *device;
  bool first_device = true;
  list_for_each_entry(device, devices, list) {
    fputs(first_device ? "\n" : ",\n", output);
    first_device = false;
    print_device(output, device, hide_processes_option, process_filter_options);
  }
  fputs(first_device ? "]" : "\n ]", output);
  json_close(&fields, "");
  fputc('\n', output);
}

void print_snapshot_record(FILE *output, const struct snapshot_time *time, const char *host, struct list_head *devices,
                           bool hide_processes_option, const nvtop_interface_option *process_filter_options) {
  fputc(NVTOP_SNAPSHOT_RECORD_SEPARATOR, output);
  print_snapshot(output, time, host, devices, hide_processes_option, process_filter_options);
  fputc(NVTOP_SNAPSHOT_RECORD_SEPARATOR, output);
}
