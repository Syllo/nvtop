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

#include <stdio.h>
#include <string.h>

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

// A key and its value followed by a comma, null when not valid
static void print_count_or_null(FILE *output, const char *indent, const char *key, bool valid,
                                unsigned long long value) {
  if (valid)
    fprintf(output, "%s\"%s\": %llu,\n", indent, key, value);
  else
    fprintf(output, "%s\"%s\": null,\n", indent, key);
}

void print_snapshot(FILE *output, struct list_head *devices, bool hide_processes_option,
                    const nvtop_interface_option *process_filter_options) {
  struct gpu_info *device;

  fprintf(output, "{\n \"nvtop_snapshot_format_version\": %d,\n \"devices\": [\n", NVTOP_SNAPSHOT_FORMAT_VERSION);
  list_for_each_entry(device, devices, list) {
    const char *indent_level_two = "  ";
    const char *indent_level_four = "   ";
    const char *indent_level_six = "     ";
    const char *indent_level_eight = "       ";

    const char *device_name_field = "device_name";
    const char *device_architecture_field = "device_architecture";
    const char *gpu_clock_field = "gpu_clock";
    const char *mem_clock_field = "mem_clock";
    const char *temp_field = "temp";
    const char *fan_field = "fan_speed";
    const char *power_field = "power_draw";
    const char *gpu_util_field = "gpu_util";
    const char *mem_util_field = "mem_util";
    const char *mem_total_field = "mem_total";
    const char *mem_used_field = "mem_used";
    const char *mem_free_field = "mem_free";
#if defined(__APPLE__)
    const char *apple_slot_field = "apple_slot";
    const char *mpx_die_index_field = "mpx_die_index";
#endif

    fprintf(output, "%s{\n", indent_level_two);

    // Device Name
    fprintf(output, "%s\"%s\": ", indent_level_four, device_name_field);
    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, device_name)) {
      print_json_string(output, device->static_info.device_name);
      fprintf(output, ",\n");
    } else {
      fprintf(output, "null,\n");
    }

    // Device Architecture
    fprintf(output, "%s\"%s\": ", indent_level_four, device_architecture_field);
    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, device_architecture)) {
      print_json_string(output, device->static_info.device_architecture);
      fprintf(output, ",\n");
    } else {
      fprintf(output, "null,\n");
    }

    // The vendor, as the backend calls it, and the kind of processing unit of its devices
    const char *vendor_name = gpuinfo_vendor_name(device);
    fprintf(output, "%s\"vendor\": ", indent_level_four);
    if (vendor_name)
      print_json_string(output, vendor_name);
    else
      fprintf(output, "null");
    fprintf(output, ",\n%s\"processing_unit\": \"%s\",\n", indent_level_four,
            processing_unit_name(snapshot_processing_unit(device)));

    // Memory Type
    fprintf(output, "%s\"memory_type\": ", indent_level_four);
    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, memory_type)) {
      print_json_string(output, device->static_info.memory_type);
      fprintf(output, ",\n");
    } else {
      fprintf(output, "null,\n");
    }

    // PCI address, unset for devices that are not on a PCI bus
    if (device->pdev[0] != '\0')
      fprintf(output, "%s\"pci\": \"%s\",\n", indent_level_four, device->pdev);
    else
      fprintf(output, "%s\"pci\": null,\n", indent_level_four);
    // The SR-IOV functions of a PF with VFs, only on such devices so the output
    // is unchanged otherwise. Function 0 is the PF's own work, function N is VF N.
    if (device->sriov_function_count) {
      fprintf(output, "%s\"sriov_functions\": [\n", indent_level_four);
      for (unsigned fn = 0; fn < device->sriov_function_count; ++fn) {
        const struct gpu_sriov_function *function = &device->sriov_functions[fn];
        fprintf(output, "%s{\"function\": %u, \"kind\": \"%s\", \"pci\": ", indent_level_six, fn, fn ? "vf" : "pf");
        if (function->pdev[0])
          print_json_string(output, function->pdev);
        else
          fprintf(output, "null");
        fprintf(output, ", \"driver\": ");
        if (function->driver[0])
          print_json_string(output, function->driver);
        else
          fprintf(output, "null");
        if (function->gpu_util_valid)
          fprintf(output, ", \"%s\": %u", gpu_util_field, function->gpu_util_rate);
        else
          fprintf(output, ", \"%s\": null", gpu_util_field);
        if (device->static_info.encode_decode_shared) {
          if (function->decoder_valid)
            fprintf(output, ", \"encode_decode\": %u", function->decoder_rate);
          else
            fprintf(output, ", \"encode_decode\": null");
        } else {
          if (function->encoder_valid)
            fprintf(output, ", \"encode\": %u", function->encoder_rate);
          else
            fprintf(output, ", \"encode\": null");
          if (function->decoder_valid)
            fprintf(output, ", \"decode\": %u", function->decoder_rate);
          else
            fprintf(output, ", \"decode\": null");
        }
        if (function->total_memory_valid)
          fprintf(output, ", \"%s\": %llu", mem_total_field, function->total_memory);
        else
          fprintf(output, ", \"%s\": null", mem_total_field);
        if (function->memory_valid)
          fprintf(output, ", \"%s\": %llu}", mem_used_field, function->used_memory);
        else
          fprintf(output, ", \"%s\": null}", mem_used_field);
        fprintf(output, fn + 1 < device->sriov_function_count ? ",\n" : "\n");
      }
      fprintf(output, "%s],\n", indent_level_four);
    }

    fprintf(output, "%s\"integrated_graphics\": %s,\n", indent_level_four,
            device->static_info.integrated_graphics ? "true" : "false");
    fprintf(output, "%s\"encode_decode_shared\": %s,\n", indent_level_four,
            device->static_info.encode_decode_shared ? "true" : "false");
    fprintf(output, "%s\"memory_shared_with_host\": %s,\n", indent_level_four,
            device->static_info.memory_shared_with_host ? "true" : "false");
    fprintf(output, "%s\"mem_temp_sensor\": %s,\n", indent_level_four,
            device->static_info.mem_temp_sensor ? "true" : "false");

    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, max_pcie_gen))
      fprintf(output, "%s\"max_pcie_gen\": %u,\n", indent_level_four, device->static_info.max_pcie_gen);
    else
      fprintf(output, "%s\"max_pcie_gen\": null,\n", indent_level_four);

    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, max_pcie_link_width))
      fprintf(output, "%s\"max_pcie_link_width\": %u,\n", indent_level_four, device->static_info.max_pcie_link_width);
    else
      fprintf(output, "%s\"max_pcie_link_width\": null,\n", indent_level_four);

    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, n_shared_cores))
      fprintf(output, "%s\"n_shared_cores\": %u,\n", indent_level_four, device->static_info.n_shared_cores);
    else
      fprintf(output, "%s\"n_shared_cores\": null,\n", indent_level_four);

    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, l2cache_size))
      fprintf(output, "%s\"l2cache_size\": %u,\n", indent_level_four, device->static_info.l2cache_size);
    else
      fprintf(output, "%s\"l2cache_size\": null,\n", indent_level_four);

    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, n_exec_engines))
      fprintf(output, "%s\"n_exec_engines\": %u,\n", indent_level_four, device->static_info.n_exec_engines);
    else
      fprintf(output, "%s\"n_exec_engines\": null,\n", indent_level_four);

    // GPU Clock Speed
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, gpu_clock_speed))
      fprintf(output, "%s\"%s\": %llu,\n", indent_level_four, gpu_clock_field,
              snapshot_hertz(device->dynamic_info.gpu_clock_speed));
    else
      fprintf(output, "%s\"%s\": null,\n", indent_level_four, gpu_clock_field);

    // Maximum GPU Clock Speed
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, gpu_clock_speed_max))
      fprintf(output, "%s\"gpu_clock_max\": %llu,\n", indent_level_four,
              snapshot_hertz(device->dynamic_info.gpu_clock_speed_max));
    else
      fprintf(output, "%s\"gpu_clock_max\": null,\n", indent_level_four);

    // MEM Clock Speed
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, mem_clock_speed))
      fprintf(output, "%s\"%s\": %llu,\n", indent_level_four, mem_clock_field,
              snapshot_hertz(device->dynamic_info.mem_clock_speed));
    else
      fprintf(output, "%s\"%s\": null,\n", indent_level_four, mem_clock_field);

    // Maximum MEM Clock Speed
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, mem_clock_speed_max))
      fprintf(output, "%s\"mem_clock_max\": %llu,\n", indent_level_four,
              snapshot_hertz(device->dynamic_info.mem_clock_speed_max));
    else
      fprintf(output, "%s\"mem_clock_max\": null,\n", indent_level_four);

    // Vendor specific clock domains, keyed by the name the vendor gives them
    unsigned extra_clock_count =
        GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, extra_clocks) ? device->dynamic_info.extra_clock_count : 0;
    for (unsigned i = 0; i < extra_clock_count; ++i) {
      const struct gpuinfo_extra_clock *clock = &device->dynamic_info.extra_clocks[i];
      // The name comes from the vendor: escape it like any other string
      char clock_key[EXTRA_CLOCK_NAME_LEN + sizeof("_clock")];
      snprintf(clock_key, sizeof(clock_key), "%s_clock", clock->name);
      fprintf(output, "%s", indent_level_four);
      print_json_string(output, clock_key);
      fprintf(output, ": %llu,\n", snapshot_hertz(clock->speed));
    }
    // The names of the domains only shown on request (-X), only when there are
    // some, so the output is unchanged otherwise
    bool first_secondary_clock = true;
    for (unsigned i = 0; i < extra_clock_count; ++i) {
      const struct gpuinfo_extra_clock *clock = &device->dynamic_info.extra_clocks[i];
      if (!clock->secondary)
        continue;
      fprintf(output, first_secondary_clock ? "%s\"secondary_clocks\": [" : ", ", indent_level_four);
      print_json_string(output, clock->name);
      first_secondary_clock = false;
    }
    if (!first_secondary_clock)
      fprintf(output, "],\n");

    // GPU Temperature
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, gpu_temp)) {
      fprintf(output, "%s\"%s\": %llu,\n", indent_level_four, temp_field,
              snapshot_millikelvin(device->dynamic_info.gpu_temp));
    } else {
      fprintf(output, "%s\"%s\": null,\n", indent_level_four, temp_field);
    }

    // Slowdown and shutdown thresholds
    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, temperature_slowdown_threshold))
      fprintf(output, "%s\"temp_slowdown_threshold\": %llu,\n", indent_level_four,
              snapshot_millikelvin(device->static_info.temperature_slowdown_threshold));
    else
      fprintf(output, "%s\"temp_slowdown_threshold\": null,\n", indent_level_four);

    // Hotspot (hottest point of the die) temperature and its slowdown threshold
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, gpu_hotspot_temp))
      fprintf(output, "%s\"hotspot_temp\": %llu,\n", indent_level_four,
              snapshot_millikelvin(device->dynamic_info.gpu_hotspot_temp));
    else
      fprintf(output, "%s\"hotspot_temp\": null,\n", indent_level_four);

    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, temperature_hotspot_slowdown_threshold))
      fprintf(output, "%s\"temp_hotspot_slowdown_threshold\": %llu,\n", indent_level_four,
              snapshot_millikelvin(device->static_info.temperature_hotspot_slowdown_threshold));
    else
      fprintf(output, "%s\"temp_hotspot_slowdown_threshold\": null,\n", indent_level_four);

    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, temperature_shutdown_threshold))
      fprintf(output, "%s\"temp_shutdown_threshold\": %llu,\n", indent_level_four,
              snapshot_millikelvin(device->static_info.temperature_shutdown_threshold));
    else
      fprintf(output, "%s\"temp_shutdown_threshold\": null,\n", indent_level_four);

    // Device memory temperature and its max operating threshold
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, mem_temp))
      fprintf(output, "%s\"mem_temp\": %llu,\n", indent_level_four,
              snapshot_millikelvin(device->dynamic_info.mem_temp));
    else
      fprintf(output, "%s\"mem_temp\": null,\n", indent_level_four);

    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, temperature_mem_max_threshold))
      fprintf(output, "%s\"temp_mem_max_threshold\": %llu,\n", indent_level_four,
              snapshot_millikelvin(device->static_info.temperature_mem_max_threshold));
    else
      fprintf(output, "%s\"temp_mem_max_threshold\": null,\n", indent_level_four);

    // Fan speed, as a percentage
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, fan_speed))
      fprintf(output, "%s\"%s\": %u,\n", indent_level_four, fan_field,
              device->dynamic_info.fan_speed > 100 ? 100 : device->dynamic_info.fan_speed);
    else
      fprintf(output, "%s\"%s\": null,\n", indent_level_four, fan_field);

    // Fan speed in RPM, on its own or on top of the percentage above
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, fan_rpm))
      fprintf(output, "%s\"fan_rpm\": %u,\n", indent_level_four, device->dynamic_info.fan_rpm);
    else
      fprintf(output, "%s\"fan_rpm\": null,\n", indent_level_four);

    // Power draw, in milliwatts
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, power_draw))
      fprintf(output, "%s\"%s\": %u,\n", indent_level_four, power_field, device->dynamic_info.power_draw);
    else
      fprintf(output, "%s\"%s\": null,\n", indent_level_four, power_field);

    // Maximum power draw
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, power_draw_max))
      fprintf(output, "%s\"power_draw_max\": %u,\n", indent_level_four, device->dynamic_info.power_draw_max);
    else
      fprintf(output, "%s\"power_draw_max\": null,\n", indent_level_four);

    // During runtime suspend, the readings that would wake the device up are null
    fprintf(output, "%s\"suspended\": %s,\n", indent_level_four,
            device->runtime_state == gpu_runtime_state_suspended ? "true" : "false");
    fprintf(output, "%s\"suspending\": %s,\n", indent_level_four,
            device->runtime_state == gpu_runtime_state_suspending ? "true" : "false");

    // GPU Utilization
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, gpu_util_rate))
      fprintf(output, "%s\"%s\": %u,\n", indent_level_four, gpu_util_field, device->dynamic_info.gpu_util_rate);
    else
      fprintf(output, "%s\"%s\": null,\n", indent_level_four, gpu_util_field);
    // Only on devices that measure it, so the output is unchanged otherwise
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, gpu_util_busiest_engine_rate))
      fprintf(output, "%s\"%s_busiest_engine\": %u,\n", indent_level_four, gpu_util_field,
              device->dynamic_info.gpu_util_busiest_engine_rate);

    // The backend chooses which auxiliary engine classes this device exposes.
    if (device->static_info.auxiliary_utilization == gpuinfo_auxiliary_utilization_hvx_hmx) {
      fprintf(output, "%s\"hvx\": ", indent_level_four);
      if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, hvx_util_rate))
        fprintf(output, "%u,\n", device->dynamic_info.hvx_util_rate);
      else
        fprintf(output, "null,\n");
      fprintf(output, "%s\"hmx\": ", indent_level_four);
      if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, hmx_util_rate))
        fprintf(output, "%u,\n", device->dynamic_info.hmx_util_rate);
      else
        fprintf(output, "null,\n");
    } else if (device->static_info.encode_decode_shared) {
      fprintf(output, "%s\"encode_decode\": ", indent_level_four);
      if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, decoder_rate))
        fprintf(output, "%u,\n", device->dynamic_info.decoder_rate);
      else
        fprintf(output, "null,\n");
      // Only on devices that measure it, so the output is unchanged otherwise
      if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, decoder_busiest_engine_rate))
        fprintf(output, "%s\"encode_decode_busiest_engine\": %u,\n", indent_level_four,
                device->dynamic_info.decoder_busiest_engine_rate);
    } else {
      fprintf(output, "%s\"encode\": ", indent_level_four);
      if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, encoder_rate))
        fprintf(output, "%u,\n", device->dynamic_info.encoder_rate);
      else
        fprintf(output, "null,\n");
      if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, encoder_busiest_engine_rate))
        fprintf(output, "%s\"encode_busiest_engine\": %u,\n", indent_level_four,
                device->dynamic_info.encoder_busiest_engine_rate);
      fprintf(output, "%s\"decode\": ", indent_level_four);
      if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, decoder_rate))
        fprintf(output, "%u,\n", device->dynamic_info.decoder_rate);
      else
        fprintf(output, "null,\n");
      if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, decoder_busiest_engine_rate))
        fprintf(output, "%s\"decode_busiest_engine\": %u,\n", indent_level_four,
                device->dynamic_info.decoder_busiest_engine_rate);
    }

    // Memory Utilization
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, mem_util_rate))
      fprintf(output, "%s\"%s\": %u,\n", indent_level_four, mem_util_field, device->dynamic_info.mem_util_rate);
    else
      fprintf(output, "%s\"%s\": null,\n", indent_level_four, mem_util_field);
    // Memory Total
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, total_memory))
      fprintf(output, "%s\"%s\": %llu,\n", indent_level_four, mem_total_field, device->dynamic_info.total_memory);
    else
      fprintf(output, "%s\"%s\": null,\n", indent_level_four, mem_total_field);
    // Memory Used
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, used_memory))
      fprintf(output, "%s\"%s\": %llu,\n", indent_level_four, mem_used_field, device->dynamic_info.used_memory);
    else
      fprintf(output, "%s\"%s\": null,\n", indent_level_four, mem_used_field);
    // Memory Available
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, free_memory))
      fprintf(output, "%s\"%s\": %llu,\n", indent_level_four, mem_free_field, device->dynamic_info.free_memory);
    else
      fprintf(output, "%s\"%s\": null,\n", indent_level_four, mem_free_field);

#if defined(__APPLE__)
    // Apple chassis metadata. The PCI address is reported through the shared
    // "pci" field above, so only the Apple-specific slot label lives here.
    // For multi-die cards the two dies share the label; mpx_die_index tells
    // them apart (parsed from the GD<nn> ACPI segment).
    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, apple_slot)) {
      fprintf(output, "%s\"%s\": ", indent_level_four, apple_slot_field);
      print_json_string(output, device->static_info.apple_slot);
      fprintf(output, ",\n");
    } else {
      fprintf(output, "%s\"%s\": null,\n", indent_level_four, apple_slot_field);
    }
    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, mpx_die_index))
      fprintf(output, "%s\"%s\": %u,\n", indent_level_four, mpx_die_index_field, device->static_info.mpx_die_index);
    else
      fprintf(output, "%s\"%s\": null,\n", indent_level_four, mpx_die_index_field);
#endif
    // Keep system RAM counters distinct from GPU allocation accounting.
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, system_total_memory))
      fprintf(output, "%s\"system_total_memory\": %llu,\n", indent_level_four,
              device->dynamic_info.system_total_memory);
    else
      fprintf(output, "%s\"system_total_memory\": null,\n", indent_level_four);
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, system_free_memory))
      fprintf(output, "%s\"system_free_memory\": %llu,\n", indent_level_four, device->dynamic_info.system_free_memory);
    else
      fprintf(output, "%s\"system_free_memory\": null,\n", indent_level_four);

    // PCIe link status
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, pcie_link_gen))
      fprintf(output, "%s\"pcie_link_gen\": %u,\n", indent_level_four, device->dynamic_info.pcie_link_gen);
    else
      fprintf(output, "%s\"pcie_link_gen\": null,\n", indent_level_four);

    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, pcie_link_width))
      fprintf(output, "%s\"pcie_link_width\": %u,\n", indent_level_four, device->dynamic_info.pcie_link_width);
    else
      fprintf(output, "%s\"pcie_link_width\": null,\n", indent_level_four);

    // PCIe throughput
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, pcie_rx))
      fprintf(output, "%s\"pcie_rx\": %llu,\n", indent_level_four,
              snapshot_bytes_per_second(device->dynamic_info.pcie_rx));
    else
      fprintf(output, "%s\"pcie_rx\": null,\n", indent_level_four);

    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, pcie_tx))
      fprintf(output, "%s\"pcie_tx\": %llu,\n", indent_level_four,
              snapshot_bytes_per_second(device->dynamic_info.pcie_tx));
    else
      fprintf(output, "%s\"pcie_tx\": null,\n", indent_level_four);

    // Both directions together, only for the devices that do not report them apart, so the output is unchanged
    // otherwise
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, pcie_throughput))
      fprintf(output, "%s\"pcie_throughput\": %llu,\n", indent_level_four,
              snapshot_bytes_per_second(device->dynamic_info.pcie_throughput));

    // NVLink-C2C attachment, when the device uses one instead of a PCIe link
    fprintf(output, "%s\"c2c_attachment\": %s,\n", indent_level_four,
            device->static_info.c2c_attachment ? "true" : "false");
    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, c2c_link_count))
      fprintf(output, "%s\"c2c_link_count\": %u,\n", indent_level_four, device->static_info.c2c_link_count);
    else
      fprintf(output, "%s\"c2c_link_count\": null,\n", indent_level_four);

    // NVLink, only on the devices supporting it, so the output is unchanged
    // otherwise. The error counts are those since nvtop started.
    if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, nvlink_link_count)) {
      fprintf(output, "%s\"nvlink_link_count\": %u,\n", indent_level_four, device->static_info.nvlink_link_count);
      if (GPUINFO_STATIC_FIELD_VALID(&device->static_info, nvlink_version))
        fprintf(output, "%s\"nvlink_version\": %u,\n", indent_level_four, device->static_info.nvlink_version);
      else
        fprintf(output, "%s\"nvlink_version\": null,\n", indent_level_four);
      print_count_or_null(output, indent_level_four, "nvlink_rx",
                          GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, nvlink_rx),
                          snapshot_bytes_per_second(device->dynamic_info.nvlink_rx));
      print_count_or_null(output, indent_level_four, "nvlink_tx",
                          GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, nvlink_tx),
                          snapshot_bytes_per_second(device->dynamic_info.nvlink_tx));
      print_count_or_null(output, indent_level_four, "nvlink_flit_errors",
                          GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, nvlink_flit_errors),
                          device->dynamic_info.nvlink_flit_errors);
      print_count_or_null(output, indent_level_four, "nvlink_crc_errors",
                          GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, nvlink_crc_errors),
                          device->dynamic_info.nvlink_crc_errors);
      print_count_or_null(output, indent_level_four, "nvlink_ecc_errors",
                          GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, nvlink_ecc_errors),
                          device->dynamic_info.nvlink_ecc_errors);
    }

    // Effective load rate
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, effective_load_rate))
      fprintf(output, "%s\"effective_load_rate\": %u,\n", indent_level_four, device->dynamic_info.effective_load_rate);
    else
      fprintf(output, "%s\"effective_load_rate\": null,\n", indent_level_four);

    // ECC error counters, and whether the device has them at all
    fprintf(output, "%s\"ecc_supported\": %s,\n", indent_level_four,
            device->static_info.ecc_supported ? "true" : "false");
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, ecc_corrected))
      fprintf(output, "%s\"ecc_corrected\": %llu,\n", indent_level_four, device->dynamic_info.ecc_corrected);
    else
      fprintf(output, "%s\"ecc_corrected\": null,\n", indent_level_four);

    // Last field unless the process list follows
    if (GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, ecc_uncorrected))
      fprintf(output, "%s\"ecc_uncorrected\": %llu", indent_level_four, device->dynamic_info.ecc_uncorrected);
    else
      fprintf(output, "%s\"ecc_uncorrected\": null", indent_level_four);

    // Processes
    if (hide_processes_option) {
      // (Notice: no comma at the end as it's the last field here)
      fprintf(output, "\n");
    } else {
      fprintf(output, ",\n%s\"processes\" : [\n", indent_level_four);
      bool first_process = true;
      for (unsigned i = 0; i < device->processes_count; ++i) {
        struct gpu_process *proc = &device->processes[i];
        if (!process_matches_options(proc, process_filter_options))
          continue;
        if (!first_process)
          fprintf(output, ",\n");
        first_process = false;
        fprintf(output, "%s{\n", indent_level_six);

        // PID
        fprintf(output, "%s\"pid\": %d,\n", indent_level_eight, proc->pid);
        // The SR-IOV function of the process, only on a PF with VFs
        if (device->sriov_function_count)
          fprintf(output, "%s\"sriov_function\": %u,\n", indent_level_eight, proc->sriov_function);

        if (GPUINFO_PROCESS_FIELD_VALID(proc, cmdline) && proc->cmdline) {
          fprintf(output, "%s\"cmdline\": ", indent_level_eight);
          print_json_string(output, proc->cmdline);
          fprintf(output, ",\n");
        } else {
          fprintf(output, "%s\"cmdline\": null,\n", indent_level_eight);
        }

        fprintf(output, "%s\"kind\": ", indent_level_eight);
        if (proc->type != gpu_process_unknown) {
          fprintf(output, "\"");
          switch (proc->type) {
          case gpu_process_graphical:
            fprintf(output, "graphic");
            break;
          case gpu_process_compute:
            fprintf(output, "compute");
            break;
          case gpu_process_graphical_compute:
            fprintf(output, "graphic & compute");
            break;
          default:
            fprintf(output, "N/A");
            break;
          }
          fprintf(output, "\"");
        } else {
          fprintf(output, "null");
        }
        fprintf(output, ",\n");

        // GPU memory usage
        fprintf(output, "%s\"user\": ", indent_level_eight);
        if (GPUINFO_PROCESS_FIELD_VALID(proc, user_name) && proc->user_name) {
          print_json_string(output, proc->user_name);
          fprintf(output, ",\n");
        } else {
          fprintf(output, "null,\n");
        }

        // GPU usage
        fprintf(output, "%s\"gpu_usage\": ", indent_level_eight);
        if (GPUINFO_PROCESS_FIELD_VALID(proc, gpu_usage))
          fprintf(output, "%u,\n", proc->gpu_usage);
        else
          fprintf(output, "null,\n");

        // GPU memory usage
        fprintf(output, "%s\"gpu_mem_bytes_alloc\": ", indent_level_eight);
        if (GPUINFO_PROCESS_FIELD_VALID(proc, gpu_memory_usage))
          fprintf(output, "%llu,\n", proc->gpu_memory_usage);
        else
          fprintf(output, "null,\n");

        // GPU memory usage
        fprintf(output, "%s\"gpu_mem_usage\": ", indent_level_eight);
        if (GPUINFO_PROCESS_FIELD_VALID(proc, gpu_memory_percentage))
          fprintf(output, "%u,\n", proc->gpu_memory_percentage);
        else
          fprintf(output, "null,\n");

        // CPU usage, above 100% when using several cores, and resident host memory
        fprintf(output, "%s\"cpu_usage\": ", indent_level_eight);
        if (GPUINFO_PROCESS_FIELD_VALID(proc, cpu_usage))
          fprintf(output, "%u,\n", proc->cpu_usage);
        else
          fprintf(output, "null,\n");
        fprintf(output, "%s\"host_mem_bytes\": ", indent_level_eight);
        if (GPUINFO_PROCESS_FIELD_VALID(proc, cpu_memory_res))
          fprintf(output, "%lu,\n", proc->cpu_memory_res);
        else
          fprintf(output, "null,\n");

        // Encode usage
        if (device->static_info.encode_decode_shared) {
          // (Notice: no comma at the end as it's the last field here)
          fprintf(output, "%s\"encode_decode\": ", indent_level_eight);
          if (GPUINFO_PROCESS_FIELD_VALID(proc, decode_usage))
            fprintf(output, "%u\n", proc->decode_usage);
          else
            fprintf(output, "null\n");
        } else {
          fprintf(output, "%s\"encode\": ", indent_level_eight);
          if (GPUINFO_PROCESS_FIELD_VALID(proc, encode_usage))
            fprintf(output, "%u,\n", proc->encode_usage);
          else
            fprintf(output, "null,\n");
          // (Notice: no comma at the end as it's the last field here)
          fprintf(output, "%s\"decode\": ", indent_level_eight);
          if (GPUINFO_PROCESS_FIELD_VALID(proc, decode_usage))
            fprintf(output, "%u\n", proc->decode_usage);
          else
            fprintf(output, "null\n");
        }

        fprintf(output, "%s}", indent_level_six);
      }
      if (!first_process)
        fprintf(output, "\n");
      // (Notice: no comma at the end as it's the last field here)
      fprintf(output, "%s]\n", indent_level_four);
    }

    if (device->list.next == devices)
      fprintf(output, "%s}\n", indent_level_two);
    else
      fprintf(output, "%s},\n", indent_level_two);
  }
  fprintf(output, " ]\n}\n");
}

void print_snapshot_record(FILE *output, struct list_head *devices, bool hide_processes_option,
                           const nvtop_interface_option *process_filter_options) {
  fputc(NVTOP_SNAPSHOT_RECORD_SEPARATOR, output);
  print_snapshot(output, devices, hide_processes_option, process_filter_options);
  fputc(NVTOP_SNAPSHOT_RECORD_SEPARATOR, output);
}
