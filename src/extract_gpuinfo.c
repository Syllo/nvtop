/*
 *
 * Copyright (C) 2017-2022 Maxime Schmitt <maxime.schmitt91@gmail.com>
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
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with nvtop.  If not, see <http://www.gnu.org/licenses/>.
 *
 */

#include <ctype.h>
#include <errno.h>
#include <math.h>
#include <stdio.h>
#include <stdlib.h>

#include "nvtop/extract_gpuinfo.h"
#include "nvtop/extract_gpuinfo_common.h"
#include "nvtop/extract_processinfo_fdinfo.h"
#include "nvtop/get_process_info.h"
#include "nvtop/time.h"
#include "uthash.h"

#define HASH_FIND_PID(head, key_ptr, out_ptr) HASH_FIND(hh, head, key_ptr, sizeof(*key_ptr), out_ptr)

#define HASH_ADD_PID(head, in_ptr) HASH_ADD(hh, head, pid, sizeof(pid_t), in_ptr)

const char drm_pdev[] = "drm-pdev";
const char drm_client_id[] = "drm-client-id";

struct process_info_cache {
  pid_t pid;
  char *cmdline;
  char *user_name;
  double last_total_consumed_cpu_time;
  nvtop_time last_measurement_timestamp;
  UT_hash_handle hh;
};

struct process_info_cache *cached_process_info = NULL;
struct process_info_cache *updated_process_info = NULL;

static LIST_HEAD(gpu_vendors);

static bool amdgpu_pcie_bw_enabled;

void gpuinfo_set_amdgpu_pcie_bw_enabled(bool enabled) { amdgpu_pcie_bw_enabled = enabled; }

bool gpuinfo_amdgpu_pcie_bw_enabled(void) { return amdgpu_pcie_bw_enabled; }

void gpuinfo_set_device_sleep_policy(struct device_pm_policy policy) {
#ifdef NVTOP_DEVICE_RUNTIME_PM
  device_pm_set_policy(policy);
#else
  (void)policy;
#endif
}

void register_gpu_vendor(struct gpu_vendor *vendor) { list_add(&vendor->list, &gpu_vendors); }

bool gpuinfo_init_info_extraction(unsigned *monitored_dev_count, struct list_head *devices) {
  struct gpu_vendor *vendor;

  *monitored_dev_count = 0;
  list_for_each_entry(vendor, &gpu_vendors, list) {
    unsigned vendor_devices_count = 0;

    if (vendor->init()) {
      bool retval = vendor->get_device_handles(devices, &vendor_devices_count);
      if (!retval || (retval && vendor_devices_count == 0)) {
        vendor->shutdown();
        vendor_devices_count = 0;
      }
    }

    *monitored_dev_count += vendor_devices_count;
  }

  return true;
}

bool gpuinfo_shutdown_info_extraction(struct list_head *devices) {
  struct gpu_info *device, *tmp;
  struct gpu_vendor *vendor;

  list_for_each_entry_safe(device, tmp, devices, list) {
    free(device->processes);
    list_del(&device->list);
  }

  list_for_each_entry(vendor, &gpu_vendors, list) { vendor->shutdown(); }
  gpuinfo_clear_cache();
  return true;
}

static char exit_request_message[256];
static bool exit_requested = false;

void gpuinfo_request_exit(const char *message) {
  if (exit_requested)
    return;
  snprintf(exit_request_message, sizeof(exit_request_message), "%s", message);
  exit_requested = true;
}

const char *gpuinfo_exit_request(void) { return exit_requested ? exit_request_message : NULL; }

bool gpuinfo_populate_static_infos(struct list_head *devices) {
  struct gpu_info *device;

  list_for_each_entry(device, devices, list) { device->vendor->populate_static_info(device); }
  // The refreshes start now
  nvtop_time start;
  nvtop_get_current_time(&start);
  list_for_each_entry(device, devices, list) { gpuinfo_start_device_pacing(device, start); }
  return true;
}

static void calculate_effective_load(struct gpuinfo_dynamic_info *dynamic_info) {
  if (GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, gpu_util_rate) &&
      GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, power_draw) &&
      GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, power_draw_max) && dynamic_info->power_draw_max > 0) {
    double power_factor = (double)dynamic_info->power_draw / (double)dynamic_info->power_draw_max;
    unsigned int effective_load = (unsigned int)(dynamic_info->gpu_util_rate * power_factor);
    effective_load = effective_load > 100 ? 100 : effective_load;
    SET_GPUINFO_DYNAMIC(dynamic_info, effective_load_rate, effective_load);
  } else {
    RESET_GPUINFO_DYNAMIC(dynamic_info, effective_load_rate);
  }
}

bool gpuinfo_refresh_dynamic_info(struct list_head *devices) {
  struct gpu_info *device;

  list_for_each_entry(device, devices, list) {
    device->vendor->refresh_dynamic_info(device);
    calculate_effective_load(&device->dynamic_info);
  }
  return true;
}

#undef MYMIN
#define MYMIN(a, b) (((a) < (b)) ? (a) : (b))
void gpuinfo_fix_shared_memory_from_process_info(struct gpu_info *device) {
  struct gpuinfo_dynamic_info *dynamic_info = &device->dynamic_info;
  // During a grace period, the processes keep the values of the last read
  bool processes_unknown = device->device_reads_skipped && device->runtime_state != gpu_runtime_state_running;
  if (processes_unknown || !device->static_info.memory_shared_with_host ||
      GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, used_memory) ||
      !GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, system_free_memory))
    return;

  // Report the allocations we have. Only a successful empty query establishes
  // zero usage without any valid memory entries (including for fdinfo backends).
  bool have_used = device->processes_count == 0 && device->processes_query_succeeded;
  // A buffer shared between DRM clients is reported by each of them, and nothing
  // identifies which clients hold the same buffer. Sum the estimated private
  // part of each client (its resident memory minus its shared memory, both
  // merged per process) and count shared memory once, as the largest amount
  // reported by a single client. Shared sizes also count buffers that are not
  // resident, so both parts can be understated: the result is a lower bound of
  // the memory held by the processes.
  unsigned long long used = 0, max_shared = 0;
  for (unsigned i = 0; i < device->processes_count; ++i) {
    const struct gpu_process *process = &device->processes[i];
    if (!GPUINFO_PROCESS_FIELD_VALID(process, gpu_memory_usage))
      continue;
    unsigned long long shared = 0;
    if (GPUINFO_PROCESS_FIELD_VALID(process, gpu_memory_shared))
      shared = MYMIN(process->gpu_memory_shared, process->gpu_memory_usage);
    unsigned long long private_memory = process->gpu_memory_usage - shared;
    if (private_memory > ULLONG_MAX - used)
      return;
    used += private_memory;
    if (GPUINFO_PROCESS_FIELD_VALID(process, gpu_memory_shared) &&
        MYMIN(process->gpu_memory_shared_max, shared) > max_shared)
      max_shared = MYMIN(process->gpu_memory_shared_max, shared);
    have_used = true;
  }
  if (!have_used || max_shared > ULLONG_MAX - used)
    return;
  used += max_shared;
  if (dynamic_info->system_free_memory > ULLONG_MAX - used)
    return;
  // Per-process accounting can count a buffer shared between processes once
  // per process, but GPU allocations cannot exceed the memory that is not
  // available, so the capacity never exceeds the system total.
  unsigned long long system_free = dynamic_info->system_free_memory;
  if (GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, system_total_memory) &&
      system_free <= dynamic_info->system_total_memory && used > dynamic_info->system_total_memory - system_free)
    used = dynamic_info->system_total_memory - system_free;

  SET_GPUINFO_DYNAMIC(dynamic_info, used_memory, used);
  SET_GPUINFO_DYNAMIC(dynamic_info, free_memory, dynamic_info->system_free_memory);
  SET_GPUINFO_DYNAMIC(dynamic_info, total_memory, used + dynamic_info->free_memory);
  SET_GPUINFO_DYNAMIC(dynamic_info, mem_util_rate,
                      dynamic_info->total_memory ? (unsigned)(100.L * used / dynamic_info->total_memory) : 0);
  // Process metadata is refreshed before the derived capacity is available.
  for (unsigned i = 0; i < device->processes_count; ++i) {
    if (!GPUINFO_PROCESS_FIELD_VALID(&device->processes[i], gpu_memory_usage)) {
      RESET_GPUINFO_PROCESS(&device->processes[i], gpu_memory_percentage);
      continue;
    }
    // A process can exceed the capped capacity when it holds shared buffers.
    double percentage =
        dynamic_info->total_memory
            ? fmin(100., round(100. * device->processes[i].gpu_memory_usage / dynamic_info->total_memory))
            : 0.;
    SET_GPUINFO_PROCESS(&device->processes[i], gpu_memory_percentage, (unsigned)percentage);
  }
}

// The SR-IOV VFs that report their memory capacity but not its usage get it
// from their processes, like the devices below
static void gpuinfo_fix_sriov_memory_from_process_info(struct gpu_info *device) {
  for (unsigned fn = 1; fn < device->sriov_function_count; ++fn) {
    struct gpu_sriov_function *function = &device->sriov_functions[fn];
    if (function->memory_valid || !function->total_memory_valid)
      continue;
    bool found = false;
    unsigned long long used = 0;
    for (unsigned i = 0; i < device->processes_count; ++i) {
      const struct gpu_process *process = &device->processes[i];
      if (process->sriov_function == fn && GPUINFO_PROCESS_FIELD_VALID(process, gpu_memory_usage)) {
        used += process->gpu_memory_usage;
        found = true;
      }
    }
    // We can't have more than the total
    if (found && used <= function->total_memory) {
      function->used_memory = used;
      function->memory_valid = true;
    }
  }
}

bool gpuinfo_fix_dynamic_info_from_process_info(struct list_head *devices) {
  struct gpu_info *device;

  list_for_each_entry(device, devices, list) {
    gpuinfo_fix_sriov_memory_from_process_info(device);

    struct gpuinfo_dynamic_info *dynamic_info = &device->dynamic_info;
    // If the global GPU usage is not available, try computing it from the processes info
    // Some integrated AMDGPU report 100% usage while process usage is actually low

    bool validReportedGpuRate = GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, gpu_util_rate);
    // A rate the backend measured for the whole device is not merged with the processes
    bool measuredGpuRate = device->gpu_util_rate_measured && validReportedGpuRate;
    bool needGpuRate = !measuredGpuRate;
    bool has_engine_usage = false;
    struct gpu_engine_usage engine_usage = {0};
    unsigned reportedGpuRate = dynamic_info->gpu_util_rate;
    RESET_GPUINFO_DYNAMIC(dynamic_info, gpu_util_rate);

    // AMDGPU does not provide encode and decode utilization through the DRM sensor info.
    // Update them here since per-process sysfs exposes this information.
    bool needGpuEncode = !GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, encoder_rate);
    bool needGpuDecode = !GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, decoder_rate);
    gpuinfo_fix_shared_memory_from_process_info(device);
    bool needGPUMemory = !device->static_info.memory_shared_with_host &&
                         !GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, used_memory) &&
                         GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, total_memory);
    if (needGpuRate || needGpuEncode || needGpuDecode || needGPUMemory) {
      for (unsigned processIdx = 0; processIdx < device->processes_count; ++processIdx) {
        struct gpu_process *process_info = &device->processes[processIdx];
        if (needGpuRate && GPUINFO_PROCESS_FIELD_VALID(process_info, engine_usage)) {
          gpu_engine_usage_add(&engine_usage, &process_info->engine_usage);
          has_engine_usage = true;
        } else if (needGpuRate && GPUINFO_PROCESS_FIELD_VALID(process_info, gpu_usage)) {
          if (GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, gpu_util_rate)) {
            dynamic_info->gpu_util_rate = MYMIN(100, dynamic_info->gpu_util_rate + process_info->gpu_usage);
          } else {
            SET_GPUINFO_DYNAMIC(dynamic_info, gpu_util_rate, MYMIN(100, process_info->gpu_usage));
          }
        }
        if (needGpuEncode && GPUINFO_PROCESS_FIELD_VALID(process_info, encode_usage)) {
          if (GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, encoder_rate)) {
            dynamic_info->encoder_rate = MYMIN(100, dynamic_info->encoder_rate + process_info->encode_usage);
          } else {
            SET_GPUINFO_DYNAMIC(dynamic_info, encoder_rate, MYMIN(100, process_info->encode_usage));
          }
        }
        if (needGpuDecode && GPUINFO_PROCESS_FIELD_VALID(process_info, decode_usage)) {
          if (GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, decoder_rate)) {
            dynamic_info->decoder_rate = MYMIN(100, dynamic_info->decoder_rate + process_info->decode_usage);
          } else {
            SET_GPUINFO_DYNAMIC(dynamic_info, decoder_rate, MYMIN(100, process_info->decode_usage));
          }
        }
        // The memory of the processes on an SR-IOV VF is part of the VRAM the
        // PF set aside for the VF, counted below
        if (needGPUMemory && !process_info->sriov_function &&
            GPUINFO_PROCESS_FIELD_VALID(process_info, gpu_memory_usage)) {
          if (GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, used_memory)) {
            dynamic_info->used_memory += process_info->gpu_memory_usage;
          } else {
            SET_GPUINFO_DYNAMIC(dynamic_info, used_memory, process_info->gpu_memory_usage);
          }
        }
      }
    }
    // The processes that only give a total are added on top, as before
    if (has_engine_usage) {
      unsigned engine_rate = gpu_engine_usage_busiest(&engine_usage);
      if (GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, gpu_util_rate))
        engine_rate = MYMIN(100, engine_rate + dynamic_info->gpu_util_rate);
      SET_GPUINFO_DYNAMIC(dynamic_info, gpu_util_rate, engine_rate);
    }
    // Like the kernel, count the VRAM the PF set aside for each of its VFs as
    // used, for the VFs it is known of
    bool counted_vf_memory = false;
    for (unsigned fn = 1; needGPUMemory && fn < device->sriov_function_count; ++fn) {
      const struct gpu_sriov_function *function = &device->sriov_functions[fn];
      if (!function->total_memory_valid)
        continue;
      counted_vf_memory = true;
      if (GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, used_memory))
        dynamic_info->used_memory += function->total_memory;
      else
        SET_GPUINFO_DYNAMIC(dynamic_info, used_memory, function->total_memory);
    }
    // Sanitize what we got from processes: we can't have more than the total!
    if (needGPUMemory && GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, used_memory) &&
        GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, total_memory) &&
        dynamic_info->used_memory > dynamic_info->total_memory) {
      // The VFs often take most of the VRAM: a PF process that counts a
      // shared buffer twice then shows the PF nearly full rather than unknown
      if (counted_vf_memory)
        dynamic_info->used_memory = dynamic_info->total_memory;
      else
        RESET_GPUINFO_DYNAMIC(dynamic_info, used_memory);
    }
    if (needGPUMemory && !GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, free_memory) &&
        GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, used_memory) &&
        GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, total_memory)) {
      // We already checked that used_memory <= total_memory so no underflow can happen here
      unsigned long long free = dynamic_info->total_memory - dynamic_info->used_memory;
      SET_GPUINFO_DYNAMIC(dynamic_info, free_memory, free);
    }
    // Devices with dedicated memory that report its capacity but not its usage
    // (e.g., discrete Intel GPUs without CAP_PERFMON) get their used memory from
    // the process list: derive the graph's memory rate from it as well.
    if (needGPUMemory && !GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, mem_util_rate) &&
        GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, used_memory) && dynamic_info->total_memory > 0) {
      SET_GPUINFO_DYNAMIC(dynamic_info, mem_util_rate, dynamic_info->used_memory * 100 / dynamic_info->total_memory);
    }
    if (measuredGpuRate) {
      SET_GPUINFO_DYNAMIC(dynamic_info, gpu_util_rate, reportedGpuRate);
    } else if (!GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, gpu_util_rate) && validReportedGpuRate) {
      SET_GPUINFO_DYNAMIC(dynamic_info, gpu_util_rate, reportedGpuRate);
    } else if (GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, gpu_util_rate) && validReportedGpuRate) {
      SET_GPUINFO_DYNAMIC(
          dynamic_info, gpu_util_rate,
          (dynamic_info->gpu_util_rate > reportedGpuRate ? dynamic_info->gpu_util_rate : reportedGpuRate));
    }
    calculate_effective_load(dynamic_info);
  }
  return true;
}
#undef MYMIN

static void gpuinfo_populate_process_info(struct gpu_info *device) {
  for (unsigned j = 0; j < device->processes_count; ++j) {
    pid_t current_pid = device->processes[j].pid;
    struct process_info_cache *cached_pid_info;

    HASH_FIND_PID(cached_process_info, &current_pid, cached_pid_info);
    if (!cached_pid_info) {
      HASH_FIND_PID(updated_process_info, &current_pid, cached_pid_info);
      if (!cached_pid_info) {
        // Newly encountered pid
        cached_pid_info = calloc(1, sizeof(*cached_pid_info));
        cached_pid_info->pid = current_pid;
        get_username_from_pid(current_pid, &cached_pid_info->user_name);
        get_command_from_pid(current_pid, &cached_pid_info->cmdline);
        cached_pid_info->last_total_consumed_cpu_time = -1.;
        HASH_ADD_PID(updated_process_info, cached_pid_info);
      }
    } else {
      // Already encountered so delete from cached list to avoid freeing
      // memory at the end of this function
      HASH_DEL(cached_process_info, cached_pid_info);
      HASH_ADD_PID(updated_process_info, cached_pid_info);
    }

    if (cached_pid_info->cmdline) {
      SET_GPUINFO_PROCESS(&device->processes[j], cmdline, cached_pid_info->cmdline);
    }
    if (cached_pid_info->user_name) {
      SET_GPUINFO_PROCESS(&device->processes[j], user_name, cached_pid_info->user_name);
    }

    struct process_cpu_usage cpu_usage;
    if (get_process_info(current_pid, &cpu_usage)) {
      if (cached_pid_info->last_total_consumed_cpu_time > -1.) {
        double usage_percent = round(
            100. *
            (cpu_usage.total_user_time + cpu_usage.total_kernel_time - cached_pid_info->last_total_consumed_cpu_time) /
            nvtop_difftime(cached_pid_info->last_measurement_timestamp, cpu_usage.timestamp));
        SET_GPUINFO_PROCESS(&device->processes[j], cpu_usage, (unsigned)usage_percent);
      } else {
        SET_GPUINFO_PROCESS(&device->processes[j], cpu_usage, 0);
      }
      SET_GPUINFO_PROCESS(&device->processes[j], cpu_time, cpu_usage.total_user_time + cpu_usage.total_kernel_time);
      if (cpu_usage.elapsed_time >= 0.)
        SET_GPUINFO_PROCESS(&device->processes[j], elapsed_time, cpu_usage.elapsed_time);
      SET_GPUINFO_PROCESS(&device->processes[j], cpu_memory_res, cpu_usage.resident_memory);
      SET_GPUINFO_PROCESS(&device->processes[j], cpu_memory_virt, cpu_usage.virtual_memory);
      cached_pid_info->last_measurement_timestamp = cpu_usage.timestamp;
      cached_pid_info->last_total_consumed_cpu_time = cpu_usage.total_kernel_time + cpu_usage.total_user_time;
    } else {
      cached_pid_info->last_total_consumed_cpu_time = -1;
    }
    // Process memory usage percent of total device memory, or of the memory
    // of its SR-IOV VF, like the row of the VF above it
    unsigned function = device->processes[j].sriov_function;
    bool memory_known = GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, total_memory);
    unsigned long long total_memory = device->dynamic_info.total_memory;
    if (function) {
      const struct gpu_sriov_function *vf =
          function < device->sriov_function_count ? &device->sriov_functions[function] : NULL;
      memory_known = vf && vf->total_memory_valid && vf->total_memory;
      total_memory = memory_known ? vf->total_memory : 0;
      RESET_GPUINFO_PROCESS(&device->processes[j], gpu_memory_percentage);
    }
    if (memory_known && GPUINFO_PROCESS_FIELD_VALID(&device->processes[j], gpu_memory_usage)) {
      // Sanitize process inputs
      if (total_memory < device->processes[j].gpu_memory_usage) {
        RESET_GPUINFO_PROCESS(&device->processes[j], gpu_memory_usage);
      } else {
        double percentage =
            fmin(round(100. * ((double)device->processes[j].gpu_memory_usage / (double)total_memory)), 100.);
        SET_GPUINFO_PROCESS(&device->processes[j], gpu_memory_percentage, (unsigned)percentage);
      }
    }
  }
}

static void gpuinfo_clean_old_cache(void) {
  struct process_info_cache *pid_not_encountered, *tmp;
  HASH_ITER(hh, cached_process_info, pid_not_encountered, tmp) {
    HASH_DEL(cached_process_info, pid_not_encountered);
    free(pid_not_encountered->cmdline);
    free(pid_not_encountered->user_name);
    free(pid_not_encountered);
  }
  cached_process_info = updated_process_info;
  updated_process_info = NULL;
}

bool gpuinfo_refresh_processes(struct list_head *devices) {
  struct gpu_info *device;

  list_for_each_entry(device, devices, list) {
    device->processes_count = 0;
    device->processes_query_succeeded = false;
  }

  // Go through the /proc hierarchy once and populate the processes for all registered GPUs
  processinfo_sweep_fdinfos();

  list_for_each_entry(device, devices, list) {
    device->vendor->refresh_running_processes(device);
    gpuinfo_populate_process_info(device);
  }
  gpuinfo_clean_old_cache();

  return true;
}

bool gpuinfo_utilisation_rate(struct list_head *devices) {
  struct gpu_info *device;

  list_for_each_entry(device, devices, list) {
    if (device->vendor->refresh_utilisation_rate)
      device->vendor->refresh_utilisation_rate(device);
  }

  return true;
}

void gpuinfo_clear_cache(void) {
  if (cached_process_info) {
    struct process_info_cache *pid_cached, *tmp;
    HASH_ITER(hh, cached_process_info, pid_cached, tmp) {
      HASH_DEL(cached_process_info, pid_cached);
      free(pid_cached->cmdline);
      free(pid_cached->user_name);
      free(pid_cached);
    }
  }
}

bool extract_drm_fdinfo_key_value(char *buf, char **key, char **val) {
  char *p = buf;

  p = index(buf, ':');
  if (!p || p == buf)
    return false;
  *p = '\0';

  while (*++p && isspace(*p))
    ;
  if (!*p)
    return false;

  *key = buf;
  *val = p;

  return true;
}

bool extract_drm_fdinfo_size(const char *val, unsigned long long *bytes) {
  // strtoull accepts leading whitespace and negates a leading minus sign.
  if (!isdigit((unsigned char)*val))
    return false;
  char *endptr;
  errno = 0;
  unsigned long long value = strtoull(val, &endptr, 10);
  if (errno == ERANGE)
    return false;
  while (isspace((unsigned char)*endptr))
    endptr++;
  unsigned long long unit;
  if (*endptr == '\0' || !strcmp(endptr, "B"))
    unit = 1;
  else if (!strcmp(endptr, "KiB") || !strcmp(endptr, "kB"))
    unit = 1ULL << 10;
  else if (!strcmp(endptr, "MiB"))
    unit = 1ULL << 20;
  else if (!strcmp(endptr, "GiB"))
    unit = 1ULL << 30;
  else if (!strcmp(endptr, "TiB"))
    unit = 1ULL << 40;
  else
    return false;
  if (value > ULLONG_MAX / unit)
    return false;
  *bytes = value * unit;
  return true;
}

extern inline unsigned busy_usage_from_time_usage_round(uint64_t current_use_ns, uint64_t previous_use_ns,
                                                        uint64_t time_between_measurement);

unsigned nvtop_pcie_gen_from_link_speed(unsigned linkSpeed) {
  unsigned pcieGen = 0;
  switch (linkSpeed) {
  case 2:
    pcieGen = 1;
    break;
  case 5:
    pcieGen = 2;
    break;
  case 8:
    pcieGen = 3;
    break;
  case 16:
    pcieGen = 4;
    break;
  case 32:
    pcieGen = 5;
    break;
  case 64:
    pcieGen = 6;
    break;
  }
  return pcieGen;
}

void gpuinfo_refresh_system_memory(struct gpuinfo_dynamic_info *dynamic_info) {
  RESET_GPUINFO_DYNAMIC(dynamic_info, system_total_memory);
  RESET_GPUINFO_DYNAMIC(dynamic_info, system_free_memory);
  unsigned long long mem_total_kb = 0, mem_available_kb = 0;
  bool have_total = false, have_available = false;
  char line[256];

  FILE *fp = fopen("/proc/meminfo", "r");
  if (!fp)
    return;

  while (fgets(line, sizeof(line), fp)) {
    if (sscanf(line, "MemTotal: %llu kB", &mem_total_kb) == 1) {
      have_total = true;
      continue;
    }
    if (sscanf(line, "MemAvailable: %llu kB", &mem_available_kb) == 1) {
      have_available = true;
      continue;
    }
  }
  bool read_failed = ferror(fp);
  fclose(fp);
  if (read_failed)
    return;

  if (!have_total || !have_available || mem_total_kb == 0 || mem_total_kb > ULLONG_MAX / 1024 ||
      mem_available_kb > ULLONG_MAX / 1024)
    return;

  unsigned long long total = mem_total_kb * 1024;
  unsigned long long available = mem_available_kb * 1024;
  if (available > total)
    available = total;

  SET_GPUINFO_DYNAMIC(dynamic_info, system_total_memory, total);
  SET_GPUINFO_DYNAMIC(dynamic_info, system_free_memory, available);
}

bool gpuinfo_get_system_used_memory(const struct gpuinfo_dynamic_info *dynamic_info, unsigned long long *used) {
  if (!GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, system_total_memory) ||
      !GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, system_free_memory) ||
      dynamic_info->system_free_memory > dynamic_info->system_total_memory)
    return false;
  *used = dynamic_info->system_total_memory - dynamic_info->system_free_memory;
  return true;
}

struct gpuinfo_memory_display gpuinfo_get_memory_display(const struct gpu_info *device, bool prefer_system_memory) {
  const struct gpuinfo_dynamic_info *dynamic_info = &device->dynamic_info;
  struct gpuinfo_memory_display memory_info = {0};
  memory_info.total_memory_valid = GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, total_memory);
  memory_info.used_memory_valid = GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, used_memory);
  memory_info.free_memory_valid = GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, free_memory);
  memory_info.mem_util_rate_valid = GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, mem_util_rate);
  if (memory_info.total_memory_valid)
    memory_info.total_memory = dynamic_info->total_memory;
  if (memory_info.used_memory_valid)
    memory_info.used_memory = dynamic_info->used_memory;
  if (memory_info.free_memory_valid)
    memory_info.free_memory = dynamic_info->free_memory;
  if (memory_info.mem_util_rate_valid)
    memory_info.mem_util_rate = dynamic_info->mem_util_rate;

  // Display the GPU's own memory counters for dedicated memory, or when GPU
  // usage and capacity are available on a shared-memory device and the system
  // memory was not requested instead.
  if (!device->static_info.memory_shared_with_host ||
      (!prefer_system_memory && memory_info.total_memory_valid && memory_info.used_memory_valid))
    return memory_info;

  // Without valid system counters, keep the GPU display values as available.
  if (!gpuinfo_get_system_used_memory(dynamic_info, &memory_info.used_memory))
    return memory_info;

  // GPU accounting is unavailable or the system memory was requested: display
  // the system RAM usage.
  return (struct gpuinfo_memory_display){
      .total_memory = dynamic_info->system_total_memory,
      .used_memory = memory_info.used_memory,
      .free_memory = dynamic_info->system_free_memory,
      .mem_util_rate = dynamic_info->system_total_memory
                           ? (unsigned)(100.L * memory_info.used_memory / dynamic_info->system_total_memory)
                           : 0,
      .total_memory_valid = true,
      .used_memory_valid = true,
      .free_memory_valid = true,
      .mem_util_rate_valid = true,
      .system_memory = true,
  };
}

void gpuinfo_refresh_utilisation_rate(struct gpu_info *gpu_info) {
  /*
   * kernel Documentation/gpu/drm-usage-stats.rst:
   *  - drm-maxfreq-<keystr>: <uint> [Hz|MHz|KHz]
   *  Engine identifier string must be the same as the one specified in the
   *  drm-engine-<keystr> tag and shall contain the maximum frequency for the given
   *  engine. Taken together with drm-cycles-<keystr>, this can be used to calculate
   *  percentage utilization of the engine, whereas drm-engine-<keystr> only reflects
   *  time active without considering what frequency the engine is operating as a
   *  percentage of it's maximum frequency.
   *
   */

  uint64_t gfx_total_process_cycles = 0;
  uint64_t total_delta = 0;
  unsigned int utilisation_rate;
  uint64_t max_freq_hz;
  double avg_delta_secs;
  unsigned int ec;

  for (unsigned processIdx = 0; processIdx < gpu_info->processes_count; ++processIdx) {
    struct gpu_process *process_info = &gpu_info->processes[processIdx];

    gfx_total_process_cycles += process_info->gpu_cycles;
    total_delta += process_info->sample_delta;
  }

  if (!gfx_total_process_cycles)
    return;

  if (IS_VALID(gpuinfo_engine_count_valid, gpu_info->static_info.valid))
          ec = gpu_info->static_info.engine_count;
  else
          ec = 1;

  avg_delta_secs = ((double)total_delta / gpu_info->processes_count) / 1000000000.0;
  max_freq_hz = gpu_info->dynamic_info.gpu_clock_speed_max * 1000000;
  utilisation_rate = (unsigned int)((((double)gfx_total_process_cycles) / (((double)max_freq_hz) * avg_delta_secs * ec)) * 100);
  utilisation_rate = utilisation_rate > 100 ? 100 : utilisation_rate;

  SET_GPUINFO_DYNAMIC(&gpu_info->dynamic_info, gpu_util_rate, utilisation_rate);
}

void gpuinfo_add_extra_clock(struct gpuinfo_dynamic_info *dynamic_info, const char *name, unsigned int speed_mhz,
                             bool secondary) {
  // The count lives as long as the valid bit does, so the RESET_ALL every
  // vendor does at the start of a refresh empties the array as well.
  if (!IS_VALID(gpuinfo_extra_clocks_valid, dynamic_info->valid))
    dynamic_info->extra_clock_count = 0;

  if (dynamic_info->extra_clock_count >= MAX_EXTRA_CLOCK_DOMAINS)
    return;

  struct gpuinfo_extra_clock *clock = &dynamic_info->extra_clocks[dynamic_info->extra_clock_count];
  snprintf(clock->name, sizeof(clock->name), "%s", name);
  clock->speed = speed_mhz;
  clock->secondary = secondary;

  dynamic_info->extra_clock_count++;
  SET_VALID(gpuinfo_extra_clocks_valid, dynamic_info->valid);
}
