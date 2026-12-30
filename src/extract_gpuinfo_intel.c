/*
 *
 * Copyright (C) 2022 Maxime Schmitt <maxime.schmitt91@gmail.com>
 *
 * This file is part of Nvtop and adapted from igt-gpu-tools from Intel Corporation.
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

#include "nvtop/device_discovery.h"
#include "nvtop/extract_gpuinfo_common.h"
#include "nvtop/extract_processinfo_fdinfo.h"
#include "nvtop/time.h"

#include "extract_gpuinfo_intel.h"

#include <assert.h>
#include <ctype.h>
#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <inttypes.h>
#include <limits.h>
#include <linux/perf_event.h>
#include <sched.h>
#include <stdio.h>
#include <string.h>
#include <sys/ioctl.h>
#include <sys/syscall.h>
#include <unistd.h>
#include <uthash.h>

static bool gpuinfo_intel_init(void);
static void gpuinfo_intel_shutdown(void);
static const char *gpuinfo_intel_last_error_string(void);
static bool gpuinfo_intel_get_device_handles(struct list_head *devices, unsigned *count);
static void gpuinfo_intel_populate_static_info(struct gpu_info *_gpu_info);
static void gpuinfo_intel_refresh_dynamic_info(struct gpu_info *_gpu_info);
static void gpuinfo_intel_get_running_processes(struct gpu_info *_gpu_info);
static void gpuinfo_intel_set_monitored(struct gpu_info *_gpu_info, bool monitored);
static void gpuinfo_intel_start_pacing(struct gpu_info *_gpu_info, nvtop_time start);
static void clear_process_cache(struct intel_process_info_cache **cache);

// State of gpu_info_intel.perf_event_fd: a non-negative value is an open fd,
// a negative value means no perf event is open
#define PERF_EVENT_FD_NOT_OPENED (-1)
#define PERF_EVENT_FD_UNAVAILABLE (-2)

static long perf_event_open(struct perf_event_attr *hw_event, pid_t pid, int cpu, int group_fd, unsigned long flags) {
  return syscall(SYS_perf_event_open, hw_event, pid, cpu, group_fd, flags);
}

bool gpuinfo_intel_open_perf_event(uint32_t type, uint64_t config, int *fd) {
  struct perf_event_attr attr = {
      .type = type,
      .size = sizeof(attr),
      .config = config,
      .disabled = 1,
  };

  // Use the currently active CPU, which is guaranteed to be active
  *fd = perf_event_open(&attr, -1, sched_getcpu(), -1, 0);
  if (*fd < 0)
    return false;

  return true;
}

bool gpuinfo_intel_pmu_type(const char *pmu_name, uint32_t *type) {
  char type_path[128];
  snprintf(type_path, sizeof(type_path), "/sys/bus/event_source/devices/%s/type", pmu_name);
  FILE *type_file = fopen(type_path, "r");
  if (!type_file)
    return false;
  bool ok = fscanf(type_file, "%" SCNu32, type) == 1;
  fclose(type_file);
  return ok;
}

void gpuinfo_intel_pmu_name(bool xe, const char *pdev, char *pmu_name, size_t len) {
  snprintf(pmu_name, len, xe ? "xe_%s" : "i915_%s", pdev);
  for (char *ch = pmu_name; *ch; ++ch) {
    if (*ch == ':')
      *ch = '_';
  }
}

// The sysfs event description names the config field after the driver that
// emits it: xe (drivers/gpu/drm/xe/xe_pmu.c) writes "event=0x.." while i915
// (drivers/gpu/drm/i915/i915_pmu.c) writes "config=0x..". Accept either key.
static bool measure_perf_event_by_name(const char *pmu_name, const char *event_name, int *fd) {
  char type_path[128];
  FILE *type_file;
  uint32_t type;
  uint64_t config = 0;

  if (!gpuinfo_intel_pmu_type(pmu_name, &type))
    return false;

  snprintf(type_path, sizeof(type_path), "/sys/bus/event_source/devices/%s/events/%s", pmu_name, event_name);
  type_file = fopen(type_path, "r");
  if (!type_file)
    return false;
  // Accept either "event=0x.." (xe) or "config=0x.." (i915)
  char key[16];
  if (fscanf(type_file, "%15[^=]=0x%" SCNx64, key, &config) != 2 ||
      (strcmp(key, "event") != 0 && strcmp(key, "config") != 0)) {
    fclose(type_file);
    return false;
  }
  fclose(type_file);

  return gpuinfo_intel_open_perf_event(type, config, fd);
}

static bool get_perf_event_by_gpu_info(const struct gpu_info_intel *gpu_info, const char *event_name, int *fd) {
  char pmu_name[32];
  gpuinfo_intel_pmu_name(gpu_info->driver == DRIVER_XE, gpu_info->base.pdev, pmu_name, sizeof(pmu_name));
  if (measure_perf_event_by_name(pmu_name, event_name, fd))
    return true;
  // Devices with more than one GT expose per-GT event names (e.g. actual-frequency-gt0)
  char gt_event_name[64];
  snprintf(gt_event_name, sizeof(gt_event_name), "%s-gt0", event_name);
  return measure_perf_event_by_name(pmu_name, gt_event_name, fd);
}

struct gpu_vendor gpu_vendor_intel = {
    .init = gpuinfo_intel_init,
    .shutdown = gpuinfo_intel_shutdown,
    .last_error_string = gpuinfo_intel_last_error_string,
    .get_device_handles = gpuinfo_intel_get_device_handles,
    .populate_static_info = gpuinfo_intel_populate_static_info,
    .refresh_dynamic_info = gpuinfo_intel_refresh_dynamic_info,
    .refresh_running_processes = gpuinfo_intel_get_running_processes,
    .set_monitored = gpuinfo_intel_set_monitored,
    .start_pacing = gpuinfo_intel_start_pacing,
    .name = "Intel",
};

unsigned intel_gpu_count;
static struct gpu_info_intel *gpu_infos;

#define STRINGIFY(x) STRINGIFY_HELPER_(x)
#define STRINGIFY_HELPER_(x) #x

#define VENDOR_INTEL 0x8086
#define VENDOR_INTEL_STR STRINGIFY(VENDOR_INTEL)
// The integrated Intel GPU is always this device
// Discrete GPU are others
#define INTEGRATED_I915_GPU_PCI_ID "0000:00:02.0"

__attribute__((constructor)) static void init_extract_gpuinfo_intel(void) { register_gpu_vendor(&gpu_vendor_intel); }

bool gpuinfo_intel_init(void) { return true; }
void gpuinfo_intel_shutdown(void) {
  for (unsigned i = 0; i < intel_gpu_count; ++i) {
    struct gpu_info_intel *current = &gpu_infos[i];
    if (current->card_fd)
      close(current->card_fd);
    if (current->sysfs_fd >= 0)
      close(current->sysfs_fd);
    if (current->perf_event_fd >= 0) {
      ioctl(current->perf_event_fd, PERF_EVENT_IOC_DISABLE, 0);
      close(current->perf_event_fd);
    }
    gpuinfo_intel_xe_close_fn_pmu(current);
    gpuinfo_intel_xe_free_sriov(current);
    // A VF folded into its PF is in no device list, which frees the processes
    if (current->sriov_pf) {
      free(current->base.processes);
      current->base.processes = NULL;
    }
    free(current->retained_processes);
    nvtop_device_unref(current->card_device);
    nvtop_device_unref(current->driver_device);
  }
}

const char *gpuinfo_intel_last_error_string(void) { return "Err"; }

static bool parse_drm_fdinfo_intel(struct gpu_info *info, FILE *fdinfo_file, struct gpu_process *process_info) {
  struct gpu_info_intel *gpu_info = container_of(info, struct gpu_info_intel, base);
  switch (gpu_info->driver) {
  case DRIVER_I915:
    return parse_drm_fdinfo_intel_i915(info, fdinfo_file, process_info);
  case DRIVER_XE:
    return parse_drm_fdinfo_intel_xe(info, fdinfo_file, process_info);
  }
  return false;
}

static void add_intel_cards(struct nvtop_device *dev, struct list_head *devices, unsigned *count) {
  struct nvtop_device *parent;
  if (nvtop_device_get_parent(dev, &parent) < 0)
    return;
  // Consider Intel cards using the i915 or xe driver. Do not rely on the
  // "enable" sysfs attribute: it exposes the PCI enable count
  // (pci_dev.enable_cnt), not a boolean. It can be greater than one, and xe
  // can drop it to zero during D3cold runtime suspend while the driver stays
  // bound.
  const char *vendor, *driver;
  if (nvtop_device_get_sysattr_value(parent, "vendor", &vendor) < 0 || strcmp(vendor, VENDOR_INTEL_STR))
    return;
  if (nvtop_device_get_driver(parent, &driver) < 0 || (strcmp(driver, "i915") && strcmp(driver, "xe")))
    return;

  struct gpu_info_intel *thisGPU = &gpu_infos[intel_gpu_count++];
  thisGPU->base.vendor = &gpu_vendor_intel;
  thisGPU->driver = !strcmp(driver, "xe") ? DRIVER_XE : DRIVER_I915;
  thisGPU->card_device = nvtop_device_ref(dev);
  thisGPU->driver_device = nvtop_device_ref(parent);
  thisGPU->hwmon_device = nvtop_device_get_hwmon(thisGPU->driver_device);
  thisGPU->perf_event_fd = PERF_EVENT_FD_NOT_OPENED;
  const char *pci_syspath;
  thisGPU->sysfs_fd = nvtop_device_get_syspath(thisGPU->driver_device, &pci_syspath) >= 0
                          ? open(pci_syspath, O_RDONLY | O_DIRECTORY | O_CLOEXEC)
                          : -1;

  const char *devname = NULL;
  if (nvtop_device_get_devname(thisGPU->card_device, &devname) >= 0)
    thisGPU->card_fd = open(devname, O_WRONLY);

  const char *pdev_val;
  int retval = nvtop_device_get_property_value(thisGPU->driver_device, "PCI_SLOT_NAME", &pdev_val);
  assert(retval >= 0 && pdev_val != NULL && "Could not retrieve device PCI slot name");
  strncpy(thisGPU->base.pdev, pdev_val, PDEV_LEN);
  if (thisGPU->driver == DRIVER_XE)
    gpuinfo_intel_xe_detect_sriov(thisGPU);
  list_add_tail(&thisGPU->base.list, devices);
  // Register a fdinfo callback for this GPU
  processinfo_register_fdinfo_callback(parse_drm_fdinfo_intel, &thisGPU->base, devname);
  (*count)++;
}

void gpuinfo_intel_add_process_memory(struct gpu_process *process_info, unsigned long long bytes) {
  if (GPUINFO_PROCESS_FIELD_VALID(process_info, gpu_memory_usage)) {
    if (bytes > ULLONG_MAX - process_info->gpu_memory_usage)
      return;
    bytes += process_info->gpu_memory_usage;
  }
  SET_GPUINFO_PROCESS(process_info, gpu_memory_usage, bytes);
}

void gpuinfo_intel_add_process_shared_memory(struct gpu_process *process_info, unsigned long long bytes) {
  if (GPUINFO_PROCESS_FIELD_VALID(process_info, gpu_memory_shared)) {
    if (bytes > ULLONG_MAX - process_info->gpu_memory_shared)
      return;
    bytes += process_info->gpu_memory_shared;
  }
  SET_GPUINFO_PROCESS(process_info, gpu_memory_shared, bytes);
}

// A VF that xe drives on the host is listed under its PF rather than as a
// device of its own: it leaves the device list, and its PF refreshes it and
// lists its processes. The callback of its fdinfo stays its own, as the
// fdinfo sweep merges the clients of a process on a device into one entry.
static void link_sriov_vfs(unsigned *count) {
  for (unsigned i = 0; i < intel_gpu_count; ++i) {
    struct gpu_info_intel *vf = &gpu_infos[i];
    if (!vf->sriov_vf_index)
      continue;
    for (unsigned k = 0; k < intel_gpu_count; ++k) {
      struct gpu_info_intel *pf = &gpu_infos[k];
      if (pf->driver != DRIVER_XE || vf->sriov_vf_index >= pf->base.sriov_function_count ||
          strcmp(pf->base.pdev, vf->sriov_pf_pdev))
        continue;
      list_del(&vf->base.list);
      INIT_LIST_HEAD(&vf->base.list);
      (*count)--;
      vf->sriov_pf = pf;
      pf->sriov_host_vfs[vf->sriov_vf_index - 1] = vf;
      break;
    }
  }
}

bool gpuinfo_intel_get_device_handles(struct list_head *devices_list, unsigned *count) {
  *count = 0;
  nvtop_device_enumerator *enumerator;
  if (nvtop_enumerator_new(&enumerator) < 0)
    return false;

  if (nvtop_device_enumerator_add_match_subsystem(enumerator, "drm", true) < 0)
    return false;

  if (nvtop_device_enumerator_add_match_property(enumerator, "DEVNAME", "/dev/dri/*") < 0)
    return false;

  unsigned num_devices = 0;
  for (nvtop_device *device = nvtop_enumerator_get_device_first(enumerator); device;
       device = nvtop_enumerator_get_device_next(enumerator)) {
    num_devices++;
  }

  gpu_infos = calloc(num_devices, sizeof(*gpu_infos));
  if (!gpu_infos)
    return false;

  for (nvtop_device *device = nvtop_enumerator_get_device_first(enumerator); device;
       device = nvtop_enumerator_get_device_next(enumerator)) {
    num_devices++;
    const char *devname;
    if (nvtop_device_get_devname(device, &devname) < 0)
      continue;
    if (strstr(devname, "/dev/dri/card")) {
      add_intel_cards(device, devices_list, count);
    }
  }

  nvtop_enumerator_unref(enumerator);
  link_sriov_vfs(count);
  return true;
}

// Parse a non-negative integer hwmon attribute, rejecting empty, negative,
// trailing-garbage, or out-of-range values
static bool read_hwmon_u64(nvtop_device *hwmon, const char *attribute, uint64_t *value) {
  const char *raw;
  if (nvtop_device_get_sysattr_value(hwmon, attribute, &raw) < 0 || !raw)
    return false;
  while (isspace((unsigned char)*raw))
    ++raw;
  if (!isdigit((unsigned char)*raw))
    return false;
  errno = 0;
  char *end = NULL;
  uintmax_t parsed = strtoumax(raw, &end, 10);
  while (*end && isspace((unsigned char)*end))
    ++end;
  if (end == raw || *end != '\0' || errno == ERANGE || parsed > UINT64_MAX)
    return false;
  *value = (uint64_t)parsed;
  return true;
}

static bool read_hwmon_uint(nvtop_device *hwmon, const char *attribute, unsigned *value) {
  uint64_t parsed;
  if (!read_hwmon_u64(hwmon, attribute, &parsed) || parsed > UINT_MAX)
    return false;
  *value = (unsigned)parsed;
  return true;
}

// hwmon temperatures are in millidegrees Celsius
static bool read_hwmon_temp(nvtop_device *hwmon, unsigned sensor, const char *attribute, unsigned *celsius) {
  char name[32];
  const char *value;
  snprintf(name, sizeof(name), "temp%u_%s", sensor, attribute);
  if (nvtop_device_get_sysattr_value(hwmon, name, &value) < 0)
    return false;
  *celsius = strtoul(value, NULL, 10) / 1000;
  return true;
}

// Xe exposes up to three fan channels. Report the first channel with a
// measured fan speed, or the first channel with a PWM duty reading if none has
// a speed sensor. A channel's max RPM belongs to that same fan channel.
#define INTEL_MAX_FAN_CHANNELS 3
static void refresh_hwmon_fan_speed(nvtop_device *hwmon, struct gpuinfo_dynamic_info *dynamic_info) {
  for (unsigned channel = 1; channel <= INTEL_MAX_FAN_CHANNELS; ++channel) {
    char attribute[32];
    unsigned fan_rpm, fan_max;
    snprintf(attribute, sizeof(attribute), "fan%u_input", channel);
    if (!read_hwmon_uint(hwmon, attribute, &fan_rpm))
      continue;
    SET_GPUINFO_DYNAMIC(dynamic_info, fan_rpm, fan_rpm);
    snprintf(attribute, sizeof(attribute), "fan%u_max", channel);
    if (read_hwmon_uint(hwmon, attribute, &fan_max) && fan_max > 0) {
      uint64_t fan_speed = (uint64_t)fan_rpm * 100 / fan_max;
      SET_GPUINFO_DYNAMIC(dynamic_info, fan_speed, fan_speed > 100 ? 100 : (unsigned)fan_speed);
    }
    return;
  }
  for (unsigned channel = 1; channel <= INTEL_MAX_FAN_CHANNELS; ++channel) {
    char attribute[32];
    unsigned pwm;
    snprintf(attribute, sizeof(attribute), "pwm%u", channel);
    if (!read_hwmon_uint(hwmon, attribute, &pwm))
      continue;
    if (pwm > 255)
      pwm = 255;
    SET_GPUINFO_DYNAMIC(dynamic_info, fan_speed, (pwm * 100 + 127) / 255);
    return;
  }
}

// Xe memory max frequency is exposed per tile (up to two tiles per device).
// PVC uses memory/freq0/max_freq; Crescent Island uses memory/max_freq. Report
// the maximum valid value across tiles.
static bool read_xe_mem_max_freq(nvtop_device *device, unsigned *max_freq) {
  bool found = false;
  unsigned best = 0;
  for (unsigned tile = 0; tile < 2; ++tile) {
    char attribute[64];
    unsigned value;
    snprintf(attribute, sizeof(attribute), "tile%u/memory/freq0/max_freq", tile);
    if (!read_hwmon_uint(device, attribute, &value) || value == 0) {
      snprintf(attribute, sizeof(attribute), "tile%u/memory/max_freq", tile);
      if (!read_hwmon_uint(device, attribute, &value) || value == 0)
        continue;
    }
    if (!found || value > best)
      best = value;
    found = true;
  }
  if (found)
    *max_freq = best;
  return found;
}

// The xe driver numbers its sensors (temp2 = pkg, temp3 = vram, temp6+ = vram_ch_<n>) and
// hides the ones a GPU lacks, so match the labels rather than the numbers. i915 only has
// an unlabeled temp1 package sensor.
static void find_hwmon_temp_sensors(struct gpu_info_intel *gpu_info) {
  gpu_info->gpu_temp_sensor = gpu_info->driver == DRIVER_XE ? 2 : 1;
  gpu_info->mem_temp_sensor_count = 0;
  if (gpu_info->driver != DRIVER_XE || !gpu_info->hwmon_device)
    return;
  for (unsigned sensor = 1; sensor <= 32; ++sensor) {
    char name[32];
    const char *label;
    snprintf(name, sizeof(name), "temp%u_label", sensor);
    if (nvtop_device_get_sysattr_value(gpu_info->hwmon_device, name, &label) < 0)
      continue;
    if (!strcmp(label, "pkg"))
      gpu_info->gpu_temp_sensor = sensor;
    else if ((!strcmp(label, "vram") || !strncmp(label, "vram_ch_", 8)) &&
             gpu_info->mem_temp_sensor_count < INTEL_MAX_MEM_TEMP_SENSORS)
      gpu_info->mem_temp_sensors[gpu_info->mem_temp_sensor_count++] = sensor;
  }
}

// The hottest of the device memory sensors
static bool read_hwmon_mem_temp(const struct gpu_info_intel *gpu_info, nvtop_device *hwmon, unsigned *celsius) {
  bool valid = false;
  for (unsigned i = 0; i < gpu_info->mem_temp_sensor_count; ++i) {
    unsigned temp;
    if (read_hwmon_temp(hwmon, gpu_info->mem_temp_sensors[i], "input", &temp) && temp > 0 &&
        (!valid || temp > *celsius)) {
      *celsius = temp;
      valid = true;
    }
  }
  return valid;
}

void gpuinfo_intel_populate_static_info(struct gpu_info *_gpu_info) {
  struct gpu_info_intel *gpu_info = container_of(_gpu_info, struct gpu_info_intel, base);
  struct gpuinfo_static_info *static_info = &gpu_info->base.static_info;
  const char *dev_name;

  static_info->integrated_graphics = false;
  static_info->encode_decode_shared = true;
  static_info->memory_shared_with_host = false;
  RESET_ALL(static_info->valid);

  if (nvtop_device_get_property_value(gpu_info->driver_device, "ID_MODEL_FROM_DATABASE", &dev_name) >= 0) {
    snprintf(static_info->device_name, sizeof(static_info->device_name), "%s", dev_name);
    SET_VALID(gpuinfo_device_name_valid, static_info->valid);
    for (size_t idx = 0; idx < sizeof(static_info->device_name) && static_info->device_name[idx] != '\0'; ++idx) {
      if (static_info->device_name[idx] == '[')
        static_info->device_name[idx] = '(';
      if (static_info->device_name[idx] == ']')
        static_info->device_name[idx] = ')';
    }
  }

  // Mark integrated GPUs. The driver's memory regions are authoritative: a
  // device passed through to a VM or exposed as an SR-IOV function has a
  // different PCI address. Fall back to the conventional address only when
  // the region query is unavailable.
  bool pci_integrated = strcmp(gpu_info->base.pdev, INTEGRATED_I915_GPU_PCI_ID) == 0;
  int has_device_memory = gpu_info->driver == DRIVER_XE ? gpuinfo_intel_xe_has_device_memory(gpu_info)
                                                        : gpuinfo_intel_i915_has_device_memory(gpu_info);
  bool integrated = has_device_memory == 0 || (has_device_memory < 0 && pci_integrated);
  static_info->integrated_graphics = integrated;
  // A device without a VRAM region allocates from system memory.
  static_info->memory_shared_with_host = integrated;

  nvtop_pcie_link max_link_characteristics;
  int ret = nvtop_device_maximum_pcie_link(gpu_info->driver_device, &max_link_characteristics);
  if (ret >= 0) {
    // Some cards report PCIe GEN 1@ 1x, attempt to detect this and get the card's bridge link speeds
    gpu_info->bridge_device = gpu_info->driver_device;
    struct nvtop_device *parent;
    const char *vendor, *class;
    unsigned attempts = 0;
    while (ret >= 0 && static_info->integrated_graphics == false &&
           // check likely incorrect speed
           max_link_characteristics.width == 1 && max_link_characteristics.speed == 2 &&
           // check vendor
           nvtop_device_get_sysattr_value(gpu_info->bridge_device, "vendor", &vendor) == 0 &&
           strcmp(vendor, VENDOR_INTEL_STR) == 0 &&
           // check class is either VGA or (non-host) PCI Bridge
           nvtop_device_get_sysattr_value(gpu_info->bridge_device, "class", &class) == 0 &&
           (strcmp(class, "0x030000") == 0 || strcmp(class, "0x060400") == 0) &&
           // don't go more than 2 levels up
           attempts++ < 2) {
      ret = nvtop_device_get_parent(gpu_info->bridge_device, &parent);
      if (ret >= 0 && nvtop_device_maximum_pcie_link(parent, &max_link_characteristics) >= 0) {
        gpu_info->bridge_device = parent;
      }
    }
    SET_GPUINFO_STATIC(static_info, max_pcie_link_width, max_link_characteristics.width);
    unsigned pcieGen = nvtop_pcie_gen_from_link_speed(max_link_characteristics.speed);
    SET_GPUINFO_STATIC(static_info, max_pcie_gen, pcieGen);
  }

  // Temperature sensors and their limits, which xe exposes since Linux 7.0 on Battlemage
  // (and Crescent Island, which has no package temperature to compare them against).
  // The slowdown threshold is the package max, the lower of its upper limits in the hwmon
  // ABI, or else crit; the shutdown one is emergency. xe only has a max limit on the
  // package sensor, so the memory compares against its crit limit.
  find_hwmon_temp_sensors(gpu_info);
  static_info->mem_temp_sensor = false;
  if (gpu_info->hwmon_device) {
    unsigned temp;
    if ((read_hwmon_temp(gpu_info->hwmon_device, gpu_info->gpu_temp_sensor, "max", &temp) && temp > 0) ||
        (read_hwmon_temp(gpu_info->hwmon_device, gpu_info->gpu_temp_sensor, "crit", &temp) && temp > 0))
      SET_GPUINFO_STATIC(static_info, temperature_slowdown_threshold, temp);
    if (read_hwmon_temp(gpu_info->hwmon_device, gpu_info->gpu_temp_sensor, "emergency", &temp) && temp > 0)
      SET_GPUINFO_STATIC(static_info, temperature_shutdown_threshold, temp);

    static_info->mem_temp_sensor = read_hwmon_mem_temp(gpu_info, gpu_info->hwmon_device, &temp);
    // Every memory sensor shares the same limit
    for (unsigned i = 0; static_info->mem_temp_sensor && i < gpu_info->mem_temp_sensor_count; ++i) {
      if (read_hwmon_temp(gpu_info->hwmon_device, gpu_info->mem_temp_sensors[i], "crit", &temp) && temp > 0) {
        SET_GPUINFO_STATIC(static_info, temperature_mem_max_threshold, temp);
        break;
      }
    }
  }

  // The VFs listed under this PF are no devices: the core does not fill them in.
  // Their fdinfo parsing needs to know where their memory lives.
  for (unsigned fn = 1; fn < gpu_info->base.sriov_function_count; ++fn) {
    if (gpu_info->sriov_host_vfs[fn - 1])
      gpuinfo_intel_populate_static_info(&gpu_info->sriov_host_vfs[fn - 1]->base);
  }
}

// The link of a card is read from its bridge when it has one. Reading it does not wake the card up.
static void refresh_pcie_link(struct gpu_info_intel *gpu_info) {
  if (gpu_info->base.static_info.integrated_graphics)
    return;
  nvtop_pcie_link curr_link_characteristics;
  if (nvtop_device_current_pcie_link(gpu_info->bridge_device ? gpu_info->bridge_device : gpu_info->driver_device,
                                     &curr_link_characteristics) >= 0) {
    SET_GPUINFO_DYNAMIC(&gpu_info->base.dynamic_info, pcie_link_width, curr_link_characteristics.width);
    unsigned pcieGen = nvtop_pcie_gen_from_link_speed(curr_link_characteristics.speed);
    SET_GPUINFO_DYNAMIC(&gpu_info->base.dynamic_info, pcie_link_gen, pcieGen);
  }
}

// Host availability changes independently of the GPU. Read it even when the
// device is left alone, and discard capacity derived from an older sample.
static void refresh_shared_memory(struct gpu_info_intel *gpu_info) {
  struct gpuinfo_dynamic_info *dynamic_info = &gpu_info->base.dynamic_info;
  RESET_GPUINFO_DYNAMIC(dynamic_info, total_memory);
  RESET_GPUINFO_DYNAMIC(dynamic_info, used_memory);
  RESET_GPUINFO_DYNAMIC(dynamic_info, free_memory);
  RESET_GPUINFO_DYNAMIC(dynamic_info, mem_util_rate);
  gpuinfo_refresh_system_memory(dynamic_info);
}

// Keep the last known limits, but leave sensor readings and memory residency
// unknown. Allocations can change between samples, and D3cold suspend itself
// evicts VRAM. Only a confirmed suspended device is known to be idle.
static void refresh_sleeping_dynamic_info(struct gpu_info_intel *gpu_info) {
  struct gpuinfo_dynamic_info *dynamic_info = &gpu_info->base.dynamic_info;
  struct gpuinfo_dynamic_info last = *dynamic_info;
  // Clear values too: no stale sensor readings or clock domains survive the transition.
  memset(dynamic_info, 0, sizeof(*dynamic_info));
#define KEEP_LAST(field)                                                                                               \
  if (GPUINFO_DYNAMIC_FIELD_VALID(&last, field))                                                                       \
  SET_GPUINFO_DYNAMIC(dynamic_info, field, last.field)
  KEEP_LAST(gpu_clock_speed_max);
  KEEP_LAST(mem_clock_speed_max);
  KEEP_LAST(power_draw_max);
  if (!gpu_info->base.static_info.memory_shared_with_host) {
    KEEP_LAST(total_memory);
  }
#undef KEEP_LAST
  if (gpu_info->base.runtime_state == gpu_runtime_state_suspended) {
    SET_GPUINFO_DYNAMIC(dynamic_info, gpu_util_rate, 0);
    SET_GPUINFO_DYNAMIC(dynamic_info, encoder_rate, 0);
    SET_GPUINFO_DYNAMIC(dynamic_info, decoder_rate, 0);
  }
  gpu_info->base.gpu_util_rate_measured = gpu_info->base.runtime_state == gpu_runtime_state_suspended;
  gpuinfo_intel_xe_invalidate_sriov_load(gpu_info);
  if (gpu_info->base.static_info.memory_shared_with_host)
    refresh_shared_memory(gpu_info);
  refresh_pcie_link(gpu_info);
}

void gpuinfo_intel_refresh_dynamic_info(struct gpu_info *_gpu_info) {
  struct gpu_info_intel *gpu_info = container_of(_gpu_info, struct gpu_info_intel, base);
  struct gpuinfo_static_info *static_info = &gpu_info->base.static_info;
  struct gpuinfo_dynamic_info *dynamic_info = &gpu_info->base.dynamic_info;
  bool is_xe = gpu_info->driver == DRIVER_XE;

  // Every read of the device restarts its autosuspend delay (typically 1 s), so refreshing
  // more often than that would keep an idle device awake for good. Once it is idle, leave it
  // alone until it had the time to suspend, keeping the values read last, and leave a
  // suspended device alone. xe tells an idle GT by a zero clock (RC6), and fdinfo tells busy
  // clients; nothing tells an idle i915 device, which is read as busy. The first read after
  // startup or a wake-up has nothing to compare with: the next read must still happen.
  nvtop_time now;
  nvtop_get_current_time(&now);
  unsigned hints = 0;
  if (!gpu_info->runtime_pm.last_read_complete)
    hints = device_pm_need_sample;
  else if (!is_xe || !gpu_info->runtime_pm.idle_at_last_read)
    hints = device_pm_busy;
  enum device_pm_state state;
  enum device_pm_decision decision = device_pm_pace(&gpu_info->pacing, gpu_info->sysfs_fd, now, hints, &state);
  gpu_info->base.runtime_state = state == device_pm_suspended    ? gpu_runtime_state_suspended
                                 : state == device_pm_suspending ? gpu_runtime_state_suspending
                                                                 : gpu_runtime_state_running;
  gpu_info->reads_paused = decision == device_pm_pause;
  if (decision == device_pm_asleep) {
    gpu_info->base.device_reads_skipped = true;
    gpu_info->runtime_pm.idle_at_last_read = false;
    gpu_info->runtime_pm.have_baseline = false;
    gpu_info->runtime_pm.last_read_complete = false;
    // Discard the fdinfo baselines: suspend can reset the counters, and the
    // next sample then has nothing valid to compare with
    clear_process_cache(&gpu_info->last_update_process_cache);
    clear_process_cache(&gpu_info->current_update_process_cache);
    gpu_info->runtime_pm.reset_samples = true;
    refresh_sleeping_dynamic_info(gpu_info);
    return;
  }
  if (decision == device_pm_pause) {
    gpu_info->base.device_reads_skipped = true;
    gpu_info->base.gpu_util_rate_measured = true;
    if (static_info->memory_shared_with_host)
      refresh_shared_memory(gpu_info);
    return;
  }
  gpu_info->base.device_reads_skipped = false;
  gpu_info->base.gpu_util_rate_measured = false;
  gpu_info->runtime_pm.clients_active = false;
  bool had_baseline = gpu_info->runtime_pm.have_baseline && !gpu_info->runtime_pm.reset_samples;
  if (gpu_info->runtime_pm.reset_samples) {
    memset(&gpu_info->energy, 0, sizeof(gpu_info->energy));
    gpu_info->xe_fn_pmu.have_prev = false;
    gpu_info->xe_fn_pmu.prev_interval = 0;
    gpu_info->runtime_pm.reset_samples = false;
  }

  // Not on xe: an open gt-actual-frequency event holds GT forcewake for as long
  // as it exists (xe_pmu.c), so the GT never enters RC6. The sysfs act_freq read
  // below gives the same value without that.
  if (!is_xe && gpu_info->perf_event_fd == PERF_EVENT_FD_NOT_OPENED) {
    if (get_perf_event_by_gpu_info(gpu_info, "actual-frequency",
                                   &gpu_info->perf_event_fd)) {
      ioctl(gpu_info->perf_event_fd, PERF_EVENT_IOC_RESET, 0);
      ioctl(gpu_info->perf_event_fd, PERF_EVENT_IOC_ENABLE, 0);
    } else {
      gpu_info->perf_event_fd = PERF_EVENT_FD_UNAVAILABLE;
    }
  }

  RESET_ALL(dynamic_info->valid);

  // We are creating new devices because the device_get_sysattr_value caches its queries
  const char *syspath;
  nvtop_device *card_dev_noncached = NULL;
  if (nvtop_device_get_syspath(gpu_info->card_device, &syspath) >= 0)
    nvtop_device_new_from_syspath(&card_dev_noncached, syspath);
  nvtop_device *driver_dev_noncached = NULL;
  if (nvtop_device_get_syspath(gpu_info->driver_device, &syspath) >= 0)
    nvtop_device_new_from_syspath(&driver_dev_noncached, syspath);
  nvtop_device *hwmon_dev_noncached = NULL;
  if (gpu_info->hwmon_device) {
    if (nvtop_device_get_syspath(gpu_info->hwmon_device, &syspath) >= 0)
      nvtop_device_new_from_syspath(&hwmon_dev_noncached, syspath);
  }

  nvtop_device *clock_device = is_xe ? driver_dev_noncached : card_dev_noncached;
  // GPU clock
  if (gpu_info->perf_event_fd >= 0) {
    ioctl(gpu_info->perf_event_fd, PERF_EVENT_IOC_DISABLE, 0);
    uint64_t actual_freq = 0;
    // A zero reading means the GT reported no frequency this cycle, so leave the
    // field invalid and let the sysfs fallback below handle it
    if (read(gpu_info->perf_event_fd, &actual_freq, sizeof(actual_freq)) == sizeof(actual_freq) && actual_freq > 0) {
      SET_GPUINFO_DYNAMIC(dynamic_info, gpu_clock_speed, actual_freq);
    }
    ioctl(gpu_info->perf_event_fd, PERF_EVENT_IOC_RESET, 0);
    ioctl(gpu_info->perf_event_fd, PERF_EVENT_IOC_ENABLE, 0);
  }
  if (!GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, gpu_clock_speed)) {
    // xe: act_freq is the actual frequency, 0 while the GT is in RC6
    const char *gt_freq;
    const char *gt_freq_sysattr = is_xe ? "tile0/gt0/freq0/act_freq" : "gt_cur_freq_mhz";
    if (nvtop_device_get_sysattr_value(clock_device, gt_freq_sysattr, &gt_freq) >= 0) {
      unsigned val = strtoul(gt_freq, NULL, 10);
      SET_GPUINFO_DYNAMIC(dynamic_info, gpu_clock_speed, val);
    }
  }
  // xe reports a zero clock while the GT is in RC6. Without an earlier sample,
  // this read cannot report power or usage: read again before leaving the device alone.
  gpu_info->runtime_pm.idle_at_last_read = had_baseline && is_xe &&
                                           GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, gpu_clock_speed) &&
                                           dynamic_info->gpu_clock_speed == 0;
  const char *gt_max_freq;
  const char *gt_max_freq_sysattr = is_xe ? "tile0/gt0/freq0/max_freq" : "gt_max_freq_mhz";
  if (nvtop_device_get_sysattr_value(clock_device, gt_max_freq_sysattr, &gt_max_freq) >= 0) {
    unsigned val = strtoul(gt_max_freq, NULL, 10);
    SET_GPUINFO_DYNAMIC(dynamic_info, gpu_clock_speed_max, val);
  }
  // GPU memory clock
  // Intel only exposes the maximum memory frequency, so report it as such
  if (is_xe) {
    unsigned val;
    if (read_xe_mem_max_freq(clock_device, &val))
      SET_GPUINFO_DYNAMIC(dynamic_info, mem_clock_speed_max, val);
  } else {
    const char *mem_max_freq;
    if (nvtop_device_get_sysattr_value(clock_device, "gt/gt0/mem_RP0_freq_mhz", &mem_max_freq) >= 0) {
      unsigned val = strtoul(mem_max_freq, NULL, 10);
      SET_GPUINFO_DYNAMIC(dynamic_info, mem_clock_speed_max, val);
    }
  }

  refresh_pcie_link(gpu_info);

  if (hwmon_dev_noncached) {
    refresh_hwmon_fan_speed(hwmon_dev_noncached, dynamic_info);

    unsigned temp;
    if (read_hwmon_temp(hwmon_dev_noncached, gpu_info->gpu_temp_sensor, "input", &temp))
      SET_GPUINFO_DYNAMIC(dynamic_info, gpu_temp, temp);
    if (static_info->mem_temp_sensor && read_hwmon_mem_temp(gpu_info, hwmon_dev_noncached, &temp))
      SET_GPUINFO_DYNAMIC(dynamic_info, mem_temp, temp);

    // power1 is for i915 and `card` on supported cards on xe, power2 is `pkg` on xe.
    // Cards without power*_max (e.g. some Battlemage) expose the configured cap
    // instead, then the firmware default/maximum PL2, then power*_crit.
    static const char *const power_limit_attrs[2][5] = {
        {"power1_max", "power1_cap", "power1_cap_max", "power1_crit", "power1_rated_max"},
        {"power2_max", "power2_cap", "power2_cap_max", "power2_crit", "power2_rated_max"},
    };
    unsigned power_limit = 0;
    bool have_power_limit = false;
    for (unsigned channel = 0; channel < (is_xe ? 2 : 1) && !have_power_limit; ++channel) {
      for (unsigned attr = 0; attr < 5; ++attr) {
        if (read_hwmon_uint(hwmon_dev_noncached, power_limit_attrs[channel][attr], &power_limit) && power_limit > 0) {
          have_power_limit = true;
          break;
        }
      }
    }
    if (have_power_limit)
      SET_GPUINFO_DYNAMIC(dynamic_info, power_draw_max, power_limit / 1000);

    // energy1 is for i915 and `card` on supported cards on xe, energy2 is `pkg` on xe.
    // Prefer a nonzero sample, but keep a valid zero when no such sample exists.
    bool have_energy = false;
    uint64_t energy_uj = 0;
    unsigned energy_channel = 0;
    for (unsigned channel = 0; channel < (is_xe ? 2 : 1); ++channel) {
      uint64_t sample;
      if (!read_hwmon_u64(hwmon_dev_noncached, channel == 0 ? "energy1_input" : "energy2_input", &sample) ||
          (have_energy && sample == 0))
        continue;
      have_energy = true;
      energy_uj = sample;
      energy_channel = channel;
      if (sample != 0)
        break;
    }

    // Check if we found the energy usage and convert it into a wattage
    if (have_energy) {
      nvtop_time ts;
      nvtop_get_current_time(&ts);
      // Skip the first update so we have a time delta. A decreasing counter
      // (reset by a suspend nvtop did not see) gives no average.
      uint64_t time_ns = nvtop_difftime_u64(gpu_info->energy.time, ts);
      if (gpu_info->energy.time.tv_sec != 0 && gpu_info->energy.channel == energy_channel &&
          energy_uj >= gpu_info->energy.energy_uj && time_ns) {
        // µJ * 1e6 / ns gives mW without overflow up to 18 MJ between two reads
        uint64_t power_mw = (energy_uj - gpu_info->energy.energy_uj) * UINT64_C(1000000) / time_ns;
        if (power_mw <= UINT_MAX)
          SET_GPUINFO_DYNAMIC(dynamic_info, power_draw, (unsigned)power_mw);
      }
      gpu_info->energy.energy_uj = energy_uj;
      gpu_info->energy.time = ts;
      gpu_info->energy.channel = energy_channel;
    }
  }

  // Integrated GPUs only have the system memory region, which neither driver
  // can account for as a whole: i915 reports it as entirely unallocated and xe
  // only counts the GPU's own buffers in it. Report the system memory counters
  // instead, as the other backends sharing memory with the host do.
  if (static_info->memory_shared_with_host) {
    refresh_shared_memory(gpu_info);
  } else {
    switch (gpu_info->driver) {
    case DRIVER_I915:
      gpuinfo_intel_i915_refresh_dynamic_info(_gpu_info);
      break;
    case DRIVER_XE:
      gpuinfo_intel_xe_refresh_dynamic_info(_gpu_info);
      break;
    }
  }
  // SR-IOV does not depend on the memory of the device
  if (gpu_info->driver == DRIVER_XE)
    gpuinfo_intel_xe_refresh_sriov(gpu_info);

  // Let the temporary devices be garbage collected
  nvtop_device_unref(card_dev_noncached);
  nvtop_device_unref(driver_dev_noncached);
  if (hwmon_dev_noncached)
    nvtop_device_unref(hwmon_dev_noncached);
  gpu_info->runtime_pm.last_read_complete = had_baseline;
  gpu_info->runtime_pm.have_baseline = true;
  nvtop_get_current_time(&now);
  device_pm_record_access(&gpu_info->pacing, now);
}

static void clear_process_cache(struct intel_process_info_cache **cache) {
  struct intel_process_info_cache *entry, *tmp;
  HASH_ITER(hh, *cache, entry, tmp) {
    HASH_DEL(*cache, entry);
    free(entry);
  }
}

static void swap_process_cache_for_next_update(struct gpu_info_intel *gpu_info) {
  // Free old cache data and set the cache for the next update
  clear_process_cache(&gpu_info->last_update_process_cache);
  gpu_info->last_update_process_cache = gpu_info->current_update_process_cache;
  gpu_info->current_update_process_cache = NULL;
}

static void gpuinfo_intel_start_pacing(struct gpu_info *_gpu_info, nvtop_time start) {
  struct gpu_info_intel *gpu_info = container_of(_gpu_info, struct gpu_info_intel, base);
  device_pm_start_hold(&gpu_info->pacing, start);
}

void gpuinfo_intel_set_monitored(struct gpu_info *_gpu_info, bool monitored) {
  struct gpu_info_intel *gpu_info = container_of(_gpu_info, struct gpu_info_intel, base);
  // Do not keep the SR-IOV counters of an unmonitored device open, so it can
  // go to sleep. They are opened again on its next refresh.
  if (!monitored && gpu_info->driver == DRIVER_XE)
    gpuinfo_intel_xe_close_fn_pmu(gpu_info);
  // The processes of the VFs listed under the PF are scanned with it
  for (unsigned fn = 1; fn < gpu_info->base.sriov_function_count; ++fn) {
    if (gpu_info->sriov_host_vfs[fn - 1])
      processinfo_enable_disable_callback_for(&gpu_info->sriov_host_vfs[fn - 1]->base, monitored);
  }
}

// The GPU fields of a process that the fdinfo sweep fills in
#define INTEL_RETAINED_PROCESS_FIELDS                                                                                  \
  X(gfx_engine_used)                                                                                                   \
  X(compute_engine_used)                                                                                               \
  X(enc_engine_used)                                                                                                   \
  X(dec_engine_used)                                                                                                   \
  X(gpu_cycles)                                                                                                        \
  X(sample_delta)                                                                                                      \
  X(gpu_usage)                                                                                                         \
  X(encode_usage)                                                                                                      \
  X(decode_usage)                                                                                                      \
  X(gpu_memory_usage)                                                                                                  \
  X(gpu_memory_shared)

static void retain_processes(struct gpu_info_intel *gpu_info) {
  unsigned count = gpu_info->base.processes_count;
  if (count > gpu_info->retained_processes_size) {
    struct gpu_process *retained = reallocarray(gpu_info->retained_processes, count, sizeof(*retained));
    if (!retained) {
      // Only the display of the next grace period depends on it
      gpu_info->retained_processes_count = 0;
      return;
    }
    gpu_info->retained_processes = retained;
    gpu_info->retained_processes_size = count;
  }
  // The sweep left the cmdline and user name unset, and they are never read back
  if (count)
    memcpy(gpu_info->retained_processes, gpu_info->base.processes, count * sizeof(*gpu_info->base.processes));
  gpu_info->retained_processes_count = count;
}

// Holders without GPU fields at the last read, such as a second holder of a
// shared client, stay without them. Processes that appeared since stay unknown.
static void restore_retained_processes(struct gpu_info_intel *gpu_info) {
  unsigned count = gpu_info->retained_processes_count, next = 0;
  for (unsigned i = 0; i < gpu_info->base.processes_count && count; i++) {
    struct gpu_process *process = &gpu_info->base.processes[i];
    // Both lists follow the order of /proc: start after the last match
    for (unsigned k = 0; k < count; k++) {
      const struct gpu_process *retained = &gpu_info->retained_processes[(next + k) % count];
      if (retained->pid != process->pid)
        continue;
      process->type = retained->type;
      process->gpu_memory_shared_max = retained->gpu_memory_shared_max;
#define X(field)                                                                                                       \
  if (GPUINFO_PROCESS_FIELD_VALID(retained, field))                                                                    \
    SET_GPUINFO_PROCESS(process, field, retained->field);
      INTEL_RETAINED_PROCESS_FIELDS
#undef X
      next = (next + k + 1) % count;
      break;
    }
  }
}

// Lists the processes of the VFs xe drives on the host with those of their PF,
// tagged with their function. The fdinfo sweep filled them in on the VFs.
static void append_sriov_vf_processes(struct gpu_info_intel *gpu_info) {
  struct gpu_info *pf = &gpu_info->base;
  for (unsigned fn = 1; fn < pf->sriov_function_count; ++fn) {
    struct gpu_info_intel *vf = gpu_info->sriov_host_vfs[fn - 1];
    if (!vf)
      continue;
    gpuinfo_intel_get_running_processes(&vf->base);
    pf->processes_query_succeeded = pf->processes_query_succeeded && vf->base.processes_query_succeeded;
    if (pf->processes_count + vf->base.processes_count > pf->processes_array_size) {
      unsigned size = pf->processes_count + vf->base.processes_count;
      struct gpu_process *processes = reallocarray(pf->processes, size, sizeof(*processes));
      if (!processes) {
        perror("Could not re-allocate memory: ");
        exit(EXIT_FAILURE);
      }
      pf->processes = processes;
      pf->processes_array_size = size;
    }
    for (unsigned i = 0; i < vf->base.processes_count; ++i) {
      pf->processes[pf->processes_count] = vf->base.processes[i];
      pf->processes[pf->processes_count++].sriov_function = fn;
    }
    // The sweep only resets the processes of the devices
    vf->base.processes_count = 0;
  }
}

void gpuinfo_intel_get_running_processes(struct gpu_info *_gpu_info) {
  // For Intel, we register a fdinfo callback that will fill the gpu_process datastructure of the gpu_info structure
  // for us. This avoids going through /proc multiple times per update for multiple GPUs.
  struct gpu_info_intel *gpu_info = container_of(_gpu_info, struct gpu_info_intel, base);
  // Without fdinfo reads this refresh, the next one compares with the last sample
  if (!gpu_info->base.device_reads_skipped) {
    // The sweep may have read fdinfo after the sensor refresh. Its last read
    // also restarts autosuspend, so include the sweep in the grace period.
    nvtop_time now;
    nvtop_get_current_time(&now);
    device_pm_record_access(&gpu_info->pacing, now);
    swap_process_cache_for_next_update(gpu_info);
    // The clock is a single sample and can catch RC6 between bursts of work
    if (gpu_info->runtime_pm.clients_active)
      gpu_info->runtime_pm.idle_at_last_read = false;
    retain_processes(gpu_info);
  } else if (gpu_info->reads_paused) {
    // A grace period: keep showing the values of the last read, as for the device
    restore_retained_processes(gpu_info);
  } else {
    // The device suspended since the last read, even one now resuming: suspend
    // evicts VRAM, and the fdinfo baselines were discarded
    gpu_info->retained_processes_count = 0;
  }
  append_sriov_vf_processes(gpu_info);
}
