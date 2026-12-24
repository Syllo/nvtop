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
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with nvtop.  If not, see <http://www.gnu.org/licenses/>.
 *
 */

// NVIDIA GPUs driven by the in-kernel nouveau driver.
//
// The driver exposes:
//   the PCI identity and link, and the udev model name (which comes from pci.ids)
//   hwmon: temperature, thresholds, fan PWM/RPM and power on cards that have an
//          ICC sense rail
//   DRM_IOCTL_NOUVEAU_GETPARAM on the render node: VRAM size and, since
//          Linux 6.8, NOUVEAU_GETPARAM_VRAM_USED
//   the dmem cgroup, since Linux 7.3: VRAM size, without opening the node
//   debugfs dri/<minor>/pstate: current and maximum clocks, when readable
//          (normally root only)
//   DRM fdinfo: currently no per-client statistics; a client is still listed
//          while it holds the device node.
//
// Some out-of-tree or future kernels also expose gpu_busy_percent and
// mem_info_vram_* in sysfs; they are used when present. GPU utilization is left
// unknown otherwise rather than guessed.
//
// Runtime PM: opening a DRM node and every nouveau ioctl resume a suspended
// GPU and restart its autosuspend delay (5 s, nouveau_drm.c). hwmon reads do
// not touch runtime PM (they fail while the GPU is off), and neither do the
// power attributes or the fdinfo of the clients (nouveau has no show_fdinfo).
// The PCIe link is read from the ports above the GPU, not from the GPU itself.
// Reading debugfs pstate does not touch runtime PM either, but nothing guards
// it against a GPU that is off. See gpuinfo_nouveau_refresh_dynamic_info.
//
// nouveau also drives the integrated GPU of some Tegra SoCs (Jetson TK1, TX1,
// TX2) as a platform device. It shares the host memory, so its "VRAM" values
// are not shown. The common code would sum the memory of the clients, but
// nouveau has no fdinfo statistics: with no client the GPU uses none, and with
// clients its usage is unknown and the host memory usage is shown instead.

#include "nvtop/device_discovery.h"
#include "nvtop/extract_gpuinfo_common.h"
#include "nvtop/extract_processinfo_fdinfo.h"
#include "nvtop/time.h"

#include <ctype.h>
#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <sys/stat.h>
#include <unistd.h>

// The DRM nouveau ABI, kept here so the backend does not depend on the version
// of nouveau_drm.h installed on the build host.
#define NOUVEAU_DRM_COMMAND_BASE 0x40
#define NOUVEAU_DRM_GETPARAM 0x00
#define NOUVEAU_GETPARAM_FB_SIZE 8
#define NOUVEAU_GETPARAM_VRAM_USED 19

struct drm_nouveau_getparam {
  uint64_t param;
  uint64_t value;
};

#define DRM_IOCTL_NOUVEAU_GETPARAM                                                                                     \
  _IOWR('d', NOUVEAU_DRM_COMMAND_BASE + NOUVEAU_DRM_GETPARAM, struct drm_nouveau_getparam)

struct gpu_info_nouveau {
  struct gpu_info base;
  nvtop_device *card_device;
  nvtop_device *driver_device;
  nvtop_device *hwmon_device;
  char render_node[PATH_MAX]; // /dev/dri/renderDN from sysfs, empty if there is none
  char card_path[PATH_MAX]; // sysfs directory of the card node, parent of its connectors
  char driver_path[PATH_MAX];
  char hwmon_path[PATH_MAX];
  char pstate_path[PATH_MAX];
  // The render node, opened by the first read of the GPU and kept open, as each
  // open() creates a nouveau client; -1 until then (see nouveau_read_device)
  int drm_fd;
  // A GPU switcher is visible (see nouveau_keep_node_open)
  bool switcher_visible;
  bool integrated; // Not a PCI device: the GPU of a Tegra SoC
  // The VRAM size, from the dmem cgroup or else with the first query of the GPU
  bool vram_total_valid;
  bool vram_used_unsupported; // Before Linux 6.8
  unsigned long long vram_total;
  // Time of the last read that keeps the GPU awake (see nouveau_device_reads_paused)
  bool have_device_read;
  nvtop_time last_device_read;
};

static bool gpuinfo_nouveau_init(void);
static void gpuinfo_nouveau_shutdown(void);
static const char *gpuinfo_nouveau_last_error_string(void);
static bool gpuinfo_nouveau_get_device_handles(struct list_head *devices, unsigned *count);
static void gpuinfo_nouveau_populate_static_info(struct gpu_info *_gpu_info);
static void gpuinfo_nouveau_refresh_dynamic_info(struct gpu_info *_gpu_info);
static void gpuinfo_nouveau_get_running_processes(struct gpu_info *_gpu_info);
static void gpuinfo_nouveau_set_monitored(struct gpu_info *_gpu_info, bool monitored);

struct gpu_vendor gpu_vendor_nouveau = {
    .init = gpuinfo_nouveau_init,
    .shutdown = gpuinfo_nouveau_shutdown,
    .last_error_string = gpuinfo_nouveau_last_error_string,
    .get_device_handles = gpuinfo_nouveau_get_device_handles,
    .populate_static_info = gpuinfo_nouveau_populate_static_info,
    .refresh_dynamic_info = gpuinfo_nouveau_refresh_dynamic_info,
    .refresh_running_processes = gpuinfo_nouveau_get_running_processes,
    .set_monitored = gpuinfo_nouveau_set_monitored,
    .name = "NVIDIA",
};

static unsigned nouveau_gpu_count;
static struct gpu_info_nouveau *gpu_infos;

__attribute__((constructor)) static void init_extract_gpuinfo_nouveau(void) {
  register_gpu_vendor(&gpu_vendor_nouveau);
}

static bool nouveau_make_path(char *path, size_t size, const char *directory, const char *file) {
  int length = snprintf(path, size, "%s/%s", directory, file);
  return length >= 0 && (size_t)length < size;
}

// Reads the first line of a sysfs attribute, without its newline.
static bool nouveau_read_line(const char *directory, const char *file, char *value, size_t size) {
  char path[PATH_MAX];
  if (!directory[0] || !nouveau_make_path(path, sizeof(path), directory, file))
    return false;
  FILE *fp = fopen(path, "r");
  if (!fp)
    return false;
  bool ok = fgets(value, (int)size, fp) != NULL && !ferror(fp);
  fclose(fp);
  if (!ok)
    return false;
  value[strcspn(value, "\n")] = '\0';
  return true;
}

// Reads a non-negative decimal integer from a sysfs attribute.
static bool nouveau_read_ull(const char *directory, const char *file, unsigned long long *value) {
  char buffer[64];
  if (!nouveau_read_line(directory, file, buffer, sizeof(buffer)))
    return false;
  char *start = buffer;
  while (isspace((unsigned char)*start))
    start++;
  if (!isdigit((unsigned char)*start))
    return false;
  errno = 0;
  char *end;
  unsigned long long parsed = strtoull(start, &end, 10);
  if (errno == ERANGE)
    return false;
  while (isspace((unsigned char)*end))
    end++;
  if (*end != '\0')
    return false;
  *value = parsed;
  return true;
}

static bool nouveau_read_uint(const char *directory, const char *file, unsigned *value) {
  unsigned long long raw;
  if (!nouveau_read_ull(directory, file, &raw) || raw > UINT_MAX)
    return false;
  *value = (unsigned)raw;
  return true;
}

static bool nouveau_parse_uint_token(const char *token, unsigned *value) {
  if (!token || !isdigit((unsigned char)token[0]))
    return false;
  errno = 0;
  char *end;
  unsigned long parsed = strtoul(token, &end, 10);
  if (errno == ERANGE || *end != '\0' || parsed > UINT_MAX)
    return false;
  *value = (unsigned)parsed;
  return true;
}

// Parses nouveau's debugfs pstate file. The last line starts with the current
// power source (AC:, DC: or --:) and lists the current clock values; the lines
// before it describe the clocks of each pstate and are used for the maximum
// values. A line looks like:
//   00: core 139-1395 MHz memory 405-2004 MHz
//   AC: core 139 MHz memory 405 MHz
#define NOUVEAU_MAX_EXTRA_PSTATE_CLOCKS 8
#define NOUVEAU_PSTATE_NAME_LEN 32

static void nouveau_parse_pstate(FILE *fp, struct gpuinfo_dynamic_info *dynamic_info) {
  char *line = NULL;
  size_t line_size = 0;
  ssize_t length;
  unsigned core_current = 0, memory_current = 0;
  unsigned core_max = 0, memory_max = 0;
  bool have_core_current = false, have_memory_current = false;
  bool have_core_max = false, have_memory_max = false;
  bool saw_pstate = false;
  struct {
    char name[NOUVEAU_PSTATE_NAME_LEN];
    unsigned speed;
  } extra_clocks[NOUVEAU_MAX_EXTRA_PSTATE_CLOCKS];
  unsigned extra_clock_count = 0;

  while ((length = getline(&line, &line_size, fp)) != -1) {
    if (length > 0 && line[length - 1] == '\n')
      line[--length] = '\0';
    char *saveptr = NULL;
    char *prefix = strtok_r(line, " \t\r\n", &saveptr);
    if (!prefix)
      continue;
    bool current_line = !strcmp(prefix, "AC:") || !strcmp(prefix, "DC:") || !strcmp(prefix, "--:");
    bool pstate_line = !current_line && strlen(prefix) == 3 && prefix[2] == ':' && isxdigit((unsigned char)prefix[0]) &&
                       isxdigit((unsigned char)prefix[1]);
    if (!current_line && !pstate_line)
      continue;
    if (pstate_line)
      saw_pstate = true;

    // Each attribute is a name, a value or a min-max range, and a unit.
    // Trailing AC/DC/* markers have no value and end the triplet loop.
    while (true) {
      char *name = strtok_r(NULL, " \t\r\n", &saveptr);
      if (!name)
        break;
      char *token = strtok_r(NULL, " \t\r\n", &saveptr);
      char *unit = token ? strtok_r(NULL, " \t\r\n", &saveptr) : NULL;
      if (!token || !unit)
        break;
      if (strcmp(unit, "MHz"))
        continue;

      unsigned low, high;
      char *dash = strchr(token, '-');
      if (dash) {
        *dash = '\0';
        if (!nouveau_parse_uint_token(token, &low) || !nouveau_parse_uint_token(dash + 1, &high) || high < low)
          continue;
      } else {
        if (!nouveau_parse_uint_token(token, &low))
          continue;
        high = low;
      }

      bool is_core = !strcmp(name, "core");
      bool is_memory = !strcmp(name, "memory");
      // nouveau prints 0 MHz for a clock it cannot read: that is unknown
      if (current_line && low) {
        if (is_core && !have_core_current) {
          core_current = low;
          have_core_current = true;
        } else if (is_memory && !have_memory_current) {
          memory_current = low;
          have_memory_current = true;
        } else if (!is_core && !is_memory && extra_clock_count < NOUVEAU_MAX_EXTRA_PSTATE_CLOCKS) {
          bool seen = false;
          for (unsigned i = 0; i < extra_clock_count; ++i)
            seen = seen || !strcmp(extra_clocks[i].name, name);
          if (!seen) {
            snprintf(extra_clocks[extra_clock_count].name, sizeof(extra_clocks[extra_clock_count].name), "%s", name);
            extra_clocks[extra_clock_count].speed = low;
            extra_clock_count++;
          }
        }
      }
      if (pstate_line) {
        if (is_core && high > core_max) {
          core_max = high;
          have_core_max = true;
        }
        if (is_memory && high > memory_max) {
          memory_max = high;
          have_memory_max = true;
        }
      }
    }
  }
  free(line);

  if (have_core_current)
    SET_GPUINFO_DYNAMIC(dynamic_info, gpu_clock_speed, core_current);
  if (have_memory_current)
    SET_GPUINFO_DYNAMIC(dynamic_info, mem_clock_speed, memory_current);
  // Without pstate definitions, the current values are not the maximums.
  if (saw_pstate && have_core_max)
    SET_GPUINFO_DYNAMIC(dynamic_info, gpu_clock_speed_max, core_max);
  if (saw_pstate && have_memory_max)
    SET_GPUINFO_DYNAMIC(dynamic_info, mem_clock_speed_max, memory_max);
  for (unsigned i = 0; i < extra_clock_count; ++i)
    gpuinfo_add_extra_clock(dynamic_info, extra_clocks[i].name, extra_clocks[i].speed, false);
}

// The udev model comes from pci.ids, e.g. "GP106 [GeForce GTX 1060 6GB]".
// The part in brackets is the marketing name; the prefix is the chip name.
static void nouveau_set_model_names(const char *model, struct gpuinfo_static_info *static_info) {
  const char *name_start = model;
  const char *name_end = model ? model + strlen(model) : NULL;
  const char *open = model ? strchr(model, '[') : NULL;
  const char *close = open ? strchr(open + 1, ']') : NULL;

  if (open && close && close > open + 1) {
    const char *arch_start = model;
    const char *arch_end = open;
    while (arch_start < arch_end && isspace((unsigned char)*arch_start))
      arch_start++;
    while (arch_end > arch_start && isspace((unsigned char)arch_end[-1]))
      arch_end--;
    if (arch_end > arch_start) {
      size_t length = (size_t)(arch_end - arch_start);
      if (length >= MAX_DEVICE_NAME)
        length = MAX_DEVICE_NAME - 1;
      memcpy(static_info->device_architecture, arch_start, length);
      static_info->device_architecture[length] = '\0';
      SET_VALID(gpuinfo_device_architecture_valid, static_info->valid);
    }

    name_start = open + 1;
    name_end = close;
    while (name_start < name_end && isspace((unsigned char)*name_start))
      name_start++;
    while (name_end > name_start && isspace((unsigned char)name_end[-1]))
      name_end--;
  }

  if (!name_start || !name_end || name_end <= name_start) {
    snprintf(static_info->device_name, sizeof(static_info->device_name), "NVIDIA GPU");
  } else {
    size_t length = (size_t)(name_end - name_start);
    if (length >= MAX_DEVICE_NAME)
      length = MAX_DEVICE_NAME - 1;
    memcpy(static_info->device_name, name_start, length);
    static_info->device_name[length] = '\0';
  }
  SET_VALID(gpuinfo_device_name_valid, static_info->valid);
}

// Only the render node is used. Opening the card node as root while no process
// is DRM master would make nvtop the master, which a display server starting
// at the same time could then fail to become. The GETPARAM ioctl is allowed on
// render nodes, and DRM ioctls do not need the node to be open for writing.
// The node is found through sysfs, as a container can expose the render node
// without the card node.
static void nouveau_find_render_node(const char *driver_path, char *node_path, size_t node_size) {
  node_path[0] = '\0';
  char drm_dir[PATH_MAX];
  if (!driver_path[0] || !nouveau_make_path(drm_dir, sizeof(drm_dir), driver_path, "drm"))
    return;
  DIR *dir = opendir(drm_dir);
  if (!dir)
    return;
  struct dirent *entry;
  while ((entry = readdir(dir))) {
    if (strncmp(entry->d_name, "renderD", strlen("renderD")))
      continue;
    int written = snprintf(node_path, node_size, "/dev/dri/%s", entry->d_name);
    if (written <= 0 || (size_t)written >= node_size)
      node_path[0] = '\0';
    else
      break;
  }
  closedir(dir);
}

// The size of the VRAM region nouveau registers with the dmem cgroup
// controller since Linux 7.3, named drm/<PCI address>/vram. FB_SIZE is not
// the size of the VRAM: nouveau removes the buffers it pins (scanout, cursors)
// from it, while VRAM_USED counts them.
static bool nouveau_dmem_capacity_from_file(const char *file, const char *pdev, unsigned long long *capacity) {
  char region[64];
  int length = snprintf(region, sizeof(region), "drm/%s/vram", pdev);
  if (!pdev[0] || length <= 0 || (size_t)length >= sizeof(region))
    return false;
  FILE *fp = fopen(file, "r");
  if (!fp)
    return false;
  bool found = false;
  char line[256];
  while (!found && fgets(line, sizeof(line), fp)) {
    char name[sizeof(line)];
    unsigned long long size;
    found = sscanf(line, "%255s %llu", name, &size) == 2 && !strcmp(name, region) && size > 0;
    if (found)
      *capacity = size;
  }
  fclose(fp);
  return found;
}

static bool nouveau_dmem_vram_capacity(const char *pdev, unsigned long long *capacity) {
  return nouveau_dmem_capacity_from_file("/sys/fs/cgroup/dmem.capacity", pdev, capacity) ||
         nouveau_dmem_capacity_from_file("/sys/fs/cgroup/unified/dmem.capacity", pdev, capacity);
}

// nouveau does not publish DRM fdinfo statistics yet. Every descriptor of its
// DRM nodes still belongs to a process using the GPU, so list it with its type
// and metrics unknown.
static bool parse_drm_fdinfo_nouveau(struct gpu_info *info, FILE *fdinfo_file, struct gpu_process *process_info) {
  (void)info;
  (void)fdinfo_file;
  process_info->type = gpu_process_unknown;
  return true;
}

static void add_nouveau_card(struct nvtop_device *dev, const char *card_devname, struct list_head *devices,
                             unsigned *count) {
  struct nvtop_device *parent;
  if (nvtop_device_get_parent(dev, &parent) < 0)
    return;
  const char *driver;
  if (nvtop_device_get_driver(parent, &driver) < 0 || strcmp(driver, "nouveau"))
    return;

  struct gpu_info_nouveau *gpu_info = &gpu_infos[nouveau_gpu_count];
  memset(gpu_info, 0, sizeof(*gpu_info));
  gpu_info->base.vendor = &gpu_vendor_nouveau;
  // The render node is opened by the first refresh that finds the GPU awake.
  // Without access to it (e.g. not in the render group), the sensors, the PCIe
  // link and the model still come from sysfs.
  gpu_info->drm_fd = -1;
  // See nouveau_keep_node_open
  gpu_info->switcher_visible = access("/sys/kernel/debug/vgaswitcheroo/switch", F_OK) == 0;

  gpu_info->card_device = nvtop_device_ref(dev);
  gpu_info->driver_device = nvtop_device_ref(parent);
  gpu_info->hwmon_device = nvtop_device_get_hwmon(parent);

  const char *path;
  if (nvtop_device_get_syspath(dev, &path) >= 0)
    snprintf(gpu_info->card_path, sizeof(gpu_info->card_path), "%s", path);
  if (nvtop_device_get_syspath(parent, &path) >= 0)
    snprintf(gpu_info->driver_path, sizeof(gpu_info->driver_path), "%s", path);
  if (gpu_info->hwmon_device && nvtop_device_get_syspath(gpu_info->hwmon_device, &path) >= 0)
    snprintf(gpu_info->hwmon_path, sizeof(gpu_info->hwmon_path), "%s", path);

  nouveau_find_render_node(gpu_info->driver_path, gpu_info->render_node, sizeof(gpu_info->render_node));

  // debugfs names the directory of a DRM device after the minor of its card node
  char dev_numbers[32];
  unsigned card_major, card_minor;
  if (nouveau_read_line(gpu_info->card_path, "dev", dev_numbers, sizeof(dev_numbers)) &&
      sscanf(dev_numbers, "%u:%u", &card_major, &card_minor) == 2) {
    snprintf(gpu_info->pstate_path, sizeof(gpu_info->pstate_path), "/sys/kernel/debug/dri/%u/pstate", card_minor);
  }

  const char *pdev = NULL;
  if (nvtop_device_get_property_value(parent, "PCI_SLOT_NAME", &pdev) < 0 || !pdev) {
    gpu_info->integrated = true;
    const char *slash = strrchr(gpu_info->driver_path, '/');
    pdev = slash ? slash + 1 : gpu_info->driver_path;
  }
  int pdev_len = snprintf(gpu_info->base.pdev, sizeof(gpu_info->base.pdev), "%s", pdev);
  if (pdev_len < 0)
    gpu_info->base.pdev[0] = '\0';
  if (!gpu_info->integrated)
    gpu_info->vram_total_valid = nouveau_dmem_vram_capacity(gpu_info->base.pdev, &gpu_info->vram_total);

  list_add_tail(&gpu_info->base.list, devices);
  // The callback covers the card and render nodes of the device. stat()ing a
  // node does not need access to it, but a container may only have the render
  // node.
  if (!processinfo_register_fdinfo_callback(parse_drm_fdinfo_nouveau, &gpu_info->base, card_devname) &&
      gpu_info->render_node[0])
    processinfo_register_fdinfo_callback(parse_drm_fdinfo_nouveau, &gpu_info->base, gpu_info->render_node);
  nouveau_gpu_count++;
  (*count)++;
}

static bool gpuinfo_nouveau_get_device_handles(struct list_head *devices, unsigned *count) {
  *count = 0;
  nvtop_device_enumerator *enumerator;
  if (nvtop_enumerator_new(&enumerator) < 0)
    return false;
  if (nvtop_device_enumerator_add_match_subsystem(enumerator, "drm", true) < 0 ||
      nvtop_device_enumerator_add_match_property(enumerator, "DEVNAME", "/dev/dri/*") < 0) {
    nvtop_enumerator_unref(enumerator);
    return false;
  }

  unsigned num_devices = 0;
  for (nvtop_device *device = nvtop_enumerator_get_device_first(enumerator); device;
       device = nvtop_enumerator_get_device_next(enumerator)) {
    num_devices++;
  }
  if (!num_devices) {
    nvtop_enumerator_unref(enumerator);
    return true;
  }

  gpu_infos = calloc(num_devices, sizeof(*gpu_infos));
  if (!gpu_infos) {
    nvtop_enumerator_unref(enumerator);
    return false;
  }

  for (nvtop_device *device = nvtop_enumerator_get_device_first(enumerator); device;
       device = nvtop_enumerator_get_device_next(enumerator)) {
    const char *devname;
    if (nvtop_device_get_devname(device, &devname) < 0)
      continue;
    if (strstr(devname, "/dev/dri/card"))
      add_nouveau_card(device, devname, devices, count);
  }

  nvtop_enumerator_unref(enumerator);
  return true;
}

static bool gpuinfo_nouveau_init(void) { return true; }

static void gpuinfo_nouveau_shutdown(void) {
  for (unsigned i = 0; i < nouveau_gpu_count; ++i) {
    struct gpu_info_nouveau *current = &gpu_infos[i];
    if (current->drm_fd >= 0)
      close(current->drm_fd);
    nvtop_device_unref(current->card_device);
    nvtop_device_unref(current->driver_device);
    nvtop_device_unref(current->hwmon_device);
  }
  free(gpu_infos);
  gpu_infos = NULL;
  nouveau_gpu_count = 0;
}

static const char *gpuinfo_nouveau_last_error_string(void) { return "No nouveau GPU found"; }

static void gpuinfo_nouveau_populate_static_info(struct gpu_info *_gpu_info) {
  struct gpu_info_nouveau *gpu_info = container_of(_gpu_info, struct gpu_info_nouveau, base);
  struct gpuinfo_static_info *static_info = &gpu_info->base.static_info;

  static_info->integrated_graphics = gpu_info->integrated;
  static_info->encode_decode_shared = false;
  static_info->memory_shared_with_host = gpu_info->integrated;
  RESET_ALL(static_info->valid);

  const char *model = NULL;
  if (gpu_info->driver_device &&
      nvtop_device_get_property_value(gpu_info->driver_device, "ID_MODEL_FROM_DATABASE", &model) < 0)
    (void)nvtop_device_get_property_value(gpu_info->driver_device, "ID_MODEL", &model);
  nouveau_set_model_names(model, static_info);

  // Read from the ports above the GPU, which does not wake it up
  nvtop_pcie_link max_link;
  if (!gpu_info->integrated && gpu_info->driver_device &&
      nvtop_device_maximum_pcie_link(gpu_info->driver_device, &max_link) >= 0) {
    if (max_link.width)
      SET_GPUINFO_STATIC(static_info, max_pcie_link_width, max_link.width);
    unsigned pcie_gen = nvtop_pcie_gen_from_link_speed(max_link.speed);
    if (pcie_gen)
      SET_GPUINFO_STATIC(static_info, max_pcie_gen, pcie_gen);
  }

  if (gpu_info->hwmon_path[0]) {
    unsigned millidegrees = 0;
    if (!nouveau_read_uint(gpu_info->hwmon_path, "temp1_max", &millidegrees) || !millidegrees)
      (void)nouveau_read_uint(gpu_info->hwmon_path, "temp1_crit", &millidegrees);
    if (millidegrees)
      SET_GPUINFO_STATIC(static_info, temperature_slowdown_threshold, millidegrees / 1000);
    if (nouveau_read_uint(gpu_info->hwmon_path, "temp1_emergency", &millidegrees) && millidegrees)
      SET_GPUINFO_STATIC(static_info, temperature_shutdown_threshold, millidegrees / 1000);
  }
}

// Reading the runtime PM state does not wake the GPU up.
static void nouveau_refresh_runtime_status(struct gpu_info_nouveau *gpu_info) {
  char value[32];
  gpu_info->base.runtime_state = gpu_runtime_state_running;
  if (!nouveau_read_line(gpu_info->driver_path, "power/runtime_status", value, sizeof(value)))
    return;
  if (!strcmp(value, "suspending"))
    gpu_info->base.runtime_state = gpu_runtime_state_suspending;
  else if (!strcmp(value, "suspended"))
    gpu_info->base.runtime_state = gpu_runtime_state_suspended;
}

enum nouveau_runtime_pm {
  nouveau_runtime_pm_off,     // Runtime PM cannot suspend the GPU
  nouveau_runtime_pm_on,      // It can, after the delay given
  nouveau_runtime_pm_unknown, // It can, but its delay is unknown
};

// nouveau's autosuspend delay (nouveau_drm.c), assumed when it cannot be read
#define NOUVEAU_DEFAULT_AUTOSUSPEND_MS 5000

// nouveau only enables runtime PM on hybrid graphics (Optimus) by default and
// forbids it otherwise, which sets control to "on". Without runtime PM support
// in the kernel, the GPU has no power directory. runtime_status reads
// "unsupported" while runtime PM is disabled for the device, and a negative
// autosuspend delay prevents runtime suspend: the GPU then stays awake.
// "unsupported" is shown whatever the actual state, so a GPU disabled while
// runtime suspended would be taken as awake; nouveau never disables runtime PM
// that way (only the PM core does, during system sleep, with user space frozen).
static enum nouveau_runtime_pm nouveau_runtime_pm(struct gpu_info_nouveau *gpu_info, unsigned *delay_ms) {
  char value[32];
  *delay_ms = NOUVEAU_DEFAULT_AUTOSUSPEND_MS;
  if (nouveau_read_line(gpu_info->driver_path, "power/runtime_status", value, sizeof(value))) {
    if (!strcmp(value, "unsupported"))
      return nouveau_runtime_pm_off;
    // A failed runtime suspend or resume stops runtime PM where it was: the
    // GPU may be partly powered down
    if (!strcmp(value, "error"))
      return nouveau_runtime_pm_unknown;
  }
  if (!nouveau_read_line(gpu_info->driver_path, "power/control", value, sizeof(value))) {
    char power[PATH_MAX];
    struct stat power_stat;
    bool has_power = nouveau_make_path(power, sizeof(power), gpu_info->driver_path, "power") &&
                     stat(power, &power_stat) == 0;
    return has_power ? nouveau_runtime_pm_unknown : nouveau_runtime_pm_off;
  }
  if (strcmp(value, "auto"))
    return nouveau_runtime_pm_off;
  if (!nouveau_read_line(gpu_info->driver_path, "power/autosuspend_delay_ms", value, sizeof(value)))
    return nouveau_runtime_pm_unknown;
  char *end;
  errno = 0;
  long delay = strtol(value, &end, 10);
  if (errno || end == value || *end)
    return nouveau_runtime_pm_unknown;
  if (delay < 0)
    return nouveau_runtime_pm_off;
  if ((unsigned long)delay > UINT_MAX)
    return nouveau_runtime_pm_unknown;
  *delay_ms = (unsigned)delay;
  return nouveau_runtime_pm_on;
}

// A lit output keeps the GPU out of runtime suspend (the display code holds a
// runtime PM reference while a CRTC is active). The connectors of the card are
// its cardN-<connector> children in sysfs; their enabled and dpms attributes
// return fields the kernel keeps, so reading them does not wake the GPU.
static bool nouveau_display_active(struct gpu_info_nouveau *gpu_info) {
  if (!gpu_info->card_path[0])
    return false;
  const char *card = strrchr(gpu_info->card_path, '/');
  card = card ? card + 1 : gpu_info->card_path;
  size_t card_len = strlen(card);
  DIR *dir = opendir(gpu_info->card_path);
  if (!dir)
    return false;
  bool active = false;
  struct dirent *entry;
  while (!active && (entry = readdir(dir)) != NULL) {
    if (strncmp(entry->d_name, card, card_len) || entry->d_name[card_len] != '-')
      continue;
    char connector[PATH_MAX], value[16];
    if (!nouveau_make_path(connector, sizeof(connector), gpu_info->card_path, entry->d_name))
      continue;
    active = nouveau_read_line(connector, "enabled", value, sizeof(value)) && !strcmp(value, "enabled") &&
             nouveau_read_line(connector, "dpms", value, sizeof(value)) && !strcmp(value, "On");
  }
  closedir(dir);
  return active;
}

// Every read that wakes the GPU or marks it busy restarts its autosuspend
// delay, and NVTOP refreshes more often than that: reading each time would
// keep an idle GPU awake for good. nouveau tells nothing of its activity, so
// after such a read, leave the GPU alone until it had the time to suspend: the
// delay, the up to 25% slack the PM core gives its timer, and the suspend
// itself. A GPU in use stays awake and is read again then. One that cannot
// suspend (runtime PM forbidden, or driving a display) is read on every refresh.
// With an unknown delay, nouveau's default is assumed.
static bool nouveau_device_reads_paused(struct gpu_info_nouveau *gpu_info, nvtop_time now) {
  unsigned delay_ms;
  return gpu_info->have_device_read && nouveau_runtime_pm(gpu_info, &delay_ms) != nouveau_runtime_pm_off &&
         nvtop_difftime_u64(gpu_info->last_device_read, now) <
             ((uint64_t)delay_ms + delay_ms / 4 + 200) * UINT64_C(1000000) &&
         !nouveau_display_active(gpu_info);
}

// nouveau resumes the GPU and marks it busy for every ioctl on its nodes,
// before the DRM core checks the call (nouveau_drm_ioctl): any result but a bad
// descriptor means the GPU was woken up.
static bool nouveau_ioctl_reached_driver(int ret, int error) { return ret == 0 || error != EBADF; }

// The tests replace the ioctl to give the answers of a kernel
#ifndef NOUVEAU_IOCTL
#define NOUVEAU_IOCTL ioctl
#endif

// Returns whether the call reached the driver
static bool nouveau_getparam(struct gpu_info_nouveau *gpu_info, uint64_t param, uint64_t *value, bool *ok) {
  struct drm_nouveau_getparam getparam = {.param = param, .value = 0};
  int ret = NOUVEAU_IOCTL(gpu_info->drm_fd, DRM_IOCTL_NOUVEAU_GETPARAM, &getparam);
  int error = errno;
  *ok = ret == 0;
  *value = getparam.value;
  if (ret != 0)
    errno = error;
  return nouveau_ioctl_reached_driver(ret, error);
}

// Returns whether an ioctl reached the GPU, which keeps it awake for its
// autosuspend delay; *succeeded tells whether one also succeeded, which shows
// that the GPU was resumed. The "VRAM" of a Tegra GPU is host memory: it is
// not asked for.
static bool nouveau_query_vram(struct gpu_info_nouveau *gpu_info, struct gpuinfo_dynamic_info *dynamic_info,
                               bool *succeeded) {
  unsigned long long used = 0;
  bool used_valid = false, reached = false;
  *succeeded = false;
  if (gpu_info->integrated)
    return false;

  if (gpu_info->drm_fd >= 0) {
    uint64_t value;
    bool ok, fb_size_ok = false;
    if (!gpu_info->vram_total_valid) {
      reached = nouveau_getparam(gpu_info, NOUVEAU_GETPARAM_FB_SIZE, &value, &ok) || reached;
      *succeeded = *succeeded || ok;
      fb_size_ok = ok;
      if (ok && value > 0) {
        gpu_info->vram_total = value;
        gpu_info->vram_total_valid = true;
      }
    }
    if (!gpu_info->vram_used_unsupported) {
      reached = nouveau_getparam(gpu_info, NOUVEAU_GETPARAM_VRAM_USED, &value, &ok) || reached;
      *succeeded = *succeeded || ok;
      if (ok) {
        used = value;
        used_valid = true;
      } else if (errno == EINVAL) {
        // An unknown parameter (before Linux 6.8) is EINVAL: stop asking, as
        // each call wakes the GPU. But every nouveau ioctl also fails with
        // EINVAL before it runs while the GPU has a runtime PM error (a failed
        // suspend or resume, until the PM core clears it). A FB_SIZE query,
        // known to every kernel, tells them apart: it only succeeds if the
        // ioctls work, and VRAM_USED itself cannot fail. The FB_SIZE query
        // above, if it succeeded, already answers.
        if (!fb_size_ok) {
          uint64_t fb_size;
          reached = nouveau_getparam(gpu_info, NOUVEAU_GETPARAM_FB_SIZE, &fb_size, &fb_size_ok) || reached;
          *succeeded = *succeeded || fb_size_ok;
        }
        if (fb_size_ok)
          gpu_info->vram_used_unsupported = true;
      }
    }
  }

  unsigned long long total = gpu_info->vram_total;
  bool total_valid = gpu_info->vram_total_valid;
  if (!total_valid)
    total_valid = nouveau_read_ull(gpu_info->driver_path, "mem_info_vram_total", &total) && total > 0;
  if (!used_valid)
    used_valid = nouveau_read_ull(gpu_info->driver_path, "mem_info_vram_used", &used);

  if (total_valid)
    SET_GPUINFO_DYNAMIC(dynamic_info, total_memory, total);
  if (used_valid) {
    // Without the dmem size, the total is FB_SIZE, which misses the buffers
    // pinned at the time (scanout, cursors: usually tens of MiB) while
    // VRAM_USED counts them. The usage is capped to the total so that the
    // free memory and the percentage stay consistent: near full, the usage
    // reads low by up to the pinned size.
    if (total_valid && used > total)
      used = total;
    SET_GPUINFO_DYNAMIC(dynamic_info, used_memory, used);
    if (total_valid) {
      SET_GPUINFO_DYNAMIC(dynamic_info, free_memory, total - used);
      SET_GPUINFO_DYNAMIC(dynamic_info, mem_util_rate, (unsigned)(used * 100 / total));
    }
  }
  return reached;
}

static void nouveau_copy_clocks(const struct gpuinfo_dynamic_info *from, struct gpuinfo_dynamic_info *to);

// pstate reads the clocks from the GPU registers, and nothing in the kernel
// guards that read against a GPU that is off, nor can user space hold the GPU
// awake across it. It is read when runtime PM cannot suspend the GPU, or right
// after a successful ioctl, which resumed the GPU and restarted its autosuspend
// delay: the read then only reaches a suspended GPU if NVTOP stalls for longer
// than the whole delay between the two calls. With a delay shorter than 1 s, or
// an unknown runtime PM state, clocks are left unknown. vga_switcheroo can also
// power the GPU off on its own, leaving runtime PM active: the PCI power state
// must then be D0. The clocks are dropped if the GPU is no longer awake after
// the read.
// Known limitations, accepted:
// - The read can still reach a suspended GPU if NVTOP is descheduled between
//   the ioctl and the read for longer than the whole autosuspend delay (5 s by
//   default). Never reading pstate while runtime PM can suspend the GPU would
//   close that window, at the cost of no clocks on hybrid graphics laptops, for
//   a case that needs the system to stall NVTOP for seconds at that exact point.
// - Kernels without the PCI power_state attribute only tell runtime PM: a GPU
//   that vga_switcheroo powered off without runtime PM (muxed laptops) still
//   reads as awake. vga_switcheroo's own view of the GPU is in debugfs only,
//   which is not read for it.
#define NOUVEAU_PSTATE_MIN_AUTOSUSPEND_MS 1000

// The PCI power state is a field the PCI core keeps; reading it does not wake
// the GPU. Without the attribute (older kernels), runtime PM is all there is.
static bool nouveau_powered_on(struct gpu_info_nouveau *gpu_info) {
  char value[32];
  if (nouveau_read_line(gpu_info->driver_path, "power_state", value, sizeof(value)) && strcmp(value, "D0"))
    return false;
  return !nouveau_read_line(gpu_info->driver_path, "power/runtime_status", value, sizeof(value)) ||
         !strcmp(value, "active") || !strcmp(value, "unsupported");
}

// Each open() of the render node creates a nouveau client, so the node is kept
// open between reads where the GPU never sleeps, but nouveau refuses a
// vga_switcheroo switch while any of its nodes is open. nouveau only enables
// runtime PM where it finds a switching interface (Optimus, or the firmware of
// muxed laptops): there, the node is closed after each read, which is paced
// anyway, so that a close never lands on a sleeping GPU (closing resumes it,
// nouveau_drm_postclose). A switcher seen in debugfs (as root, best effort:
// debugfs is no stable interface) also closes it. A muxed laptop without
// runtime PM (Apple gmux, the dual-GPU Intel MacBook Pros) seen by a user other
// than root keeps the node open, which blocks manual switching while NVTOP
// runs. Without debugfs, nothing tells such a laptop from a desktop with two
// GPUs: closing the node wherever there are two DRM cards would also make every
// ordinary multi-GPU desktop reopen it on each refresh. To switch, stop
// monitoring that GPU in NVTOP first, which closes the node.
// A lit output also keeps the GPU awake, and its reads are not paused: the node
// stays open rather than being reopened on each refresh. It is closed by the
// first refresh after the output goes dark, when runtime PM still reports the
// GPU active. On a muxed laptop with runtime PM (v1 DSM), seen by a user other
// than root, this refuses a switch while the NVIDIA GPU drives a lit output.
// vga_switcheroo needs every GPU's nodes closed to switch, and the other
// backends keep theirs open (the Intel one from discovery to exit): the switch
// is only blocked here when the other GPU is not monitored.
// Known limitation, accepted: with an autosuspend delay shorter than the
// refresh interval, the GPU can suspend first; the node is then closed by the
// next read after it resumes, or wakes the GPU once when NVTOP stops monitoring
// it or exits.
static bool nouveau_keep_node_open(struct gpu_info_nouveau *gpu_info, enum nouveau_runtime_pm runtime_pm) {
  return !gpu_info->switcher_visible && (runtime_pm == nouveau_runtime_pm_off || nouveau_display_active(gpu_info));
}

// Returns whether the node was closed. Closing it restarts the autosuspend
// delay (nouveau_drm_postclose marks the GPU busy), as an ioctl does.
static bool nouveau_release_node(struct gpu_info_nouveau *gpu_info, enum nouveau_runtime_pm runtime_pm) {
  if (gpu_info->drm_fd < 0 || nouveau_keep_node_open(gpu_info, runtime_pm))
    return false;
  close(gpu_info->drm_fd);
  gpu_info->drm_fd = -1;
  return true;
}

// The reads that wake the GPU (open, ioctls, close) and the pstate clocks.
// Returns whether the GPU was woken up.
static bool nouveau_read_device(struct gpu_info_nouveau *gpu_info, struct gpuinfo_dynamic_info *dynamic_info) {
  unsigned delay_ms;
  enum nouveau_runtime_pm runtime_pm = nouveau_runtime_pm(gpu_info, &delay_ms);
  // The effective IDs decide whether NVTOP can read debugfs
  bool pstate_wanted =
      gpu_info->pstate_path[0] && faccessat(AT_FDCWD, gpu_info->pstate_path, R_OK, AT_EACCESS) == 0;
  // With runtime PM, pstate is only read right after an ioctl, and only when
  // the delay is long enough and the GPU is powered on: otherwise no ioctl is
  // sent for it
  bool pstate_needs_ioctl = pstate_wanted && runtime_pm == nouveau_runtime_pm_on &&
                            delay_ms >= NOUVEAU_PSTATE_MIN_AUTOSUSPEND_MS && nouveau_powered_on(gpu_info);
  // Opening the node wakes the GPU: only when an ioctl is to follow, for the
  // VRAM or to hold the GPU awake for pstate
  bool vram_wanted = !gpu_info->integrated && (!gpu_info->vram_total_valid || !gpu_info->vram_used_unsupported);
  bool node_wanted = vram_wanted || pstate_needs_ioctl;

  bool woken = false;
  if (node_wanted && gpu_info->drm_fd < 0 && gpu_info->render_node[0]) {
    gpu_info->drm_fd = open(gpu_info->render_node, O_RDONLY | O_CLOEXEC);
    woken = gpu_info->drm_fd >= 0;
  }
  bool resumed;
  bool reached = nouveau_query_vram(gpu_info, dynamic_info, &resumed);

  if (pstate_needs_ioctl && !resumed && gpu_info->drm_fd >= 0) {
    // Nothing else asked (VRAM size known, usage unsupported, Tegra): an ioctl
    // keeps the GPU awake for the read
    uint64_t value;
    reached = nouveau_getparam(gpu_info, NOUVEAU_GETPARAM_FB_SIZE, &value, &resumed) || reached;
  }
  woken = woken || reached;

  if (pstate_wanted && nouveau_powered_on(gpu_info) &&
      (runtime_pm == nouveau_runtime_pm_off ||
       (runtime_pm == nouveau_runtime_pm_on && resumed && delay_ms >= NOUVEAU_PSTATE_MIN_AUTOSUSPEND_MS))) {
    FILE *pstate = fopen(gpu_info->pstate_path, "r");
    if (pstate) {
      struct gpuinfo_dynamic_info clocks;
      memset(&clocks, 0, sizeof(clocks));
      nouveau_parse_pstate(pstate, &clocks);
      fclose(pstate);
      if (nouveau_powered_on(gpu_info))
        nouveau_copy_clocks(&clocks, dynamic_info);
    }
  }
  return nouveau_release_node(gpu_info, runtime_pm) || woken;
}

static void nouveau_read_pcie_link(struct gpu_info_nouveau *gpu_info, struct gpuinfo_dynamic_info *dynamic_info) {
  nvtop_pcie_link link;
  if (gpu_info->integrated || !gpu_info->driver_device ||
      nvtop_device_current_pcie_link(gpu_info->driver_device, &link) < 0)
    return;
  unsigned pcie_gen = nvtop_pcie_gen_from_link_speed(link.speed);
  if (pcie_gen)
    SET_GPUINFO_DYNAMIC(dynamic_info, pcie_link_gen, pcie_gen);
  if (link.width)
    SET_GPUINFO_DYNAMIC(dynamic_info, pcie_link_width, link.width);
}

// The reads that never wake the GPU, made on every refresh whatever its state
// (see gpuinfo_nouveau_refresh_dynamic_info)
static void nouveau_read_wake_free(struct gpu_info_nouveau *gpu_info, struct gpuinfo_dynamic_info *dynamic_info) {
  nouveau_read_pcie_link(gpu_info, dynamic_info);
  if (gpu_info->integrated)
    gpuinfo_refresh_system_memory(dynamic_info);
}

#define NOUVEAU_KEEP_LAST(last, dynamic_info, field)                                                                   \
  do {                                                                                                                 \
    if (GPUINFO_DYNAMIC_FIELD_VALID(last, field))                                                                      \
      SET_GPUINFO_DYNAMIC(dynamic_info, field, (last)->field);                                                         \
  } while (0)

static void nouveau_copy_clocks(const struct gpuinfo_dynamic_info *from, struct gpuinfo_dynamic_info *to) {
  NOUVEAU_KEEP_LAST(from, to, gpu_clock_speed);
  NOUVEAU_KEEP_LAST(from, to, gpu_clock_speed_max);
  NOUVEAU_KEEP_LAST(from, to, mem_clock_speed);
  NOUVEAU_KEEP_LAST(from, to, mem_clock_speed_max);
  for (unsigned i = 0; IS_VALID(gpuinfo_extra_clocks_valid, from->valid) && i < from->extra_clock_count; ++i)
    gpuinfo_add_extra_clock(to, from->extra_clocks[i].name, from->extra_clocks[i].speed, from->extra_clocks[i].secondary);
}

// Stands in for nouveau_read_device during a pause: every value it sets is
// kept from the last refresh, the current clocks included: they can be up to a
// pause old (the README says so). The memory values of an integrated GPU come
// from the host, with the wake-free reads: they are not kept.
static void nouveau_keep_device_values(struct gpu_info_nouveau *gpu_info, const struct gpuinfo_dynamic_info *last,
                                       struct gpuinfo_dynamic_info *dynamic_info) {
  if (!gpu_info->integrated) {
    NOUVEAU_KEEP_LAST(last, dynamic_info, total_memory);
    NOUVEAU_KEEP_LAST(last, dynamic_info, used_memory);
    NOUVEAU_KEEP_LAST(last, dynamic_info, free_memory);
    NOUVEAU_KEEP_LAST(last, dynamic_info, mem_util_rate);
  }
  nouveau_copy_clocks(last, dynamic_info);
}

// Stands in for the device reads and the sensors while the GPU sleeps: the
// limits they set are kept from the last refresh, but sensor readings and
// memory usage are left unknown: suspend to D3cold evicts VRAM. A suspended GPU
// is idle. The wake-free reads are still made.
static void nouveau_refresh_sleeping(struct gpu_info_nouveau *gpu_info, const struct gpuinfo_dynamic_info *last) {
  struct gpuinfo_dynamic_info *dynamic_info = &gpu_info->base.dynamic_info;
  memset(dynamic_info, 0, sizeof(*dynamic_info));
  // The size can be known (dmem cgroup) before the GPU was ever read
  if (!gpu_info->integrated && gpu_info->vram_total_valid)
    SET_GPUINFO_DYNAMIC(dynamic_info, total_memory, gpu_info->vram_total);
  else if (!gpu_info->integrated)
    NOUVEAU_KEEP_LAST(last, dynamic_info, total_memory);
  NOUVEAU_KEEP_LAST(last, dynamic_info, gpu_clock_speed_max);
  NOUVEAU_KEEP_LAST(last, dynamic_info, mem_clock_speed_max);
  NOUVEAU_KEEP_LAST(last, dynamic_info, power_draw_max);
  bool suspended = gpu_info->base.runtime_state == gpu_runtime_state_suspended;
  if (suspended)
    SET_GPUINFO_DYNAMIC(dynamic_info, gpu_util_rate, 0);
  gpu_info->base.gpu_util_rate_measured = suspended;
  nouveau_read_wake_free(gpu_info, dynamic_info);
}

// The sensors: gpu_busy_percent and hwmon, which give nothing while the GPU
// sleeps. They are read on every refresh while it is awake, paused or not.
static void nouveau_read_sensors(struct gpu_info_nouveau *gpu_info, struct gpuinfo_dynamic_info *dynamic_info) {
  unsigned value;
  if (nouveau_read_uint(gpu_info->driver_path, "gpu_busy_percent", &value))
    SET_GPUINFO_DYNAMIC(dynamic_info, gpu_util_rate, value > 100 ? 100 : value);

  if (gpu_info->hwmon_path[0]) {
    if (nouveau_read_uint(gpu_info->hwmon_path, "temp1_input", &value))
      SET_GPUINFO_DYNAMIC(dynamic_info, gpu_temp, value / 1000);
    // Prefer the tachometer RPM. nouveau's pwm1 is the fan duty in percent, a
    // target rather than a measured speed: on a toggle-controlled fan it is the
    // internal target, initialized to 100, even while the fan spins slowly.
    // pwm1_max is the highest duty nouveau may set, not the scale of pwm1.
    if (nouveau_read_uint(gpu_info->hwmon_path, "fan1_input", &value))
      SET_GPUINFO_DYNAMIC(dynamic_info, fan_rpm, value);
    else if (nouveau_read_uint(gpu_info->hwmon_path, "pwm1", &value))
      SET_GPUINFO_DYNAMIC(dynamic_info, fan_speed, value > 100 ? 100 : value);
    if (nouveau_read_uint(gpu_info->hwmon_path, "power1_input", &value))
      SET_GPUINFO_DYNAMIC(dynamic_info, power_draw, value / 1000);
    // The board limits of the VBIOS power sensing table. nouveau declares a
    // power1_cap_max it never shows, and handles a power1_max it does not
    // declare: only power1_crit exists today.
    if ((nouveau_read_uint(gpu_info->hwmon_path, "power1_max", &value) && value) ||
        (nouveau_read_uint(gpu_info->hwmon_path, "power1_crit", &value) && value))
      SET_GPUINFO_DYNAMIC(dynamic_info, power_draw_max, value / 1000);
  }
}

// The reads of a refresh, by what they cost:
// - Device reads (nouveau_read_device): the render node, its ioctls and
//   pstate. They wake the GPU and are paced (nouveau_device_reads_paused); a
//   pause keeps the values of the last read (nouveau_keep_device_values).
// - Wake-free reads (nouveau_read_wake_free): fields the kernel keeps, read on
//   every refresh, the GPU asleep or not.
// - Sensors (nouveau_read_sensors): read on every refresh while the GPU is
//   awake, paused or not.
// A sleeping GPU only gets the wake-free reads; nouveau_refresh_sleeping keeps
// the limits that the two other groups set. A field is only kept by what stands
// in for the group that sets it: power_draw_max, a sensor, is read again during
// a pause, and kept while the GPU sleeps.
static void gpuinfo_nouveau_refresh_dynamic_info(struct gpu_info *_gpu_info) {
  struct gpu_info_nouveau *gpu_info = container_of(_gpu_info, struct gpu_info_nouveau, base);
  struct gpuinfo_dynamic_info *dynamic_info = &gpu_info->base.dynamic_info;
  struct gpuinfo_dynamic_info last = *dynamic_info;

  // Monitoring must not keep a sleeping GPU awake
  nouveau_refresh_runtime_status(gpu_info);
  if (gpu_info->base.runtime_state != gpu_runtime_state_running) {
    gpu_info->base.device_reads_skipped = true;
    // Read it as soon as it resumes
    gpu_info->have_device_read = false;
    nouveau_refresh_sleeping(gpu_info, &last);
    return;
  }
  gpu_info->base.device_reads_skipped = false;
  gpu_info->base.gpu_util_rate_measured = false;

  RESET_ALL(dynamic_info->valid);

  nvtop_time now;
  nvtop_get_current_time(&now);
  if (nouveau_device_reads_paused(gpu_info, now)) {
    nouveau_keep_device_values(gpu_info, &last, dynamic_info);
    // A node kept open for a lit output that went dark: the close restarts
    // the delay, and the pause with it
    unsigned delay_ms;
    if (nouveau_release_node(gpu_info, nouveau_runtime_pm(gpu_info, &delay_ms)))
      gpu_info->last_device_read = now;
  } else if (nouveau_read_device(gpu_info, dynamic_info)) {
    gpu_info->have_device_read = true;
    gpu_info->last_device_read = now;
  }
  nouveau_read_wake_free(gpu_info, dynamic_info);
  nouveau_read_sensors(gpu_info, dynamic_info);
}

static void gpuinfo_nouveau_get_running_processes(struct gpu_info *_gpu_info) {
  (void)_gpu_info;
  // The fdinfo callback fills the process list during the common /proc sweep.
}

// An unmonitored GPU is not refreshed, so nothing would close its render node
// for a GPU switch (see nouveau_keep_node_open). The next read reopens it. The
// close restarts the autosuspend delay, and the pause with it, as when a
// refresh closes the node.
static void gpuinfo_nouveau_set_monitored(struct gpu_info *_gpu_info, bool monitored) {
  struct gpu_info_nouveau *gpu_info = container_of(_gpu_info, struct gpu_info_nouveau, base);
  if (!monitored && gpu_info->drm_fd >= 0) {
    close(gpu_info->drm_fd);
    gpu_info->drm_fd = -1;
    gpu_info->have_device_read = true;
    nvtop_get_current_time(&gpu_info->last_device_read);
  }
}
