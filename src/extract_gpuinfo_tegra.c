/*
 *
 * Copyright (C) 2026 Peter Rekdal Khan-Sunde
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

// NVIDIA Tegra (Jetson) integrated GPUs driven by nvgpu, the out-of-tree
// driver of Linux for Tegra. These GPUs are platform devices: there is no PCI
// device, no NVML and no DRM fdinfo, so everything is read from files of
// sysfs, and of debugfs where root can read it.
//
// Written against a Jetson AGX Xavier (Tegra194, GPU gv11b) on L4T R35.7,
// kernel 5.10. The files used, relative to the GPU platform device found
// through /sys/bus/platform/drivers/gk20a:
//   counters                  busy and total cycles of the GPU
//   load                      busy time of the GPU over a short time, 0 to 1000
//                             (per mille), read when the counters can't be used
//   devfreq/<dev>/cur_freq    GPU clock in Hz
//   devfreq/<dev>/max_freq    highest GPU clock the devfreq policy allows, in Hz
// and from the rest of the system:
//   the thermal zone of the GPU              temperature and trip points, m°C
//   the hwmon devices pwmfan and pwm_tach    PWM duty and speed of the fan
//   the hwmon device ina3221, rail of the GPU  voltage in mV, current in mA (root)
//   load of the NVENC and NVDEC devices      as the one of the GPU
//   the clock emc in debugfs                 clock of the memory, in Hz (root)
//   /sys/kernel/nvpmodel_emc_cap             limits of that clock, in Hz
//   /proc/meminfo                            the RAM, which the GPU shares
//   /sys/kernel/debug/nvmap/iovmm/clients    nvmap memory per process (root)
//
// Tegra reports no GPU utilization per process, and accounts the memory only
// in debugfs. The sensors, the video engines and the nvmap memory belong to
// the SoC, not to one GPU device, so a single GPU is reported: the first one
// bound to the driver, in the order of their names.

#include "nvtop/common.h"
#include "nvtop/extract_gpuinfo_common.h"

#include <ctype.h>
#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <pthread.h>
#include <signal.h>
#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <time.h>
#include <unistd.h>

#define TEGRA_POWER_HWMON "ina3221"
#define TEGRA_POWER_CHANNELS 3 // An INA3221 measures three rails
#define TEGRA_MAX_VIDEO_ENGINES 4
#define TEGRA_PATH_MAX 512
#define TEGRA_LOAD_MAX 1000
#define TEGRA_PWM_MAX 255
// The cycle counters of the GPU are 31 bits wide (pwr_pmu_idle_count_value)
#define TEGRA_COUNTER_MASK 0x7fffffffULL
// Longest time between two reads of the counters for their difference to be
// used while the rate of the total counter is not known
#define TEGRA_COUNTERS_FIRST_INTERVAL_NS UINT64_C(2000000000)
// Inode of the initial PID namespace (PROC_PID_INIT_INO of the kernel)
#define TEGRA_INITIAL_PID_NAMESPACE_INODE 0xEFFFFFFCU
// How long the sampler thread is waited for when it is stopped
#define TEGRA_SAMPLER_STOP_NS 500000000

// The names of the GPU thermal zone and of the GPU power rail. The second of
// each is the one NVIDIA documents for Orin (L4T R36, AGX Orin), and was not
// tried on that hardware.
//
// The power rails are in order of preference. GPU is the rail of the GPU
// alone (AGX Xavier). AGX Orin has no such rail: its GPU and the rest of the
// SoC share one regulator, VDD_GPU_SOC (tegra234-p3701.dtsi), and their power
// cannot be told apart. It is shown, as the power of the GPU and of the SoC,
// only where there is no rail of the GPU alone, as a value is better than
// none. A rail shared with the CPU cores, as VDD_CPU_GPU_CV on Xavier NX,
// Orin NX and Orin Nano (tegra234-p3767.dtsi), is not used: it would show
// the load of the CPU as the power of the GPU.
static const char *const tegra_thermal_zones[] = {"GPU-therm", "gpu-thermal", NULL};
static const char *const tegra_power_rails[] = {"GPU", "VDD_GPU_SOC", NULL};
static const char *const tegra_fan_pwm_hwmons[] = {"pwmfan", NULL};
static const char *const tegra_fan_tach_hwmons[] = {"pwm_tach", NULL};
// The end of the device tree compatible of the encoders and of the decoders,
// e.g. nvidia,tegra194-nvenc for both 154c0000.nvenc and 15a80000.nvenc1
enum tegra_engine_kind { TEGRA_ENCODER, TEGRA_DECODER, TEGRA_ENGINE_KINDS };
static const char *const tegra_engine_compatibles[TEGRA_ENGINE_KINDS] = {"-nvenc", "-nvdec"};

// Where the files are read. Only the tests point these elsewhere.
static const char *tegra_gk20a_driver_dir = "/sys/bus/platform/drivers/gk20a";
static const char *tegra_platform_devices_dir = "/sys/bus/platform/devices";
static const char *tegra_thermal_class_dir = "/sys/class/thermal";
static const char *tegra_hwmon_class_dir = "/sys/class/hwmon";
static const char *tegra_nvmap_clients_file = "/sys/kernel/debug/nvmap/iovmm/clients";
static const char *tegra_emc_clk_dir = "/sys/kernel/debug/clk/emc";
static const char *tegra_emc_bpmp_clk_dir = "/sys/kernel/debug/bpmp/debug/clk/emc";
static const char *tegra_emc_cap_dir = "/sys/kernel/nvpmodel_emc_cap";
static const char *tegra_proc_dir = "/proc";
// Nominal time between two reads of the load files of the video engines, in
// nanoseconds. Zero keeps the sampler thread from being started.
static long tegra_sampler_interval_ns = 20000000;
// Longest time the sampler thread leaves the cycle counters of the GPU unread,
// so that a refresh interval longer than TEGRA_COUNTERS_FIRST_INTERVAL_NS, or
// than the time the counters take to wrap, is still measured by differences
// that can be trusted.
// It has to stay below TEGRA_COUNTERS_FIRST_INTERVAL_NS. A read of the
// counters keeps a powered GPU from being power gated for the railgate delay
// of nvgpu (500 ms on gv11b), so the reads are kept well apart.
static uint64_t tegra_counters_period_ns = UINT64_C(1500000000);

// The instances of one kind of video engine. Xavier has two encoders (nvenc,
// nvenc1) and two decoders (nvdec, nvdec1).
struct tegra_engines {
  unsigned count;
  char load_path[TEGRA_MAX_VIDEO_ENGINES][TEGRA_PATH_MAX]; // /sys/bus/platform/devices/<address>.<engine>/load
  int load_fd[TEGRA_MAX_VIDEO_ENGINES];                    // Kept open by the one that reads them
  // The complete reads since the last refresh, under the lock of the sampler
  unsigned long long load_sum[TEGRA_MAX_VIDEO_ENGINES]; // Per mille
  unsigned sweeps;
};

// The reads of the cycle counters of the GPU, by the refresh and by the
// sampler thread, and the differences they gave since the last refresh.
struct tegra_counters {
  bool read;                              // The counters were read at least once
  uint64_t last_read_ns;                  // Time of the last read, whatever it gave
  bool valid;                             // The last read can be compared with the next one
  unsigned long long busy, total;         // The last valid read
  uint64_t time_ns;                       // Time of the last valid read
  double total_cycles_per_ns;             // Rate of the total counter at the last difference used, 0 when unknown
  unsigned long long busy_sum, total_sum; // The differences used since the last refresh
};

// The thread that reads the load of the video engines and, now and then, the
// cycle counters of the GPU, and what it shares with the refresh. It is
// allocated apart from the device, as a thread that does not come back from a
// read outlives it.
struct tegra_sampler {
  pthread_mutex_t lock;
  pthread_cond_t cond; // The thread is asked to stop, or has stopped
  pthread_t thread;
  bool started;
  bool stop, stopped, abandoned; // Under the lock
  struct tegra_engines engines[TEGRA_ENGINE_KINDS];
  char device_path[TEGRA_PATH_MAX]; // Of the GPU, for its counters file
  bool has_counters;                // The GPU had a counters file when the sampler was made
  struct tegra_counters counters;   // Under the lock
};

struct gpu_info_tegra {
  struct gpu_info base;
  char device_path[TEGRA_PATH_MAX];  // /sys/bus/platform/drivers/gk20a/<address>.<chip>
  char thermal_path[TEGRA_PATH_MAX]; // /sys/class/thermal/thermal_zoneN, empty when absent
  char fan_pwm_path[TEGRA_PATH_MAX]; // /sys/class/hwmon/hwmonN of the PWM fan, empty when absent
  char fan_rpm_path[TEGRA_PATH_MAX]; // /sys/class/hwmon/hwmonN of the fan tachometer, empty when absent
  char power_path[TEGRA_PATH_MAX];   // /sys/class/hwmon/hwmonN of the power monitor, empty when absent
  unsigned power_channel;            // Channel of the GPU rail on the power monitor, from 1
  char chip[32];                     // GPU chip name of nvgpu, e.g. gv11b
  // The video engines found, which each sampler copies
  struct tegra_engines engines[TEGRA_ENGINE_KINDS];
  struct tegra_sampler *sampler;  // NULL when it could not be allocated
  bool sampler_failed;            // The thread could not be started
  struct tegra_counters counters; // The reads of the counters while there is no sampler
};

static bool gpuinfo_tegra_init(void);
static void gpuinfo_tegra_shutdown(void);
static const char *gpuinfo_tegra_last_error_string(void);
static bool gpuinfo_tegra_get_device_handles(struct list_head *devices, unsigned *count);
static void gpuinfo_tegra_populate_static_info(struct gpu_info *_gpu_info);
static void gpuinfo_tegra_refresh_dynamic_info(struct gpu_info *_gpu_info);
static void gpuinfo_tegra_get_running_processes(struct gpu_info *_gpu_info);
static void gpuinfo_tegra_set_monitored(struct gpu_info *_gpu_info, bool monitored);

struct gpu_vendor gpu_vendor_tegra = {
    .init = gpuinfo_tegra_init,
    .shutdown = gpuinfo_tegra_shutdown,
    .last_error_string = gpuinfo_tegra_last_error_string,
    .get_device_handles = gpuinfo_tegra_get_device_handles,
    .populate_static_info = gpuinfo_tegra_populate_static_info,
    .refresh_dynamic_info = gpuinfo_tegra_refresh_dynamic_info,
    .refresh_running_processes = gpuinfo_tegra_get_running_processes,
    .set_monitored = gpuinfo_tegra_set_monitored,
    .name = "Tegra",
};

// The one GPU reported, NULL before the enumeration and after the shutdown
static struct gpu_info_tegra *tegra_gpu;

__attribute__((constructor)) static void init_extract_gpuinfo_tegra(void) { register_gpu_vendor(&gpu_vendor_tegra); }

static uint64_t tegra_monotonic_ns(void) {
  struct timespec now;
  clock_gettime(CLOCK_MONOTONIC, &now);
  return (uint64_t)now.tv_sec * UINT64_C(1000000000) + (uint64_t)now.tv_nsec;
}

// The PIDs of the nvmap client list are those of the initial PID namespace. In
// another one, as in a container given the debugfs of its host, such a PID
// names another process or none. The namespace of this process is the initial
// one when its inode is the one the kernel reserves for it; without a /proc
// showing this process it cannot be told.
static bool tegra_pid_namespace_is_initial(void) {
  struct stat namespace_stat;
  return stat("/proc/self/ns/pid", &namespace_stat) == 0 && namespace_stat.st_ino == TEGRA_INITIAL_PID_NAMESPACE_INODE;
}

// The tests replace the clock and the namespace check.
static uint64_t (*tegra_clock_ns)(void) = tegra_monotonic_ns;
static bool (*tegra_in_initial_pid_namespace)(void) = tegra_pid_namespace_is_initial;

// Builds a path, false when it does not fit.
__attribute__((format(printf, 3, 4))) static bool tegra_path(char *path, size_t size, const char *format, ...) {
  va_list args;
  va_start(args, format);
  int written = vsnprintf(path, size, format, args);
  va_end(args);
  if (written < 0 || (size_t)written >= size) {
    if (size)
      path[0] = '\0';
    return false;
  }
  return true;
}

// First line of a file, without its end of line. False when the line does not
// fit: a part of a value is not a value.
static bool tegra_read_line(const char *directory, const char *file, char *line, size_t size) {
  char path[TEGRA_PATH_MAX];
  if (!directory[0] || !tegra_path(path, sizeof(path), "%s/%s", directory, file))
    return false;
  FILE *fp = fopen(path, "r");
  if (!fp)
    return false;
  bool ok = fgets(line, size, fp) != NULL;
  if (ok) {
    size_t length = strcspn(line, "\n");
    // Without an end of line, the line is complete only at the end of the file.
    ok = line[length] == '\n' || fgetc(fp) == EOF;
    line[length] = '\0';
  }
  fclose(fp);
  return ok;
}

// An unsigned number from its first digit to the end of the string. A negative
// number, which a temperature can be, is refused rather than read as a large
// one.
static bool tegra_parse_ull(const char *string, unsigned long long *value) {
  char *endptr;
  if (!isdigit((unsigned char)string[0]))
    return false;
  errno = 0;
  *value = strtoull(string, &endptr, 10);
  return !errno && *endptr == '\0';
}

// An unsigned number alone on the first line of a file.
static bool tegra_read_ull(const char *directory, const char *file, unsigned long long *value) {
  char line[32];
  return tegra_read_line(directory, file, line, sizeof(line)) && tegra_parse_ull(line, value);
}

// Whether a file holds one of the expected lines, e.g. the name of a hwmon device.
static bool tegra_file_is(const char *directory, const char *file, const char *const *expected) {
  char content[64];
  if (!tegra_read_line(directory, file, content, sizeof(content)))
    return false;
  for (; *expected; ++expected) {
    if (!strcmp(content, *expected))
      return true;
  }
  return false;
}

// Finds the entry of a class directory (thermal zone, hwmon device) whose
// attribute has an expected content, e.g. the thermal zone of type GPU-therm.
static void tegra_find_class_entry(const char *class_dir, const char *entry_prefix, const char *attribute,
                                   const char *const *expected, char *found, size_t found_size) {
  found[0] = '\0';
  DIR *dir = opendir(class_dir);
  if (!dir)
    return;
  struct dirent *entry;
  while (!found[0] && (entry = readdir(dir))) {
    char path[TEGRA_PATH_MAX];
    if (!strncmp(entry->d_name, entry_prefix, strlen(entry_prefix)) &&
        tegra_path(path, sizeof(path), "%s/%s", class_dir, entry->d_name) && tegra_file_is(path, attribute, expected))
      tegra_path(found, found_size, "%s", path);
  }
  closedir(dir);
}

// Whether a file of a device exists, e.g. the link to its driver when it is bound.
static bool tegra_device_has(const char *device_path, const char *file) {
  char path[TEGRA_PATH_MAX];
  return tegra_path(path, sizeof(path), "%s/%s", device_path, file) && access(path, F_OK) == 0;
}

// The devices bound to the driver are the links of its directory to a device
// of a bus. Its other entries (bind, uevent, the link to the module) are not.
static bool tegra_is_gpu_device(const char *name, char *device_path, size_t size) {
  struct stat link_stat;
  return name[0] != '.' && tegra_path(device_path, size, "%s/%s", tegra_gk20a_driver_dir, name) &&
         lstat(device_path, &link_stat) == 0 && S_ISLNK(link_stat.st_mode) &&
         tegra_device_has(device_path, "subsystem");
}

// The first device tree compatible of a platform device that ends as asked,
// from the OF_COMPATIBLE_<n> lines of its uevent file, e.g. nvidia,gv11b. An
// empty end gives the first compatible. False when none does, or it does not fit.
static bool tegra_compatible(const char *device_path, const char *end, char *compatible, size_t size) {
  static const char key[] = "OF_COMPATIBLE_";
  char path[TEGRA_PATH_MAX], *line = NULL;
  size_t line_size = 0;
  ssize_t length;
  bool found = false;
  if (!tegra_path(path, sizeof(path), "%s/uevent", device_path))
    return false;
  FILE *fp = fopen(path, "r");
  if (!fp)
    return false;
  while (!found && (length = getline(&line, &line_size, fp)) != -1) {
    // OF_COMPATIBLE_N holds the number of compatibles, not a compatible.
    const char *value = strchr(line, '=');
    if (strncmp(line, key, sizeof(key) - 1) || !isdigit((unsigned char)line[sizeof(key) - 1]) || !value)
      continue;
    line[strcspn(line, "\n")] = '\0';
    size_t value_length = strlen(++value), end_length = strlen(end);
    found = value_length >= end_length && !strcmp(value + value_length - end_length, end) &&
            tegra_path(compatible, size, "%s", value);
  }
  free(line);
  fclose(fp);
  return found;
}

// nvgpu registers one devfreq device, named like the GPU device, under it.
static bool tegra_find_devfreq(const struct gpu_info_tegra *gpu_info, char *devfreq_path, size_t size) {
  char devfreq_dir[TEGRA_PATH_MAX];
  devfreq_path[0] = '\0';
  if (!tegra_path(devfreq_dir, sizeof(devfreq_dir), "%s/devfreq", gpu_info->device_path))
    return false;
  DIR *dir = opendir(devfreq_dir);
  if (!dir)
    return false;
  struct dirent *entry;
  while (!devfreq_path[0] && (entry = readdir(dir))) {
    if (entry->d_name[0] != '.')
      tegra_path(devfreq_path, size, "%s/%s", devfreq_dir, entry->d_name);
  }
  closedir(dir);
  return devfreq_path[0] != '\0';
}

// Whether the channel of a hwmon device is one of the rails asked for on an INA3221.
static bool tegra_is_power_rail(const char *hwmon_path, unsigned channel, const char *const *rails) {
  static const char *const power_hwmons[] = {TEGRA_POWER_HWMON, NULL};
  char file[32];
  snprintf(file, sizeof(file), "in%u_label", channel);
  return channel && tegra_file_is(hwmon_path, "name", power_hwmons) && tegra_file_is(hwmon_path, file, rails);
}

// The rail of the GPU on the INA3221 power monitors, found by its label, which
// comes from the device tree: the first of tegra_power_rails that a monitor
// has. The driver of Linux for Tegra only lets root read the monitors: for
// another user no rail is found and no power is shown.
static void tegra_find_power_rail(struct gpu_info_tegra *gpu_info) {
  gpu_info->power_path[0] = '\0';
  gpu_info->power_channel = 0;
  for (const char *const *rail = tegra_power_rails; *rail && !gpu_info->power_channel; ++rail) {
    const char *const rails[] = {*rail, NULL};
    DIR *dir = opendir(tegra_hwmon_class_dir);
    if (!dir)
      return;
    struct dirent *entry;
    while (!gpu_info->power_channel && (entry = readdir(dir))) {
      char path[TEGRA_PATH_MAX];
      if (strncmp(entry->d_name, "hwmon", strlen("hwmon")) ||
          !tegra_path(path, sizeof(path), "%s/%s", tegra_hwmon_class_dir, entry->d_name))
        continue;
      for (unsigned channel = 1; channel <= TEGRA_POWER_CHANNELS && !gpu_info->power_channel; ++channel) {
        if (tegra_is_power_rail(path, channel, rails) &&
            tegra_path(gpu_info->power_path, sizeof(gpu_info->power_path), "%s", path))
          gpu_info->power_channel = channel;
      }
    }
    closedir(dir);
  }
}

// The name of the temperature file of a trip point from the name of its type
// file, trip_point_<digits>_type. False for any other name.
static bool tegra_trip_point_temp_file(const char *type_file, char *temp_file, size_t size) {
  static const char prefix[] = "trip_point_", suffix[] = "_type";
  if (strncmp(type_file, prefix, sizeof(prefix) - 1))
    return false;
  size_t digits = strspn(type_file + sizeof(prefix) - 1, "0123456789");
  return digits && !strcmp(type_file + sizeof(prefix) - 1 + digits, suffix) &&
         tegra_path(temp_file, size, "%.*s_temp", (int)(sizeof(prefix) - 1 + digits), type_file);
}

// Trip points of the GPU thermal zone, in millidegrees Celsius, rounded down:
// a passive one is where the kernel starts throttling, a critical one where
// it shuts the system down. The lowest of each type is the one reached first;
// a trip point that cannot be read is left out.
static void tegra_read_trip_points(struct gpu_info_tegra *gpu_info) {
  struct gpuinfo_static_info *static_info = &gpu_info->base.static_info;
  RESET_GPUINFO_STATIC(static_info, temperature_shutdown_threshold);
  RESET_GPUINFO_STATIC(static_info, temperature_slowdown_threshold);
  DIR *dir = gpu_info->thermal_path[0] ? opendir(gpu_info->thermal_path) : NULL;
  if (!dir)
    return;
  struct dirent *entry;
  while ((entry = readdir(dir))) {
    char temp_file[64], type[32];
    unsigned long long millidegrees;
    if (!tegra_trip_point_temp_file(entry->d_name, temp_file, sizeof(temp_file)) ||
        !tegra_read_line(gpu_info->thermal_path, entry->d_name, type, sizeof(type)) ||
        !tegra_read_ull(gpu_info->thermal_path, temp_file, &millidegrees) || millidegrees / 1000 > UINT_MAX)
      continue;
    unsigned degrees = (unsigned)(millidegrees / 1000);
    if (!strcmp(type, "critical") && (!GPUINFO_STATIC_FIELD_VALID(static_info, temperature_shutdown_threshold) ||
                                      degrees < static_info->temperature_shutdown_threshold))
      SET_GPUINFO_STATIC(static_info, temperature_shutdown_threshold, degrees);
    else if (!strcmp(type, "passive") && (!GPUINFO_STATIC_FIELD_VALID(static_info, temperature_slowdown_threshold) ||
                                          degrees < static_info->temperature_slowdown_threshold))
      SET_GPUINFO_STATIC(static_info, temperature_slowdown_threshold, degrees);
  }
  closedir(dir);
}

// The thermal zones and the hwmon devices are numbered in the order they
// appear, which a driver bound again changes. A path found earlier is only
// used while it still names what it was found for, and is searched again
// otherwise. The trip points are read again when the thermal zone is.
static void tegra_check_sensors(struct gpu_info_tegra *gpu_info) {
  if (!tegra_file_is(gpu_info->thermal_path, "type", tegra_thermal_zones)) {
    tegra_find_class_entry(tegra_thermal_class_dir, "thermal_zone", "type", tegra_thermal_zones, gpu_info->thermal_path,
                           sizeof(gpu_info->thermal_path));
    tegra_read_trip_points(gpu_info);
  }
  if (!tegra_file_is(gpu_info->fan_pwm_path, "name", tegra_fan_pwm_hwmons))
    tegra_find_class_entry(tegra_hwmon_class_dir, "hwmon", "name", tegra_fan_pwm_hwmons, gpu_info->fan_pwm_path,
                           sizeof(gpu_info->fan_pwm_path));
  if (!tegra_file_is(gpu_info->fan_rpm_path, "name", tegra_fan_tach_hwmons))
    tegra_find_class_entry(tegra_hwmon_class_dir, "hwmon", "name", tegra_fan_tach_hwmons, gpu_info->fan_rpm_path,
                           sizeof(gpu_info->fan_rpm_path));
  if (!tegra_is_power_rail(gpu_info->power_path, gpu_info->power_channel, tegra_power_rails))
    tegra_find_power_rail(gpu_info);
}

// The video engines are platform devices of their own, beside the GPU: the
// ones bound to a driver whose compatible is the one of an encoder or of a
// decoder, even if their load file can't be read right now. Platform devices
// are named after their address, so that these paths do not change.
//
// The load files come from nvhost (L4T r35 and before). In L4T r36 (JetPack
// 6), the engines are driven by the host1x and tegra-drm drivers of
// nvidia-oot, whose nvdec.c and nvenc.c have no load file: the load of their
// activity monitor is only given to devfreq and to debugfs (usage). So no
// engine is expected to be found there, and no encode or decode utilization
// shown. This was read from the sources, not tried on an Orin.
static void tegra_find_video_engines(struct tegra_engines engines[TEGRA_ENGINE_KINDS]) {
  DIR *dir = opendir(tegra_platform_devices_dir);
  if (!dir)
    return;
  struct dirent *entry;
  while ((entry = readdir(dir))) {
    char path[TEGRA_PATH_MAX], compatible[128];
    if (entry->d_name[0] == '.' ||
        !tegra_path(path, sizeof(path), "%s/%s", tegra_platform_devices_dir, entry->d_name) ||
        !tegra_device_has(path, "driver"))
      continue;
    for (unsigned kind = 0; kind < TEGRA_ENGINE_KINDS; ++kind) {
      struct tegra_engines *group = &engines[kind];
      if (group->count < TEGRA_MAX_VIDEO_ENGINES &&
          tegra_compatible(path, tegra_engine_compatibles[kind], compatible, sizeof(compatible)) &&
          tegra_path(group->load_path[group->count], TEGRA_PATH_MAX, "%s/load", path))
        group->count++;
    }
  }
  closedir(dir);
}

// A sampler for the video engines found and the counters of the GPU, without
// its thread. NULL when out of memory, or when its condition variable can't
// use the monotonic clock.
static struct tegra_sampler *tegra_sampler_new(const struct tegra_engines engines[TEGRA_ENGINE_KINDS],
                                               const char *device_path) {
  struct tegra_sampler *sampler = calloc(1, sizeof(*sampler));
  pthread_condattr_t attributes;
  if (!sampler || pthread_condattr_init(&attributes)) {
    free(sampler);
    return NULL;
  }
  // The waits are timeouts, so they must use a clock that can't be set.
  bool ok = pthread_condattr_setclock(&attributes, CLOCK_MONOTONIC) == 0 &&
            pthread_cond_init(&sampler->cond, &attributes) == 0;
  pthread_condattr_destroy(&attributes);
  if (!ok || pthread_mutex_init(&sampler->lock, NULL)) {
    if (ok)
      pthread_cond_destroy(&sampler->cond);
    free(sampler);
    return NULL;
  }
  for (unsigned kind = 0; kind < TEGRA_ENGINE_KINDS; ++kind) {
    sampler->engines[kind].count = engines[kind].count;
    memcpy(sampler->engines[kind].load_path, engines[kind].load_path, sizeof(engines[kind].load_path));
    for (unsigned i = 0; i < TEGRA_MAX_VIDEO_ENGINES; ++i)
      sampler->engines[kind].load_fd[i] = -1;
  }
  snprintf(sampler->device_path, sizeof(sampler->device_path), "%s", device_path);
  sampler->has_counters = tegra_device_has(device_path, "counters");
  return sampler;
}

// Frees a sampler whose thread does not run.
static void tegra_sampler_free(struct tegra_sampler *sampler) {
  for (unsigned kind = 0; kind < TEGRA_ENGINE_KINDS; ++kind) {
    for (unsigned i = 0; i < TEGRA_MAX_VIDEO_ENGINES; ++i) {
      if (sampler->engines[kind].load_fd[i] >= 0)
        close(sampler->engines[kind].load_fd[i]);
    }
  }
  pthread_cond_destroy(&sampler->cond);
  pthread_mutex_destroy(&sampler->lock);
  free(sampler);
}

// One read of the load file of a video engine, in per mille. The files are
// read fifty times a second: they are kept open and read again from their
// start, which costs a fraction of opening them each time. A file that fails
// is opened again at the next read. A value above 1000 is rejected.
//
// Reading this often does not keep the engines powered, unlike reading the
// counters of the GPU (see gpuinfo_tegra_refresh_dynamic_info()). In nvhost
// of L4T r35, the load file (nvhost_scale_load_show()) only calls
// host1x_actmon_avg_norm(), which takes no runtime PM reference on the
// engine. While the engine is powered off, its activity monitor is not
// ACTMON_READY (the runtime suspend of the engine deinitializes it), and the
// read returns 0 without touching the hardware. While the engine is on, the
// read holds host1x, which the engine needs anyway, for the time of one
// register read: host1x can then stay up for at most its autosuspend delay
// (50 ms on Tegra194) after the engine goes off. What remains is the CPU time
// of four reads every 20 ms.
static bool tegra_read_engine_load(struct tegra_engines *engines, unsigned i, unsigned long long *load) {
  char line[32];
  if (engines->load_fd[i] < 0)
    engines->load_fd[i] = open(engines->load_path[i], O_RDONLY | O_CLOEXEC);
  if (engines->load_fd[i] < 0)
    return false;
  ssize_t length = pread(engines->load_fd[i], line, sizeof(line) - 1, 0);
  if (length <= 0) {
    close(engines->load_fd[i]);
    engines->load_fd[i] = -1;
    return false;
  }
  line[length] = '\0';
  // A line that does not fit is not a number.
  if (length == sizeof(line) - 1 && !strchr(line, '\n'))
    return false;
  line[strcspn(line, "\n")] = '\0';
  return tegra_parse_ull(line, load) && *load <= TEGRA_LOAD_MAX;
}

// Reads the load of every video engine once. The reads of a kind of engine
// only count when all its instances were read in this pass: the one that was
// not may be the busy one.
static void tegra_sampler_sweep(struct tegra_sampler *sampler) {
  for (unsigned kind = 0; kind < TEGRA_ENGINE_KINDS; ++kind) {
    struct tegra_engines *engines = &sampler->engines[kind];
    unsigned long long load[TEGRA_MAX_VIDEO_ENGINES];
    bool complete = engines->count > 0;
    for (unsigned i = 0; i < engines->count; ++i)
      complete = tegra_read_engine_load(engines, i, &load[i]) && complete;
    if (!complete)
      continue;
    pthread_mutex_lock(&sampler->lock);
    for (unsigned i = 0; i < engines->count; ++i)
      engines->load_sum[i] += load[i];
    engines->sweeps++;
    pthread_mutex_unlock(&sampler->lock);
  }
}

// The two numbers of the counters file of the GPU: the cycles it was busy and
// the cycles gone by, in this order (counters_show() of nvgpu prints the idle
// counters 1 and 2 of the PMU, which gk20a_pmu_init_perfmon_counter() sets up
// for it).
static bool tegra_read_counters(const char *device_path, unsigned long long *busy, unsigned long long *total) {
  char line[64];
  if (!tegra_read_line(device_path, "counters", line, sizeof(line)))
    return false;
  char *space = strchr(line, ' ');
  if (!space)
    return false;
  *space = '\0';
  return tegra_parse_ull(line, busy) && tegra_parse_ull(space + 1, total) && *busy <= TEGRA_COUNTER_MASK &&
         *total <= TEGRA_COUNTER_MASK;
}

// Adds a read of the counters, made at a time now, to those before it.
//
// The counters are 31 bits wide and start again from zero when full, when the
// GPU is powered on again, and when anybody reads the counters_reset file; the
// file reads "0 0" while the GPU is powered off. The difference of two reads,
// modulo 2^31, is right only if the counters wrapped at most once and were
// not reset in between. So:
//   - when the rate of the total counter is known, a difference is used if
//     the total counter grew by what that rate gives over the elapsed time,
//     within 25%, and by less than half its range. The rate is the one of the
//     last difference used;
//   - while no rate is known, a difference is used as it is, if the reads are
//     at most TEGRA_COUNTERS_FIRST_INTERVAL_NS apart and the total counter
//     grew by less than half its range: this assumes that the counter did not
//     wrap twice in that time, and that it was not reset in between, which
//     can't be checked. No counter grows by half its range in that time, so
//     this limit only rejects a difference that went backwards: both readers
//     take the time before reading, so one can read after the other while
//     having taken its time before;
//   - a difference that is not used, or a read that fails or says "0 0",
//     makes the rate unknown again.
// The sampler thread reads the counters at least every
// tegra_counters_period_ns, so that the reads stay that close whatever the
// time between two refreshes. A read whose time is older than the last read,
// because the other reader read in the meantime, is left out.
static void tegra_counters_add(struct tegra_counters *counters, bool read, unsigned long long busy,
                               unsigned long long total, uint64_t now) {
  if (counters->read && now <= counters->last_read_ns)
    return;
  counters->read = true;
  counters->last_read_ns = now;
  bool was_valid = counters->valid, used = false;
  counters->valid = read && (busy || total);
  if (counters->valid && was_valid && now > counters->time_ns) {
    uint64_t elapsed = now - counters->time_ns;
    unsigned long long busy_delta = (busy - counters->busy) & TEGRA_COUNTER_MASK;
    unsigned long long total_delta = (total - counters->total) & TEGRA_COUNTER_MASK;
    double expected = counters->total_cycles_per_ns * (double)elapsed;
    double difference = (double)total_delta - expected;
    if (counters->total_cycles_per_ns > 0.)
      used =
          expected <= (double)(TEGRA_COUNTER_MASK / 2) && difference <= expected / 4. && -difference <= expected / 4.;
    else
      used = elapsed <= TEGRA_COUNTERS_FIRST_INTERVAL_NS && total_delta <= TEGRA_COUNTER_MASK / 2;
    used = used && total_delta && busy_delta <= total_delta;
    if (used) {
      counters->busy_sum += busy_delta;
      counters->total_sum += total_delta;
      counters->total_cycles_per_ns = (double)total_delta / (double)elapsed;
    }
  }
  if (!used)
    counters->total_cycles_per_ns = 0.;
  if (counters->valid) {
    counters->busy = busy;
    counters->total = total;
    counters->time_ns = now;
  }
}

// The share of busy cycles in the differences used since the last refresh, in
// percent. The sums are then reset. False when no difference was used.
static bool tegra_counters_take(struct tegra_counters *counters, unsigned *rate) {
  unsigned long long busy = counters->busy_sum, total = counters->total_sum;
  counters->busy_sum = counters->total_sum = 0;
  if (!total)
    return false;
  *rate = (unsigned)((busy * 100 + total / 2) / total);
  return true;
}

// Reads the counters from the sampler thread, if nobody read them for
// tegra_counters_period_ns. Returns the time until the next read is due.
static uint64_t tegra_sampler_counters_step(struct tegra_sampler *sampler) {
  uint64_t now = tegra_clock_ns();
  pthread_mutex_lock(&sampler->lock);
  const struct tegra_counters *counters = &sampler->counters;
  uint64_t since = counters->read && now > counters->last_read_ns ? now - counters->last_read_ns : 0;
  bool due = !counters->read || since >= tegra_counters_period_ns;
  pthread_mutex_unlock(&sampler->lock);
  if (!due)
    return tegra_counters_period_ns - since;
  unsigned long long busy = 0, total = 0;
  bool read = tegra_read_counters(sampler->device_path, &busy, &total);
  pthread_mutex_lock(&sampler->lock);
  tegra_counters_add(&sampler->counters, read, busy, total, now);
  pthread_mutex_unlock(&sampler->lock);
  return tegra_counters_period_ns;
}

// The load file of a video engine is one read of the averaged count of its
// hardware activity monitor, which the driver sets to a sample period of 80
// microseconds (host1x_actmon_t194.c): it covers a short time, not the time
// between two refreshes, and one read per refresh shows an engine that
// decodes a camera stream as idle most of the time. Nothing counts the busy
// time of these engines, so this thread reads the files at a nominal 20 ms
// and a refresh reports the mean of the reads since the previous one. Only
// this thread reads them, so a read that never returns blocks neither a
// refresh nor the exit of nvtop.
//
// The same thread reads the cycle counters of the GPU when the refreshes leave
// them unread for too long (tegra_counters_period_ns). Without video engines,
// it sleeps until the next read of the counters is due.
static void *tegra_sampler_main(void *arg) {
  struct tegra_sampler *sampler = arg;
  bool has_engines = sampler->engines[TEGRA_ENCODER].count + sampler->engines[TEGRA_DECODER].count > 0;
  pthread_mutex_lock(&sampler->lock);
  while (!sampler->stop) {
    pthread_mutex_unlock(&sampler->lock);
    uint64_t delay_ns = UINT64_MAX;
    if (has_engines) {
      tegra_sampler_sweep(sampler);
      delay_ns = (uint64_t)tegra_sampler_interval_ns;
    }
    if (sampler->has_counters) {
      uint64_t counters_ns = tegra_sampler_counters_step(sampler);
      if (counters_ns < delay_ns)
        delay_ns = counters_ns;
    }
    uint64_t wake_ns = tegra_monotonic_ns() + delay_ns;
    struct timespec wake = {.tv_sec = wake_ns / 1000000000, .tv_nsec = wake_ns % 1000000000};
    pthread_mutex_lock(&sampler->lock);
    while (!sampler->stop && pthread_cond_timedwait(&sampler->cond, &sampler->lock, &wake) == 0)
      ;
  }
  bool abandoned = sampler->abandoned;
  sampler->stopped = true;
  pthread_cond_broadcast(&sampler->cond);
  pthread_mutex_unlock(&sampler->lock);
  // Nobody waits for this thread any more, so it frees its sampler itself.
  if (abandoned)
    tegra_sampler_free(sampler);
  return NULL;
}

// Starts the sampler thread, with every signal blocked, so that signals are
// delivered to the main thread of nvtop, which they have to interrupt.
static void tegra_sampler_start(struct gpu_info_tegra *gpu_info) {
  // A sampler that could not be allocated before is tried again.
  if (!gpu_info->sampler)
    gpu_info->sampler = tegra_sampler_new(gpu_info->engines, gpu_info->device_path);
  struct tegra_sampler *sampler = gpu_info->sampler;
  if (!sampler || sampler->started || gpu_info->sampler_failed || tegra_sampler_interval_ns <= 0 ||
      !(sampler->engines[TEGRA_ENCODER].count + sampler->engines[TEGRA_DECODER].count || sampler->has_counters))
    return;
  sigset_t all_signals, previous_signals;
  sigfillset(&all_signals);
  bool masked = pthread_sigmask(SIG_BLOCK, &all_signals, &previous_signals) == 0;
  if (!masked || pthread_create(&sampler->thread, NULL, tegra_sampler_main, sampler) != 0)
    gpu_info->sampler_failed = true; // The video engines then have no utilization
  else
    sampler->started = true;
  if (masked)
    pthread_sigmask(SIG_SETMASK, &previous_signals, NULL);
}

// Stops the sampler thread and forgets what it read. A thread that is inside
// a read cannot be interrupted: it is waited for half a second, then left
// alone with its sampler, which it frees when the read returns, and the device
// gets a new one, made from the engines the device keeps. Without memory for
// it, the next refresh tries again.
static void tegra_sampler_stop(struct gpu_info_tegra *gpu_info) {
  struct tegra_sampler *sampler = gpu_info->sampler;
  if (!sampler)
    return;
  // An abandoned thread frees its sampler as soon as its read returns, which
  // can be right after the lock is released: its thread handle is taken
  // before. The replacement has no read of the counters: the next refresh
  // starts over.
  struct tegra_sampler *replacement = tegra_sampler_new(gpu_info->engines, gpu_info->device_path);
  if (sampler->started) {
    uint64_t deadline_ns = tegra_monotonic_ns() + TEGRA_SAMPLER_STOP_NS;
    struct timespec deadline = {.tv_sec = deadline_ns / 1000000000, .tv_nsec = deadline_ns % 1000000000};
    pthread_t thread = sampler->thread;
    pthread_mutex_lock(&sampler->lock);
    sampler->stop = true;
    pthread_cond_broadcast(&sampler->cond);
    while (!sampler->stopped && pthread_cond_timedwait(&sampler->cond, &sampler->lock, &deadline) == 0)
      ;
    bool abandoned = !sampler->stopped;
    sampler->abandoned = abandoned;
    pthread_mutex_unlock(&sampler->lock);
    gpu_info->sampler = replacement;
    if (abandoned) {
      pthread_detach(thread);
      return;
    }
    pthread_join(thread, NULL);
  }
  gpu_info->sampler = replacement;
  tegra_sampler_free(sampler);
}

// Utilization of one kind of video engine since the last refresh, in percent,
// from the complete reads of the sampler, which are then reset. As a stream runs on
// one instance, the rate is the average of the instances, and busiest is the
// instance with the highest mean, not the highest read. Both are rounded once,
// from the exact means. False when there was no complete read.
static bool tegra_take_engines_rate(struct tegra_sampler *sampler, enum tegra_engine_kind kind, unsigned *average,
                                    unsigned *busiest) {
  struct tegra_engines *engines = &sampler->engines[kind];
  double sum = 0., highest = 0.;
  pthread_mutex_lock(&sampler->lock);
  unsigned sweeps = engines->sweeps;
  for (unsigned i = 0; sweeps && i < engines->count; ++i) {
    double per_mille = (double)engines->load_sum[i] / sweeps;
    if (per_mille > highest)
      highest = per_mille;
    sum += per_mille;
    engines->load_sum[i] = 0;
  }
  engines->sweeps = 0;
  pthread_mutex_unlock(&sampler->lock);
  if (!sweeps)
    return false;
  *average = (unsigned)(sum / engines->count / 10. + .5);
  *busiest = (unsigned)(highest / 10. + .5);
  return true;
}

// Utilization of the GPU, in percent.
//
// The load file is a sample of a short time: each read asks the PMU firmware,
// which the driver sets to a sample period of 16.7 ms (pmu_perfmon.c), and a
// GPU running inference read anything from 0 to 900 per mille from one read to
// the next. The counters file covers the whole time between two refreshes: it
// has the cycles the GPU was busy and the total cycles, counted by the PMU.
// The utilization is the ratio of how much each grew since the previous
// refresh, over the differences used between the reads of the refresh and
// those of the sampler thread (see tegra_counters_add()).
//
// Whenever no difference is used, the load file is read once. It reads 0
// while the GPU is powered off, which is the right value.
static bool tegra_gpu_utilization(struct gpu_info_tegra *gpu_info, unsigned *rate) {
  unsigned long long busy = 0, total = 0, load;
  uint64_t now = tegra_clock_ns();
  bool read = tegra_read_counters(gpu_info->device_path, &busy, &total), used;
  struct tegra_sampler *sampler = gpu_info->sampler;
  if (sampler) {
    pthread_mutex_lock(&sampler->lock);
    tegra_counters_add(&sampler->counters, read, busy, total, now);
    used = tegra_counters_take(&sampler->counters, rate);
    pthread_mutex_unlock(&sampler->lock);
  } else {
    tegra_counters_add(&gpu_info->counters, read, busy, total, now);
    used = tegra_counters_take(&gpu_info->counters, rate);
  }
  if (used)
    return true;

  // A value above 1000 per mille is not a valid load.
  if (!tegra_read_ull(gpu_info->device_path, "load", &load) || load > TEGRA_LOAD_MAX)
    return false;
  *rate = (unsigned)((load + 5) / 10);
  return true;
}

bool gpuinfo_tegra_init(void) { return access(tegra_gk20a_driver_dir, F_OK) == 0; }

void gpuinfo_tegra_shutdown(void) {
  if (!tegra_gpu)
    return;
  tegra_sampler_stop(tegra_gpu);
  if (tegra_gpu->sampler)
    tegra_sampler_free(tegra_gpu->sampler);
  free(tegra_gpu);
  tegra_gpu = NULL;
}

// The backend has no error to tell: what cannot be read is not shown.
const char *gpuinfo_tegra_last_error_string(void) { return "Tegra error"; }

bool gpuinfo_tegra_get_device_handles(struct list_head *devices, unsigned *count) {
  *count = 0;
  // Enumerating twice would leak the device of the first time.
  if (tegra_gpu)
    return false;
  DIR *dir = opendir(tegra_gk20a_driver_dir);
  if (!dir)
    return false;

  // The first device in the order of the names, whatever the order of the directory
  struct dirent *entry;
  char device_path[TEGRA_PATH_MAX], first_device_path[TEGRA_PATH_MAX] = "";
  while ((entry = readdir(dir))) {
    if (tegra_is_gpu_device(entry->d_name, device_path, sizeof(device_path)) &&
        (!first_device_path[0] || strcmp(device_path, first_device_path) < 0))
      snprintf(first_device_path, sizeof(first_device_path), "%s", device_path);
  }
  closedir(dir);
  if (!first_device_path[0])
    return true;

  struct gpu_info_tegra *gpu_info = calloc(1, sizeof(*gpu_info));
  if (!gpu_info)
    return false;
  gpu_info->base.vendor = &gpu_vendor_tegra;
  snprintf(gpu_info->device_path, sizeof(gpu_info->device_path), "%s", first_device_path);
  // The chip name is the first compatible of the GPU without its vendor.
  char compatible[sizeof(gpu_info->chip)];
  if (tegra_compatible(gpu_info->device_path, "", compatible, sizeof(compatible))) {
    const char *comma = strchr(compatible, ',');
    snprintf(gpu_info->chip, sizeof(gpu_info->chip), "%s", comma ? comma + 1 : compatible);
  }
  tegra_find_video_engines(gpu_info->engines);
  gpu_info->sampler = tegra_sampler_new(gpu_info->engines, gpu_info->device_path);
  list_add_tail(&gpu_info->base.list, devices);
  tegra_gpu = gpu_info;

  *count = 1;
  return true;
}

void gpuinfo_tegra_populate_static_info(struct gpu_info *_gpu_info) {
  struct gpu_info_tegra *gpu_info = container_of(_gpu_info, struct gpu_info_tegra, base);
  struct gpuinfo_static_info *static_info = &gpu_info->base.static_info;

  static_info->integrated_graphics = true;
  // The encoders and the decoders are engines of their own.
  static_info->encode_decode_shared = false;
  // The GPU has no memory of its own: it allocates from the RAM of the system.
  static_info->memory_shared_with_host = true;
  RESET_ALL(static_info->valid);

  if (gpu_info->chip[0])
    snprintf(static_info->device_name, sizeof(static_info->device_name), "NVIDIA Tegra (%s)", gpu_info->chip);
  else
    snprintf(static_info->device_name, sizeof(static_info->device_name), "NVIDIA Tegra");
  SET_VALID(gpuinfo_device_name_valid, static_info->valid);

  // The SoC has one GPU temperature sensor and the module one fan. Finding
  // the thermal zone reads its trip points.
  gpu_info->thermal_path[0] = '\0';
  tegra_check_sensors(gpu_info);
}

// A clock in Hz rounded to MHz, false when it does not fit.
static bool tegra_hz_to_mhz(unsigned long long hz, unsigned *mhz) {
  unsigned long long rounded = hz / 1000000 + (hz % 1000000 >= 500000);
  if (rounded > UINT_MAX)
    return false;
  *mhz = (unsigned)rounded;
  return true;
}

// A clock in Hz, alone in a file, rounded to MHz. False for a clock that is not
// set, like the "no limit" of the clock framework, which does not fit.
static bool tegra_read_mhz(const char *directory, const char *file, unsigned *mhz) {
  unsigned long long hz;
  return tegra_read_ull(directory, file, &hz) && hz && tegra_hz_to_mhz(hz, mhz);
}

// The GPU has no memory of its own: its memory clock is the one of the RAM,
// the clock emc of the external memory controller. The BPMP firmware sets it,
// and its debugfs has the rate it runs at; the rate the clock framework of
// Linux remembers stands in where that is missing. Both need root. The maximum
// is the lowest of the highest rate of the clock and of the limits set on it:
// the one of the clock framework, and the two of the power mode. Every user
// can read the limits of the power mode, but the maximum is only reported
// with the rate: without a rate, the interface would show the maximum where
// the rate goes.
static void tegra_refresh_memory_clock(struct gpuinfo_dynamic_info *dynamic_info) {
  const struct {
    const char *directory, *file;
  } maxima[] = {
      {tegra_emc_bpmp_clk_dir, "max_rate"},
      {tegra_emc_clk_dir, "clk_max_rate"},
      {tegra_emc_cap_dir, "emc"},
      {tegra_emc_cap_dir, "emc_iso_cap"},
  };
  unsigned rate, lowest = 0;
  if (!tegra_read_mhz(tegra_emc_bpmp_clk_dir, "rate", &rate) && !tegra_read_mhz(tegra_emc_clk_dir, "clk_rate", &rate))
    return;
  SET_GPUINFO_DYNAMIC(dynamic_info, mem_clock_speed, rate);
  for (unsigned i = 0; i < sizeof(maxima) / sizeof(maxima[0]); ++i) {
    if (tegra_read_mhz(maxima[i].directory, maxima[i].file, &rate) && (!lowest || rate < lowest))
      lowest = rate;
  }
  if (lowest)
    SET_GPUINFO_DYNAMIC(dynamic_info, mem_clock_speed_max, lowest);
}

void gpuinfo_tegra_refresh_dynamic_info(struct gpu_info *_gpu_info) {
  struct gpu_info_tegra *gpu_info = container_of(_gpu_info, struct gpu_info_tegra, base);
  struct gpuinfo_dynamic_info *dynamic_info = &gpu_info->base.dynamic_info;
  unsigned long long value;
  unsigned rate;

  RESET_ALL(dynamic_info->valid);
  tegra_check_sensors(gpu_info);

  // The utilization of the whole GPU is the only one there is, so the
  // processes have nothing to add to it.
  //
  // A read of the counters or of the load file of a powered GPU goes through
  // gk20a_busy() and gk20a_idle() in nvgpu, which postpone its power gating by
  // the railgate delay (500 ms on gv11b). Refreshes closer than that keep the
  // GPU powered while nvtop runs; the README tells the users.
  gpu_info->base.gpu_util_rate_measured = false;
  if (tegra_gpu_utilization(gpu_info, &rate)) {
    SET_GPUINFO_DYNAMIC(dynamic_info, gpu_util_rate, rate);
    gpu_info->base.gpu_util_rate_measured = true;
  }

  // Hz, rounded to MHz. The maximum is the limit of the devfreq policy, which a
  // power mode can set below what the hardware does. Each is read by itself.
  char devfreq_path[TEGRA_PATH_MAX];
  if (tegra_find_devfreq(gpu_info, devfreq_path, sizeof(devfreq_path))) {
    if (tegra_read_mhz(devfreq_path, "cur_freq", &rate))
      SET_GPUINFO_DYNAMIC(dynamic_info, gpu_clock_speed, rate);
    if (tegra_read_mhz(devfreq_path, "max_freq", &rate))
      SET_GPUINFO_DYNAMIC(dynamic_info, gpu_clock_speed_max, rate);
  }
  tegra_refresh_memory_clock(dynamic_info);

  // Millidegrees Celsius, rounded down. A temperature below zero is left out.
  if (tegra_read_ull(gpu_info->thermal_path, "temp", &value) && value / 1000 <= UINT_MAX)
    SET_GPUINFO_DYNAMIC(dynamic_info, gpu_temp, (unsigned)(value / 1000));

  // The fan of the module, which cools the whole SoC: the PWM duty the kernel
  // asks for (0 to 255) as a percentage, and the speed the tachometer measures.
  // The speed is in the fan1_input file of the PWM fan where its driver is the
  // one of Linux, as NVIDIA documents for L4T R36; that was not tried.
  if (tegra_read_ull(gpu_info->fan_pwm_path, "pwm1", &value) && value <= TEGRA_PWM_MAX)
    SET_GPUINFO_DYNAMIC(dynamic_info, fan_speed, (unsigned)((value * 100 + TEGRA_PWM_MAX / 2) / TEGRA_PWM_MAX));
  if ((tegra_read_ull(gpu_info->fan_rpm_path, "rpm", &value) ||
       tegra_read_ull(gpu_info->fan_pwm_path, "fan1_input", &value)) &&
      value <= UINT_MAX)
    SET_GPUINFO_DYNAMIC(dynamic_info, fan_rpm, (unsigned)value);

  // Power of the GPU rail: its bus voltage in mV times its current in mA, which
  // gives microwatts, rounded to milliwatts.
  if (gpu_info->power_channel) {
    char file[32];
    unsigned long long millivolts, milliamperes;
    snprintf(file, sizeof(file), "in%u_input", gpu_info->power_channel);
    bool ok = tegra_read_ull(gpu_info->power_path, file, &millivolts);
    snprintf(file, sizeof(file), "curr%u_input", gpu_info->power_channel);
    ok = ok && tegra_read_ull(gpu_info->power_path, file, &milliamperes);
    if (ok && millivolts <= UINT_MAX && milliamperes <= UINT_MAX) {
      unsigned long long microwatts = millivolts * milliamperes;
      unsigned long long milliwatts = microwatts / 1000 + (microwatts % 1000 >= 500);
      if (milliwatts <= UINT_MAX)
        SET_GPUINFO_DYNAMIC(dynamic_info, power_draw, (unsigned)milliwatts);
    }
  }

  // The video engines, from what the sampler thread read since the last
  // refresh. The first refresh, which starts the thread, has nothing yet.
  unsigned average, busiest;
  if (gpu_info->sampler && tegra_take_engines_rate(gpu_info->sampler, TEGRA_ENCODER, &average, &busiest)) {
    SET_GPUINFO_DYNAMIC(dynamic_info, encoder_rate, average);
    if (gpu_info->sampler->engines[TEGRA_ENCODER].count > 1)
      SET_GPUINFO_DYNAMIC(dynamic_info, encoder_busiest_engine_rate, busiest);
  }
  if (gpu_info->sampler && tegra_take_engines_rate(gpu_info->sampler, TEGRA_DECODER, &average, &busiest)) {
    SET_GPUINFO_DYNAMIC(dynamic_info, decoder_rate, average);
    if (gpu_info->sampler->engines[TEGRA_DECODER].count > 1)
      SET_GPUINFO_DYNAMIC(dynamic_info, decoder_busiest_engine_rate, busiest);
  }
  tegra_sampler_start(gpu_info);

  // Only the RAM of the system is filled here. Nothing reports the memory of
  // the GPU itself: the common code derives it from the processes when they
  // can be listed, and the interface shows the RAM of the system otherwise.
  gpuinfo_refresh_system_memory(dynamic_info);
}

// A device that is not monitored keeps nothing: no sampler thread, no open
// file, no process, and no read of the counters to compare the next one with.
// The next refresh starts over.
void gpuinfo_tegra_set_monitored(struct gpu_info *_gpu_info, bool monitored) {
  struct gpu_info_tegra *gpu_info = container_of(_gpu_info, struct gpu_info_tegra, base);
  if (monitored)
    return;
  tegra_sampler_stop(gpu_info);
  memset(&gpu_info->counters, 0, sizeof(gpu_info->counters));
  // The common code only frees the processes of the devices monitored at the end.
  free(_gpu_info->processes);
  _gpu_info->processes = NULL;
  _gpu_info->processes_count = 0;
  _gpu_info->processes_array_size = 0;
}

// Cuts the last field off a line: the white space at the end of the line is
// removed, the field is returned, and the line ends before the white space
// that precedes the field. NULL when the line holds nothing more.
static char *tegra_cut_last_field(char *line) {
  size_t length = strlen(line);
  while (length && isspace((unsigned char)line[length - 1]))
    line[--length] = '\0';
  if (!length)
    return NULL;
  char *field = line + length;
  while (field > line && !isspace((unsigned char)field[-1]))
    field--;
  for (char *end = field; end > line && isspace((unsigned char)end[-1]); --end)
    end[-1] = '\0';
  return field;
}

enum tegra_nvmap_line { TEGRA_NVMAP_CLIENT, TEGRA_NVMAP_TOTAL, TEGRA_NVMAP_OTHER };

// One line of the nvmap client list after its header. The kernel prints a
// client as "%-18s %18s %8u %10lluK": the name of the client, the name of the
// process that opened it, its PID, and the size in KiB; and the last line as
// "total" and the size of all clients. A client is read from its end, as the
// name of a process can hold spaces: what is between the name of the client
// and the PID is the name of the process, without the spaces around it. A
// process name with a new line splits into two lines that are neither a
// client nor the total.
static enum tegra_nvmap_line tegra_parse_nvmap_line(char *line, pid_t *pid, unsigned long long *bytes,
                                                    const char **process_name) {
  unsigned long long kibibytes, pid_value;
  char *size = tegra_cut_last_field(line);
  size_t size_length = size ? strlen(size) : 0;
  if (size_length < 2 || size[size_length - 1] != 'K' || size == line || isspace((unsigned char)line[0]))
    return TEGRA_NVMAP_OTHER;
  size[size_length - 1] = '\0';
  if (!tegra_parse_ull(size, &kibibytes) || kibibytes > ULLONG_MAX / 1024)
    return TEGRA_NVMAP_OTHER;
  *bytes = kibibytes * 1024;
  if (!strcmp(line, "total"))
    return TEGRA_NVMAP_TOTAL;

  // A client has a name before its PID.
  char *pid_field = tegra_cut_last_field(line);
  if (!pid_field || pid_field == line || !tegra_parse_ull(pid_field, &pid_value) || pid_value > INT_MAX)
    return TEGRA_NVMAP_OTHER;
  *pid = (pid_t)pid_value;
  // What follows the name of the client, which has no space; nothing for a
  // process without a name.
  char *name = line + strcspn(line, " \t");
  while (isspace((unsigned char)*name))
    name++;
  *process_name = name < pid_field ? name : "";
  return TEGRA_NVMAP_CLIENT;
}

// nvmap prints the PID and the name of the task that opened the client, and
// keeps printing them when that task is gone and its PID belongs to another
// process, as long as a child holds the client. A client is only listed while
// the process of that PID has the name nvmap prints, so that it does not show,
// or let the user signal, a process that has nothing to do with it. Another
// process of the same name that got the PID is not told apart.
static bool tegra_process_has_name(pid_t pid, const char *name) {
  char directory[TEGRA_PATH_MAX], comm[64];
  return tegra_path(directory, sizeof(directory), "%s/%d", tegra_proc_dir, (int)pid) &&
         tegra_read_line(directory, "comm", comm, sizeof(comm)) && !strcmp(comm, name);
}

// Fills the process list from the nvmap client list. A process can hold
// several clients: their sizes are added. The kernel divides a buffer shared
// between clients by the number of its holders, so the sizes can be summed.
// The list is only trusted whole: it has to start with its header, hold
// nothing but clients, and end with its total. Anything else, like a list cut
// short, is rejected, and false is returned.
static bool tegra_read_nvmap_clients(FILE *fp, struct gpu_info *gpu_info) {
  char *line = NULL, client[16], process[16], pid_column[16], size_column[16], more;
  size_t line_size = 0;
  // The header names the four columns.
  bool ok = getline(&line, &line_size, fp) != -1 &&
            sscanf(line, "%15s %15s %15s %15s %c", client, process, pid_column, size_column, &more) == 4 &&
            !strcmp(client, "CLIENT") && !strcmp(process, "PROCESS") && !strcmp(pid_column, "PID") &&
            !strcmp(size_column, "SIZE");
  bool have_total = false;

  while (ok && getline(&line, &line_size, fp) != -1) {
    pid_t pid;
    unsigned long long bytes;
    const char *process_name;
    // Nothing follows the total.
    enum tegra_nvmap_line kind =
        have_total ? TEGRA_NVMAP_OTHER : tegra_parse_nvmap_line(line, &pid, &bytes, &process_name);
    have_total = have_total || kind == TEGRA_NVMAP_TOTAL;
    ok = kind != TEGRA_NVMAP_OTHER;
    // PID 0 is the kernel, a client without memory has nothing to show, and
    // a PID that is now another process is not the one that holds the memory.
    if (kind != TEGRA_NVMAP_CLIENT || pid == 0 || bytes == 0 || !tegra_process_has_name(pid, process_name))
      continue;

    struct gpu_process *process_info = NULL;
    for (unsigned i = 0; i < gpu_info->processes_count && !process_info; ++i) {
      if (gpu_info->processes[i].pid == pid)
        process_info = &gpu_info->processes[i];
    }
    if (process_info) {
      ok = bytes <= ULLONG_MAX - process_info->gpu_memory_usage;
      if (ok)
        process_info->gpu_memory_usage += bytes;
      continue;
    }

    if (gpu_info->processes_count == gpu_info->processes_array_size) {
      unsigned new_size = gpu_info->processes_array_size + COMMON_PROCESS_LINEAR_REALLOC_INC;
      struct gpu_process *processes = reallocarray(gpu_info->processes, new_size, sizeof(*gpu_info->processes));
      if (!processes) {
        ok = false;
        continue;
      }
      gpu_info->processes = processes;
      gpu_info->processes_array_size = new_size;
    }
    process_info = &gpu_info->processes[gpu_info->processes_count++];
    memset(process_info, 0, sizeof(*process_info));
    // nvmap serves every user of the GPU and of the video and camera engines,
    // and does not tell them apart.
    process_info->type = gpu_process_unknown;
    process_info->pid = pid;
    SET_GPUINFO_PROCESS(process_info, gpu_memory_usage, bytes);
  }
  ok = ok && have_total && !ferror(fp);
  free(line);
  return ok;
}

void gpuinfo_tegra_get_running_processes(struct gpu_info *_gpu_info) {
  // The only per-process information of Tegra is the nvmap memory, in debugfs,
  // which only root can read. Without it the list stays empty, and an empty
  // list then does not mean that no process uses the GPU.
  _gpu_info->processes_count = 0;
  _gpu_info->processes_query_succeeded = false;

  // Outside the initial PID namespace the PIDs of the list are not those of the
  // processes nvtop sees, and would show and let the user signal other ones.
  if (!tegra_in_initial_pid_namespace())
    return;

  FILE *fp = fopen(tegra_nvmap_clients_file, "r");
  if (!fp)
    return;
  if (tegra_read_nvmap_clients(fp, _gpu_info))
    _gpu_info->processes_query_succeeded = true;
  else
    _gpu_info->processes_count = 0;
  fclose(fp);
}
