/* SPDX-License-Identifier: GPL-3.0-or-later */

// Exercise the Intel refresh and real DRM parsers with injected sysfs, time
// and ioctl responses. No GPU or privileged device access is needed.
#define nvtop_device_get_syspath test_get_syspath
#define nvtop_device_new_from_syspath test_new_from_syspath
#define nvtop_device_get_sysattr_value test_get_sysattr_value
#define nvtop_device_ref test_device_ref
#define nvtop_device_unref test_device_unref
#define nvtop_device_current_pcie_link test_current_pcie_link
#include "../src/extract_gpuinfo_intel.c"
#undef nvtop_device_get_syspath
#undef nvtop_device_new_from_syspath
#undef nvtop_device_get_sysattr_value
#undef nvtop_device_ref
#undef nvtop_device_unref
#undef nvtop_device_current_pcie_link

#include "nvtop/extract_gpuinfo.h"
#include <libdrm/drm.h>
#include <libdrm/xe_drm.h>
#include <stdarg.h>
#include <sys/stat.h>

#define CHECK(condition)                                                                                               \
  do {                                                                                                                 \
    if (!(condition)) {                                                                                                \
      fprintf(stderr, "%s:%d: %s\n", __FILE__, __LINE__, #condition);                                                  \
      return false;                                                                                                    \
    }                                                                                                                  \
  } while (0)

#define MiB(x) (UINT64_C(x) << 20)

struct nvtop_device {
  unsigned kind;
};
static nvtop_device pci_device = {0}, card_device = {1}, hwmon_device = {2};
static struct gpu_info_intel gpu;
static nvtop_time sample_time;
static const char *runtime_status, *pm_control, *pm_delay, *meminfo;
static unsigned clock_mhz, sensor_reads, ioctl_reads, link_reads, accounting_reads, meminfo_reads;
static unsigned sensor_delay_ms;
static uint64_t energy_uj;
// The card directory: a missing path has no connectors. The display test
// points it to a real directory, as the connectors are listed with readdir.
static char card_syspath[PATH_MAX] = "/nvtop-test-card";
static struct {
  const char *name, *enabled, *dpms;
} connectors[] = {{"card1-DP-1", NULL, NULL}, {"card1-HDMI-A-1", NULL, NULL}, {"card10-DP-1", NULL, NULL}};

int intel_test_clock_gettime(clockid_t clock_id, struct timespec *out) {
  (void)clock_id;
  *out = sample_time;
  return 0;
}

FILE *intel_test_fopen(const char *path, const char *mode) {
  (void)mode;
  const char *value = NULL;
  if (!strcmp(path, "/nvtop-test-pci/power/runtime_status"))
    value = runtime_status;
  else if (!strcmp(path, "/nvtop-test-pci/power/control"))
    value = pm_control;
  else if (!strcmp(path, "/nvtop-test-pci/power/autosuspend_delay_ms"))
    value = pm_delay;
  else if (!strcmp(path, "/nvtop-test-pci/power/runtime_suspended_time"))
    ++accounting_reads;
  else if (!strcmp(path, "/proc/meminfo")) {
    ++meminfo_reads;
    value = meminfo;
  }
  size_t card_len = strlen(card_syspath);
  if (!strncmp(path, card_syspath, card_len) && path[card_len] == '/') {
    for (unsigned i = 0; i < sizeof(connectors) / sizeof(*connectors); i++) {
      size_t name_len = strlen(connectors[i].name);
      const char *attr = path + card_len + 1 + name_len;
      if (strncmp(path + card_len + 1, connectors[i].name, name_len) || *attr != '/')
        continue;
      value = !strcmp(attr, "/enabled") ? connectors[i].enabled : !strcmp(attr, "/dpms") ? connectors[i].dpms : NULL;
    }
  }
  if (!value) {
    errno = ENOENT;
    return NULL;
  }
  return fmemopen((void *)value, strlen(value), "r");
}

int test_get_syspath(nvtop_device *device, const char **path) {
  *path = device == &hwmon_device  ? "/nvtop-test-hwmon"
          : device == &card_device ? card_syspath
                                   : "/nvtop-test-pci";
  return 0;
}

int test_new_from_syspath(nvtop_device **ret, const char *path) {
  *ret = !strcmp(path, "/nvtop-test-hwmon")  ? &hwmon_device
         : !strcmp(path, card_syspath)       ? &card_device
                                             : &pci_device;
  return 0;
}

nvtop_device *test_device_ref(nvtop_device *device) { return device; }
nvtop_device *test_device_unref(nvtop_device *device) {
  (void)device;
  return NULL;
}

int test_current_pcie_link(nvtop_device *device, nvtop_pcie_link *link) {
  (void)device;
  ++link_reads;
  *link = (nvtop_pcie_link){.width = 16, .speed = 16};
  return 0;
}

int test_get_sysattr_value(nvtop_device *device, const char *attr, const char **value) {
  (void)device;
  ++sensor_reads;
  static char clock[16];
  if (!strcmp(attr, "tile0/gt0/freq0/act_freq") || !strcmp(attr, "gt_cur_freq_mhz")) {
    snprintf(clock, sizeof(clock), "%u", clock_mhz);
    *value = clock;
    uint64_t now = nvtop_time_u64(sample_time) + sensor_delay_ms * UINT64_C(1000000);
    sample_time = (nvtop_time){now / UINT64_C(1000000000), now % UINT64_C(1000000000)};
  } else if (!strcmp(attr, "tile0/gt0/freq0/max_freq") || !strcmp(attr, "gt_max_freq_mhz"))
    *value = "1800";
  else if (!strcmp(attr, "tile0/memory/freq0/max_freq"))
    *value = "2000";
  else if (!strcmp(attr, "temp2_input"))
    *value = "40000";
  else if (!strcmp(attr, "fan1_input"))
    *value = "1200";
  else if (!strcmp(attr, "power1_max"))
    *value = "190000000";
  else if (!strcmp(attr, "energy1_input")) {
    static char energy[24];
    snprintf(energy, sizeof(energy), "%" PRIu64, energy_uj);
    *value = energy;
  }
  else {
    *value = NULL;
    return -ENOENT;
  }
  return 0;
}

int intel_test_ioctl(int fd, unsigned long request, ...) {
  (void)fd;
  ++ioctl_reads;
  if (request != DRM_IOCTL_XE_DEVICE_QUERY) {
    errno = ENOTTY;
    return -1;
  }
  va_list args;
  va_start(args, request);
  struct drm_xe_device_query *query = va_arg(args, struct drm_xe_device_query *);
  va_end(args);
  if (query->query != DRM_XE_DEVICE_QUERY_MEM_REGIONS) {
    errno = EINVAL;
    return -1;
  }
  unsigned size = sizeof(struct drm_xe_query_mem_regions) + 2 * sizeof(struct drm_xe_mem_region);
  if (!query->size) {
    query->size = size;
    return 0;
  }
  struct drm_xe_query_mem_regions *regions = (void *)(uintptr_t)query->data;
  memset(regions, 0, size);
  regions->num_mem_regions = 2;
  regions->mem_regions[0].mem_class = DRM_XE_MEM_REGION_CLASS_SYSMEM;
  regions->mem_regions[1] =
      (struct drm_xe_mem_region){.mem_class = DRM_XE_MEM_REGION_CLASS_VRAM, .total_size = MiB(8192), .used = MiB(2048)};
  return 0;
}

static void init_gpu(void) {
  memset(&gpu, 0, sizeof(gpu));
  INIT_LIST_HEAD(&gpu.base.list);
  gpu.base.vendor = &gpu_vendor_intel;
  snprintf(gpu.base.pdev, sizeof(gpu.base.pdev), "0000:01:00.0");
  gpu.driver = DRIVER_XE;
  gpu.driver_device = &pci_device;
  gpu.card_device = &card_device;
  gpu.hwmon_device = &hwmon_device;
  gpu.gpu_temp_sensor = 2;
  gpu.perf_event_fd = PERF_EVENT_FD_UNAVAILABLE;
  gpu.card_fd = 17;
  sample_time = (nvtop_time){100, 0};
  runtime_status = "active\n";
  pm_control = "auto\n";
  pm_delay = "1000\n";
  meminfo = "MemTotal: 16384 kB\nMemAvailable: 6144 kB\n";
  clock_mhz = 900;
  energy_uj = 1000000;
  sensor_reads = ioctl_reads = link_reads = accounting_reads = meminfo_reads = sensor_delay_ms = 0;
  SET_GPUINFO_DYNAMIC(&gpu.base.dynamic_info, gpu_clock_speed, 900);
  SET_GPUINFO_DYNAMIC(&gpu.base.dynamic_info, gpu_clock_speed_max, 1800);
  SET_GPUINFO_DYNAMIC(&gpu.base.dynamic_info, gpu_util_rate, 50);
  SET_GPUINFO_DYNAMIC(&gpu.base.dynamic_info, encoder_rate, 25);
  SET_GPUINFO_DYNAMIC(&gpu.base.dynamic_info, decoder_rate, 25);
  SET_GPUINFO_DYNAMIC(&gpu.base.dynamic_info, gpu_temp, 40);
  SET_GPUINFO_DYNAMIC(&gpu.base.dynamic_info, fan_rpm, 1200);
  SET_GPUINFO_DYNAMIC(&gpu.base.dynamic_info, power_draw, 45000);
  SET_GPUINFO_DYNAMIC(&gpu.base.dynamic_info, power_draw_max, 190000);
  SET_GPUINFO_DYNAMIC(&gpu.base.dynamic_info, total_memory, MiB(8192));
  SET_GPUINFO_DYNAMIC(&gpu.base.dynamic_info, used_memory, MiB(512));
  SET_GPUINFO_DYNAMIC(&gpu.base.dynamic_info, free_memory, MiB(7680));
  SET_GPUINFO_DYNAMIC(&gpu.base.dynamic_info, mem_util_rate, 6);
}

// A read one second earlier, as nvtop does on startup: later reads have a
// sample to compare with, so a zero clock can start a grace period.
static void baseline_read(void) {
  nvtop_time now = sample_time;
  sample_time.tv_sec--;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  gpuinfo_intel_get_running_processes(&gpu.base);
  sample_time = now;
}

static bool sleeping_refresh(enum gpu_runtime_state state) {
  init_gpu();
  bool suspended = state == gpu_runtime_state_suspended;
  runtime_status = suspended ? "suspended\n" : "suspending\n";
  // Neither a previous idle clock nor an autosuspend policy is necessary.
  pm_control = "on\n";
  pm_delay = "-1\n";
  for (unsigned driver = DRIVER_I915; driver <= DRIVER_XE; ++driver) {
    gpu.driver = driver;
    SET_GPUINFO_DYNAMIC(&gpu.base.dynamic_info, mem_clock_speed, 1000);
    SET_GPUINFO_DYNAMIC(&gpu.base.dynamic_info, mem_clock_speed_max, 2000);
    SET_GPUINFO_DYNAMIC(&gpu.base.dynamic_info, pcie_rx, 100);
    SET_GPUINFO_DYNAMIC(&gpu.base.dynamic_info, ecc_corrected, 7);
    gpuinfo_add_extra_clock(&gpu.base.dynamic_info, "MEDIA", 900, false);
    gpuinfo_intel_refresh_dynamic_info(&gpu.base);
    CHECK(gpu.base.runtime_state == state);
    CHECK(gpu.base.device_reads_skipped);
    CHECK(sensor_reads == 0 && ioctl_reads == 0 && accounting_reads == 0);
    CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, gpu_clock_speed));
    CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, gpu_temp));
    CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, fan_rpm));
    CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, power_draw));
    CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, used_memory));
    CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, free_memory));
    CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, mem_util_rate));
    CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, total_memory));
    CHECK(gpu.base.dynamic_info.total_memory == MiB(8192));
    CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, gpu_clock_speed_max));
    CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, mem_clock_speed_max));
    CHECK(gpu.base.dynamic_info.mem_clock_speed_max == 2000);
    CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, power_draw_max));
    CHECK(!!GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, gpu_util_rate) == suspended);
    CHECK(!!GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, decoder_rate) == suspended);
    CHECK(gpu.base.gpu_util_rate_measured == suspended);
    if (suspended)
      CHECK(gpu.base.dynamic_info.gpu_util_rate == 0 && gpu.base.dynamic_info.decoder_rate == 0);
    // Unknown fields lose their stored values as well as their validity flags.
    struct gpuinfo_dynamic_info remaining;
    memcpy(&remaining, &gpu.base.dynamic_info, sizeof(remaining));
    remaining.gpu_clock_speed_max = remaining.mem_clock_speed_max = remaining.power_draw_max = 0;
    remaining.total_memory = 0;
    remaining.pcie_link_gen = remaining.pcie_link_width = 0;
    RESET_ALL(remaining.valid);
    const unsigned char *bytes = (const unsigned char *)&remaining;
    for (unsigned i = 0; i < sizeof(remaining); ++i)
      CHECK(bytes[i] == 0);
  }
  CHECK(link_reads == 2);
  return true;
}

static bool suspending(void) { return sleeping_refresh(gpu_runtime_state_suspending); }
static bool suspended(void) { return sleeping_refresh(gpu_runtime_state_suspended); }

static bool unavailable_status(void) {
  init_gpu();
  gpu.base.runtime_state = gpu_runtime_state_suspended;
  gpu.base.device_reads_skipped = true;
  runtime_status = NULL;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(gpu.base.runtime_state == gpu_runtime_state_running && !gpu.base.device_reads_skipped);
  CHECK(sensor_reads > 0 && ioctl_reads == 2);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, gpu_clock_speed));
  CHECK(gpu.base.dynamic_info.gpu_clock_speed == 900);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, used_memory));
  CHECK(gpu.base.dynamic_info.used_memory == MiB(2048));
  return true;
}

static bool shared_sleep(void) {
  init_gpu();
  gpu.base.static_info.integrated_graphics = gpu.base.static_info.memory_shared_with_host = true;
  // The kill menu can retain the previous process list while the GPU sleeps.
  struct gpu_process frozen_client = {0};
  SET_GPUINFO_PROCESS(&frozen_client, gpu_memory_usage, MiB(4));
  gpu.base.processes = &frozen_client;
  gpu.base.processes_count = 1;
  const char *states[] = {"suspending\n", "suspended\n"};
  for (unsigned i = 0; i < sizeof(states) / sizeof(*states); ++i) {
    runtime_status = states[i];
    meminfo = i == 0 ? "MemTotal: 16384 kB\nMemAvailable: 6144 kB\n" : "MemTotal: 16384 kB\nMemAvailable: 8192 kB\n";
    gpuinfo_intel_refresh_dynamic_info(&gpu.base);
    gpuinfo_fix_shared_memory_from_process_info(&gpu.base);
    CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, used_memory));
    CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, total_memory));
    CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, system_total_memory));
    CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, system_free_memory));
    struct gpuinfo_memory_display memory = gpuinfo_get_memory_display(&gpu.base, false);
    CHECK(memory.system_memory && memory.total_memory_valid && memory.used_memory_valid);
    CHECK(memory.total_memory == MiB(16));
    CHECK(memory.free_memory == (i == 0 ? MiB(6) : MiB(8)));
    CHECK(sensor_reads == 0 && ioctl_reads == 0 && link_reads == 0);
  }
  CHECK(meminfo_reads == 2);
  // A fresh awake refresh can derive capacity from process allocations again.
  runtime_status = "active\n";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  gpuinfo_fix_shared_memory_from_process_info(&gpu.base);
  CHECK(!gpu.base.device_reads_skipped);
  CHECK(gpu.base.dynamic_info.used_memory == MiB(4));
  CHECK(gpu.base.dynamic_info.free_memory == MiB(8));
  CHECK(gpu.base.dynamic_info.total_memory == MiB(12));
  CHECK(!gpuinfo_get_memory_display(&gpu.base, false).system_memory);
  return true;
}

static bool shared_cooldown(void) {
  init_gpu();
  gpu.base.static_info.integrated_graphics = gpu.base.static_info.memory_shared_with_host = true;
  clock_mhz = 0;
  baseline_read();
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(gpu.runtime_pm.idle_at_last_read);
  unsigned reads = sensor_reads;
  // A derived capacity from the last process sample cannot freeze host RAM.
  SET_GPUINFO_DYNAMIC(&gpu.base.dynamic_info, total_memory, MiB(8));
  SET_GPUINFO_DYNAMIC(&gpu.base.dynamic_info, used_memory, MiB(2));
  SET_GPUINFO_DYNAMIC(&gpu.base.dynamic_info, free_memory, MiB(6));
  meminfo = "MemTotal: 16384 kB\nMemAvailable: 8192 kB\n";
  sample_time.tv_nsec = 100000000;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(gpu.base.device_reads_skipped && gpu.base.runtime_state == gpu_runtime_state_running);
  CHECK(sensor_reads == reads && ioctl_reads == 0);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, used_memory));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, total_memory));
  struct gpuinfo_memory_display memory = gpuinfo_get_memory_display(&gpu.base, true);
  CHECK(memory.system_memory && memory.free_memory == MiB(8));
  CHECK(meminfo_reads == 3);
  return true;
}

static bool shared_memory_unavailable(void) {
  init_gpu();
  gpu.base.static_info.integrated_graphics = gpu.base.static_info.memory_shared_with_host = true;
  runtime_status = "suspended\n";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(gpuinfo_get_memory_display(&gpu.base, true).total_memory_valid);
  meminfo = NULL;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  struct gpuinfo_memory_display memory = gpuinfo_get_memory_display(&gpu.base, true);
  CHECK(!memory.total_memory_valid && !memory.used_memory_valid && !memory.free_memory_valid);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, system_total_memory));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, system_free_memory));
  CHECK(sensor_reads == 0 && ioctl_reads == 0);
  return true;
}

static bool parse_cycles(unsigned client_id, uint64_t busy, uint64_t total, struct gpu_process *process) {
  FILE *file = tmpfile();
  CHECK(file);
  fprintf(file, "drm-pdev:\t%s\ndrm-client-id:\t%u\n", gpu.base.pdev, client_id);
  const char *engines[] = {"rcs", "ccs", "vcs"};
  for (unsigned i = 0; i < sizeof(engines) / sizeof(*engines); ++i)
    fprintf(file, "drm-cycles-%s:\t%" PRIu64 "\ndrm-total-cycles-%s:\t%" PRIu64 "\n", engines[i], busy, engines[i],
            total);
  rewind(file);
  memset(process, 0, sizeof(*process));
  process->pid = 100;
  bool ok = parse_drm_fdinfo_intel_xe(&gpu.base, file, process);
  fclose(file);
  CHECK(ok);
  return true;
}

static bool resume_sampling(void) {
  init_gpu();
  struct gpu_process process;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(parse_cycles(7, 500, 1000, &process));
  gpuinfo_intel_get_running_processes(&gpu.base);
  // Retain a second client's current sample as well as the previous cache.
  CHECK(parse_cycles(8, 200, 1000, &process));
  CHECK(HASH_COUNT(gpu.last_update_process_cache) == 1);
  CHECK(HASH_COUNT(gpu.current_update_process_cache) == 1);
  gpu.xe_fn_pmu.have_prev = true;
  gpu.xe_fn_pmu.prev_interval = 1;
  runtime_status = "suspended\n";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  gpuinfo_intel_get_running_processes(&gpu.base);
  CHECK(gpu.runtime_pm.reset_samples);
  CHECK(!gpu.last_update_process_cache && !gpu.current_update_process_cache);
  sample_time.tv_sec += 5;
  runtime_status = "active\n";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(!gpu.runtime_pm.reset_samples);
  CHECK(!gpu.last_update_process_cache && !gpu.current_update_process_cache);
  CHECK(!gpu.xe_fn_pmu.have_prev && gpu.xe_fn_pmu.prev_interval == 0);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, power_draw));
  CHECK(gpu.base.dynamic_info.used_memory == MiB(2048));
  CHECK(parse_cycles(7, 20, 100, &process));
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(&process, gpu_usage));
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(&process, decode_usage));
  gpuinfo_intel_get_running_processes(&gpu.base);
  sample_time.tv_sec++;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, power_draw));
  CHECK(parse_cycles(7, 80, 200, &process));
  CHECK(GPUINFO_PROCESS_FIELD_VALID(&process, gpu_usage) && process.gpu_usage == 60);
  CHECK(GPUINFO_PROCESS_FIELD_VALID(&process, decode_usage) && process.decode_usage == 60);
  clear_process_cache(&gpu.last_update_process_cache);
  clear_process_cache(&gpu.current_update_process_cache);
  return true;
}

static bool cooldown_sampling(void) {
  init_gpu();
  clock_mhz = 0;
  struct gpu_process process;
  sample_time.tv_sec--;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(parse_cycles(7, 100, 500, &process));
  gpuinfo_intel_get_running_processes(&gpu.base);
  sample_time.tv_sec++;
  sensor_delay_ms = 100;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(nvtop_time_u64(gpu.runtime_pm.last_read) == UINT64_C(100100000000));
  CHECK(parse_cycles(7, 100, 1000, &process));
  // fdinfo was last read later than the sensors.
  sample_time = (nvtop_time){100, 500000000};
  gpuinfo_intel_get_running_processes(&gpu.base);
  CHECK(nvtop_time_u64(gpu.runtime_pm.last_read) == UINT64_C(100500000000));
  struct intel_process_info_cache *previous = gpu.last_update_process_cache;
  unsigned reads = sensor_reads, queries = ioctl_reads;
  const nvtop_time waiting[] = {{101, 800000000}, {101, 949999999}};
  for (unsigned i = 0; i < sizeof(waiting) / sizeof(*waiting); ++i) {
    sample_time = waiting[i];
    gpuinfo_intel_refresh_dynamic_info(&gpu.base);
    gpuinfo_intel_get_running_processes(&gpu.base);
    CHECK(gpu.base.device_reads_skipped);
    CHECK(sensor_reads == reads && ioctl_reads == queries);
    CHECK(gpu.last_update_process_cache == previous);
    CHECK(nvtop_time_u64(gpu.runtime_pm.last_read) == UINT64_C(100500000000));
  }
  // The grace period expires exactly 1450 ms after the last fdinfo read.
  sample_time = (nvtop_time){101, 950000000};
  sensor_delay_ms = 0;
  clock_mhz = 900;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(!gpu.base.device_reads_skipped && sensor_reads > reads && ioctl_reads > queries);
  CHECK(parse_cycles(7, 200, 2000, &process));
  CHECK(GPUINFO_PROCESS_FIELD_VALID(&process, gpu_usage) && process.gpu_usage == 10);
  clear_process_cache(&gpu.last_update_process_cache);
  clear_process_cache(&gpu.current_update_process_cache);
  return true;
}

static bool unavailable_autosuspend(void) {
  const char *delays[] = {NULL, "-1\n", "invalid\n", "4294967296\n", "999999999999999999999999\n", "1000tail\n"};
  for (unsigned i = 0; i < sizeof(delays) / sizeof(*delays); ++i) {
    init_gpu();
    clock_mhz = 0;
    baseline_read();
    gpuinfo_intel_refresh_dynamic_info(&gpu.base);
    CHECK(gpu.runtime_pm.idle_at_last_read);
    unsigned reads = sensor_reads;
    pm_delay = delays[i];
    sample_time.tv_nsec = 100000000;
    gpuinfo_intel_refresh_dynamic_info(&gpu.base);
    CHECK(!gpu.base.device_reads_skipped && sensor_reads > reads);
  }
  init_gpu();
  clock_mhz = 0;
  baseline_read();
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(gpu.runtime_pm.idle_at_last_read);
  pm_control = "on\n";
  sample_time.tv_nsec = 100000000;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(!gpu.base.device_reads_skipped);
  return true;
}

static bool decreasing_counters(void) {
  init_gpu();
  struct gpu_process process;
  CHECK(parse_cycles(7, 500, 1000, &process));
  gpuinfo_intel_get_running_processes(&gpu.base);
  CHECK(parse_cycles(7, 550, 100, &process));
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(&process, gpu_usage));
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(&process, decode_usage));
  gpuinfo_intel_get_running_processes(&gpu.base);
  CHECK(parse_cycles(7, 100, 200, &process));
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(&process, gpu_usage));
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(&process, decode_usage));
  gpuinfo_intel_get_running_processes(&gpu.base);
  CHECK(parse_cycles(7, 150, 300, &process));
  CHECK(GPUINFO_PROCESS_FIELD_VALID(&process, gpu_usage) && process.gpu_usage == 50);
  CHECK(GPUINFO_PROCESS_FIELD_VALID(&process, decode_usage) && process.decode_usage == 50);
  clear_process_cache(&gpu.last_update_process_cache);
  clear_process_cache(&gpu.current_update_process_cache);
  return true;
}

// The first read after startup or a wake-up has nothing to compare with: the
// next read must still happen, so a snapshot 100 ms later reports power.
static bool baseline_required(void) {
  for (unsigned resume = 0; resume < 2; resume++) {
    init_gpu();
    clock_mhz = 0;
    if (resume) {
      baseline_read();
      runtime_status = "suspended\n";
      gpuinfo_intel_refresh_dynamic_info(&gpu.base);
      runtime_status = "active\n";
    }
    gpuinfo_intel_refresh_dynamic_info(&gpu.base);
    gpuinfo_intel_get_running_processes(&gpu.base);
    CHECK(!gpu.base.device_reads_skipped && !gpu.runtime_pm.idle_at_last_read);
    CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, power_draw));
    unsigned reads = sensor_reads;
    sample_time.tv_nsec += 100000000;
    gpuinfo_intel_refresh_dynamic_info(&gpu.base);
    gpuinfo_intel_get_running_processes(&gpu.base);
    CHECK(!gpu.base.device_reads_skipped && sensor_reads > reads);
    CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, power_draw));
    // This read had a baseline: the idle clock now starts a grace period
    CHECK(gpu.runtime_pm.idle_at_last_read);
    sample_time.tv_nsec += 100000000;
    gpuinfo_intel_refresh_dynamic_info(&gpu.base);
    CHECK(gpu.base.device_reads_skipped);
  }
  return true;
}

// A zero clock sampled between bursts of work does not start a grace period
static bool busy_clients(void) {
  init_gpu();
  clock_mhz = 0;
  struct gpu_process process;
  sample_time.tv_sec--;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(parse_cycles(7, 100, 1000, &process));
  gpuinfo_intel_get_running_processes(&gpu.base);
  sample_time.tv_sec++;
  // scenario 0: cycles moved; 1: rounds to 0% but moved; 2: new client;
  // 3: idle, twice through duplicate fds; 4: no clients
  const uint64_t busy[] = {300, 101, 101, 101, 101};
  for (unsigned scenario = 0; scenario < 5; scenario++) {
    gpuinfo_intel_refresh_dynamic_info(&gpu.base);
    CHECK(!gpu.base.device_reads_skipped);
    if (scenario == 1)
      CHECK(parse_cycles(7, busy[scenario], 100000000, &process));
    else if (scenario == 2)
      CHECK(parse_cycles(8, 0, 2000, &process) && parse_cycles(7, busy[scenario], 3000, &process));
    else if (scenario == 3)
      CHECK(parse_cycles(7, busy[scenario], 4000, &process) && parse_cycles(7, busy[scenario], 4000, &process));
    else if (scenario == 0)
      CHECK(parse_cycles(7, busy[scenario], 2000, &process));
    gpuinfo_intel_get_running_processes(&gpu.base);
    CHECK(gpu.runtime_pm.idle_at_last_read == (scenario >= 3));
    // Without a grace period, the next refresh reads the device
    sample_time.tv_sec += scenario >= 3 ? 2 : 0;
    sample_time.tv_nsec += 100000000;
  }
  clear_process_cache(&gpu.last_update_process_cache);
  clear_process_cache(&gpu.current_update_process_cache);
  return true;
}

static void set_processes(struct gpu_process *processes, const pid_t *pids, unsigned count) {
  memset(processes, 0, count * sizeof(*processes));
  for (unsigned i = 0; i < count; i++)
    processes[i].pid = pids[i];
  gpu.base.processes = processes;
  gpu.base.processes_count = count;
}

// The process list keeps the values of the last read during a grace period, as
// the device does, rather than turning to N/A every other refresh.
static bool grace_process_values(void) {
  init_gpu();
  gpu.base.static_info.integrated_graphics = gpu.base.static_info.memory_shared_with_host = true;
  clock_mhz = 0;
  baseline_read();
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(!gpu.base.device_reads_skipped && gpu.runtime_pm.idle_at_last_read);
  // What the sweep of this read found: a client, a second holder of a shared
  // client listed without values, and a client sharing buffers
  struct gpu_process processes[4];
  set_processes(processes, (pid_t[]){100, 200, 400}, 3);
  processes[0].type = gpu_process_graphical;
  SET_GPUINFO_PROCESS(&processes[0], gpu_usage, 3);
  SET_GPUINFO_PROCESS(&processes[0], gpu_cycles, 1234);
  SET_GPUINFO_PROCESS(&processes[0], gpu_memory_usage, MiB(4));
  SET_GPUINFO_PROCESS(&processes[2], gpu_memory_usage, MiB(3));
  SET_GPUINFO_PROCESS(&processes[2], gpu_memory_shared, MiB(1));
  processes[2].gpu_memory_shared_max = MiB(1);
  gpuinfo_intel_get_running_processes(&gpu.base);
  // The skipped sweep lists the holders without values, in a different order,
  // with a process that appeared during the grace period
  sample_time.tv_nsec += 100000000;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(gpu.base.device_reads_skipped && gpu.base.runtime_state == gpu_runtime_state_running);
  set_processes(processes, (pid_t[]){200, 300, 100, 400}, 4);
  gpuinfo_intel_get_running_processes(&gpu.base);
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(&processes[0], gpu_memory_usage));
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(&processes[0], gpu_usage));
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(&processes[1], gpu_memory_usage));
  CHECK(processes[2].type == gpu_process_graphical);
  CHECK(GPUINFO_PROCESS_FIELD_VALID(&processes[2], gpu_usage) && processes[2].gpu_usage == 3);
  CHECK(GPUINFO_PROCESS_FIELD_VALID(&processes[2], gpu_cycles) && processes[2].gpu_cycles == 1234);
  CHECK(GPUINFO_PROCESS_FIELD_VALID(&processes[2], gpu_memory_usage) && processes[2].gpu_memory_usage == MiB(4));
  CHECK(GPUINFO_PROCESS_FIELD_VALID(&processes[3], gpu_memory_shared) && processes[3].gpu_memory_shared_max == MiB(1));
  // Shared memory is derived again, from the kept values and the current host
  // availability: 4 MiB + (3 - 1) MiB private, 1 MiB shared counted once
  gpuinfo_fix_shared_memory_from_process_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, used_memory));
  CHECK(gpu.base.dynamic_info.used_memory == MiB(7));
  CHECK(gpu.base.dynamic_info.free_memory == MiB(6));
  // Suspended: the values are dropped, and not shown after the wake-up either
  runtime_status = "suspended\n";
  sample_time.tv_sec++;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  set_processes(processes, (pid_t[]){100}, 1);
  gpuinfo_intel_get_running_processes(&gpu.base);
  gpuinfo_fix_shared_memory_from_process_info(&gpu.base);
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(&processes[0], gpu_memory_usage));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, used_memory));
  CHECK(gpu.retained_processes_count == 0);
  gpu.base.processes = NULL;
  gpu.base.processes_count = 0;
  free(gpu.retained_processes);
  return true;
}

// A lit output keeps the device awake: pausing would only show stale values
static bool display_active(void) {
  char root[] = "/tmp/nvtop-intel-XXXXXX";
  CHECK(mkdtemp(root));
  snprintf(card_syspath, sizeof(card_syspath), "%s/card1", root);
  CHECK(!mkdir(card_syspath, 0700));
  char path[PATH_MAX + 32];
  const char *children[] = {"power", "card1-DP-1", "card1-HDMI-A-1", "card10-DP-1"};
  for (unsigned i = 0; i < sizeof(children) / sizeof(*children); i++) {
    snprintf(path, sizeof(path), "%s/%s", card_syspath, children[i]);
    CHECK(!mkdir(path, 0700));
  }
  for (unsigned i = 0; i < sizeof(connectors) / sizeof(*connectors); i++)
    connectors[i].enabled = connectors[i].dpms = NULL;

  init_gpu();
  clock_mhz = 0;
  baseline_read();
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  gpuinfo_intel_get_running_processes(&gpu.base);
  CHECK(gpu.runtime_pm.idle_at_last_read);
  struct {
    unsigned connector;
    const char *enabled, *dpms;
    bool reads;
  } steps[] = {
      {0, "enabled\n", "On\n", true},   // a lit output: keep reading
      {0, "enabled\n", "Off\n", false}, // blanked: pause
      {0, "disabled\n", "On\n", false}, // not in use
      {2, "enabled\n", "On\n", false},  // a connector of card10, not card1
      {1, "enabled\n", "On\n", true},   // any lit output of the card
  };
  for (unsigned i = 0; i < sizeof(steps) / sizeof(*steps); i++) {
    connectors[steps[i].connector].enabled = steps[i].enabled;
    connectors[steps[i].connector].dpms = steps[i].dpms;
    unsigned reads = sensor_reads;
    uint64_t now = nvtop_time_u64(sample_time) + UINT64_C(200000000);
    sample_time = (nvtop_time){now / UINT64_C(1000000000), now % UINT64_C(1000000000)};
    gpuinfo_intel_refresh_dynamic_info(&gpu.base);
    gpuinfo_intel_get_running_processes(&gpu.base);
    CHECK(gpu.base.device_reads_skipped == !steps[i].reads);
    CHECK((sensor_reads > reads) == steps[i].reads);
  }
  // A sleeping device is left alone first, whatever its outputs
  runtime_status = "suspended\n";
  unsigned reads = sensor_reads;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(gpu.base.runtime_state == gpu_runtime_state_suspended && sensor_reads == reads);

  for (unsigned i = 0; i < sizeof(children) / sizeof(*children); i++) {
    snprintf(path, sizeof(path), "%s/%s", card_syspath, children[sizeof(children) / sizeof(*children) - 1 - i]);
    rmdir(path);
  }
  rmdir(card_syspath);
  rmdir(root);
  snprintf(card_syspath, sizeof(card_syspath), "/nvtop-test-card");
  clear_process_cache(&gpu.last_update_process_cache);
  clear_process_cache(&gpu.current_update_process_cache);
  return true;
}

// A long autosuspend delay stretches the grace period, and the energy delta
// across it past 2^32 µJ (and the old µJ * 1e9 product past 2^63).
static bool energy_long_pause(void) {
  init_gpu();
  pm_delay = "60000\n";
  clock_mhz = 0;
  baseline_read();
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  gpuinfo_intel_get_running_processes(&gpu.base);
  CHECK(gpu.runtime_pm.idle_at_last_read);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, power_draw) && gpu.base.dynamic_info.power_draw == 0);
  // 60 s + 25% + 200 ms: still within the grace period
  sample_time = (nvtop_time){175, 199999999};
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(gpu.base.device_reads_skipped);
  // 300 W over the 75.2 s pause: 22.56 kJ
  sample_time = (nvtop_time){175, 200000000};
  energy_uj += UINT64_C(300) * 75200000;
  clock_mhz = 900;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(!gpu.base.device_reads_skipped);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, power_draw) &&
        gpu.base.dynamic_info.power_draw == 300000);
  // A counter reset by a suspend nvtop did not see gives no average
  sample_time.tv_sec++;
  energy_uj = 1000;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, power_draw));
  sample_time.tv_sec++;
  energy_uj += 45000000;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, power_draw) &&
        gpu.base.dynamic_info.power_draw == 45000);
  clear_process_cache(&gpu.last_update_process_cache);
  clear_process_cache(&gpu.current_update_process_cache);
  return true;
}

int main(int argc, char **argv) {
  static const struct {
    const char *name;
    bool (*run)(void);
  } cases[] = {{"suspending", suspending},
               {"suspended", suspended},
               {"unavailable_status", unavailable_status},
               {"shared_sleep", shared_sleep},
               {"shared_cooldown", shared_cooldown},
               {"shared_memory_unavailable", shared_memory_unavailable},
               {"resume_sampling", resume_sampling},
               {"cooldown_sampling", cooldown_sampling},
               {"unavailable_autosuspend", unavailable_autosuspend},
               {"decreasing_counters", decreasing_counters},
               {"baseline_required", baseline_required},
               {"busy_clients", busy_clients},
               {"grace_process_values", grace_process_values},
               {"energy_long_pause", energy_long_pause},
               {"display_active", display_active}};
  if (argc != 2)
    return EXIT_FAILURE;
  for (unsigned i = 0; i < sizeof(cases) / sizeof(*cases); ++i)
    if (!strcmp(argv[1], cases[i].name))
      return cases[i].run() ? EXIT_SUCCESS : EXIT_FAILURE;
  return EXIT_FAILURE;
}
