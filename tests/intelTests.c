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
  if (!value) {
    errno = ENOENT;
    return NULL;
  }
  return fmemopen((void *)value, strlen(value), "r");
}

int test_get_syspath(nvtop_device *device, const char **path) {
  *path = device == &hwmon_device  ? "/nvtop-test-hwmon"
          : device == &card_device ? "/nvtop-test-card"
                                   : "/nvtop-test-pci";
  return 0;
}

int test_new_from_syspath(nvtop_device **ret, const char *path) {
  *ret = !strcmp(path, "/nvtop-test-hwmon")  ? &hwmon_device
         : !strcmp(path, "/nvtop-test-card") ? &card_device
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
  else if (!strcmp(attr, "energy1_input"))
    *value = "1000000";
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
  CHECK(meminfo_reads == 2);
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

int main(int argc, char **argv) {
  static const struct {
    const char *name;
    bool (*run)(void);
  } cases[] = {{"suspending", suspending},
               {"suspended", suspended},
               {"unavailable_status", unavailable_status},
               {"shared_sleep", shared_sleep},
               {"shared_cooldown", shared_cooldown},
               {"shared_memory_unavailable", shared_memory_unavailable}};
  if (argc != 2)
    return EXIT_FAILURE;
  for (unsigned i = 0; i < sizeof(cases) / sizeof(*cases); ++i)
    if (!strcmp(argv[1], cases[i].name))
      return cases[i].run() ? EXIT_SUCCESS : EXIT_FAILURE;
  return EXIT_FAILURE;
}
