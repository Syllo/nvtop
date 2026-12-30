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
#include <ftw.h>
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
static const char *hwmon_fan_input[4], *hwmon_fan_max[4], *hwmon_pwm[4];
#define hwmon_fan1_input hwmon_fan_input[1]
#define hwmon_fan2_input hwmon_fan_input[2]
#define hwmon_fan3_input hwmon_fan_input[3]
#define hwmon_fan1_max hwmon_fan_max[1]
#define hwmon_fan2_max hwmon_fan_max[2]
#define hwmon_fan3_max hwmon_fan_max[3]
#define hwmon_pwm1 hwmon_pwm[1]
static const char *xe_mem_freq[2][2];
static const char *hwmon_power[2][5]; // max, cap, cap_max, crit, rated_max
static unsigned long long vram_total = MiB(8192), vram_used = MiB(2048);
static unsigned long long vram1_total = MiB(8192), vram1_used;
static bool vram_region = true, vram1_region, mem_regions_query_fails;
static unsigned clock_mhz, sensor_reads, ioctl_reads, link_reads, accounting_reads, meminfo_reads;
static unsigned sensor_delay_ms;
static uint64_t energy_uj;
static bool hwmon_energy1_available;
static const char *hwmon_energy2;
static const char *card_syspath = "/nvtop-test-card";
// The connectors of the card, in the drm/card1 directory of the PCI device
static struct {
  const char *name, *enabled, *dpms;
} connectors[] = {{"card1-DP-1", NULL, NULL}, {"card1-HDMI-A-1", NULL, NULL}, {"card10-DP-1", NULL, NULL}};

// The runtime PM of the PCI device is read from a real directory, written from
// runtime_status, pm_control, pm_delay and the connectors (NULL for a missing
// file) each time the backend reads the clock, which it does before reading them
static char pci_root[] = "/tmp/nvtop-intel-pci-XXXXXX";
static int pci_fd = -1;

static int remove_entry(const char *path, const struct stat *st, int flag, struct FTW *ftw) {
  (void)st;
  (void)flag;
  (void)ftw;
  return remove(path);
}

static void remove_pci_root(void) { nftw(pci_root, remove_entry, 16, FTW_DEPTH | FTW_PHYS); }

static void write_pci_attribute(const char *attribute, const char *value) {
  if (!value) {
    unlinkat(pci_fd, attribute, 0);
    return;
  }
  int fd = openat(pci_fd, attribute, O_WRONLY | O_CREAT | O_TRUNC | O_CLOEXEC, 0600);
  if (fd < 0)
    return;
  ssize_t written = write(fd, value, strlen(value));
  (void)written;
  close(fd);
}

static void sync_pci_root(void) {
  if (pci_fd < 0)
    return;
  write_pci_attribute("power/runtime_status", runtime_status);
  write_pci_attribute("power/control", pm_control);
  write_pci_attribute("power/autosuspend_delay_ms", pm_delay);
  for (unsigned i = 0; i < sizeof(connectors) / sizeof(*connectors); i++) {
    char path[64];
    snprintf(path, sizeof(path), "drm/card1/%s/enabled", connectors[i].name);
    write_pci_attribute(path, connectors[i].enabled);
    snprintf(path, sizeof(path), "drm/card1/%s/dpms", connectors[i].name);
    write_pci_attribute(path, connectors[i].dpms);
  }
}

static void make_pci_root(void) {
  if (pci_fd >= 0)
    return;
  if (!mkdtemp(pci_root))
    return;
  atexit(remove_pci_root);
  pci_fd = open(pci_root, O_RDONLY | O_DIRECTORY | O_CLOEXEC);
  mkdirat(pci_fd, "power", 0700);
  mkdirat(pci_fd, "drm", 0700);
  mkdirat(pci_fd, "drm/card1", 0700);
  for (unsigned i = 0; i < sizeof(connectors) / sizeof(*connectors); i++) {
    char path[64];
    snprintf(path, sizeof(path), "drm/card1/%s", connectors[i].name);
    mkdirat(pci_fd, path, 0700);
  }
}

// SR-IOV sysfs attributes and links of the PCI devices, by path
static struct {
  const char *path, *value;
} sysfs_files[8], sysfs_links[8];
static unsigned sysfs_file_count, sysfs_link_count;

ssize_t intel_test_readlink(const char *path, char *buf, size_t size) {
  for (unsigned i = 0; i < sysfs_link_count; i++) {
    if (strcmp(path, sysfs_links[i].path))
      continue;
    size_t len = strlen(sysfs_links[i].value);
    if (len > size)
      len = size;
    memcpy(buf, sysfs_links[i].value, len);
    return (ssize_t)len;
  }
  errno = ENOENT;
  return -1;
}

int intel_test_clock_gettime(clockid_t clock_id, struct timespec *out) {
  (void)clock_id;
  *out = sample_time;
  sync_pci_root();
  return 0;
}

FILE *intel_test_fopen(const char *path, const char *mode) {
  (void)mode;
  const char *value = NULL;
  if (!strcmp(path, "/nvtop-test-pci/power/runtime_suspended_time"))
    ++accounting_reads;
  else if (!strcmp(path, "/proc/meminfo")) {
    ++meminfo_reads;
    value = meminfo;
  }
  for (unsigned i = 0; i < sysfs_file_count; i++)
    if (!strcmp(path, sysfs_files[i].path))
      value = sysfs_files[i].value;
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

static bool mock_xe_mem_freq(const char *attr, const char **value) {
  for (unsigned tile = 0; tile < 2; ++tile) {
    for (unsigned style = 0; style < 2; ++style) {
      char name[64];
      if (style == 0)
        snprintf(name, sizeof(name), "tile%u/memory/freq0/max_freq", tile);
      else
        snprintf(name, sizeof(name), "tile%u/memory/max_freq", tile);
      if (!strcmp(attr, name) && xe_mem_freq[tile][style]) {
        *value = xe_mem_freq[tile][style];
        return true;
      }
    }
  }
  return false;
}

static bool mock_hwmon_fan(const char *attr, const char **value) {
  for (unsigned channel = 1; channel <= 3; ++channel) {
    char name[32];
    snprintf(name, sizeof(name), "fan%u_input", channel);
    if (!strcmp(attr, name) && hwmon_fan_input[channel]) {
      *value = hwmon_fan_input[channel];
      return true;
    }
    snprintf(name, sizeof(name), "fan%u_max", channel);
    if (!strcmp(attr, name) && hwmon_fan_max[channel]) {
      *value = hwmon_fan_max[channel];
      return true;
    }
    snprintf(name, sizeof(name), "pwm%u", channel);
    if (!strcmp(attr, name) && hwmon_pwm[channel]) {
      *value = hwmon_pwm[channel];
      return true;
    }
  }
  return false;
}

static bool mock_hwmon_power_attr(const char *attr, const char **value) {
  static const char *const names[5] = {"max", "cap", "cap_max", "crit", "rated_max"};
  for (unsigned channel = 0; channel < 2; ++channel) {
    for (unsigned attr_index = 0; attr_index < 5; ++attr_index) {
      char name[32];
      snprintf(name, sizeof(name), "power%u_%s", channel + 1, names[attr_index]);
      if (!strcmp(attr, name) && hwmon_power[channel][attr_index]) {
        *value = hwmon_power[channel][attr_index];
        return true;
      }
    }
  }
  return false;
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
    return 0;
  }
  if (!strcmp(attr, "tile0/gt0/freq0/max_freq") || !strcmp(attr, "gt_max_freq_mhz")) {
    *value = "1800";
    return 0;
  }
  if (mock_xe_mem_freq(attr, value))
    return 0;
  if (!strcmp(attr, "temp2_input")) {
    *value = "40000";
    return 0;
  }
  if (mock_hwmon_fan(attr, value))
    return 0;
  if (mock_hwmon_power_attr(attr, value))
    return 0;
  if (hwmon_energy1_available && !strcmp(attr, "energy1_input")) {
    static char energy[24];
    snprintf(energy, sizeof(energy), "%" PRIu64, energy_uj);
    *value = energy;
    return 0;
  }
  if (hwmon_energy2 && !strcmp(attr, "energy2_input")) {
    *value = hwmon_energy2;
    return 0;
  }
  *value = NULL;
  return -ENOENT;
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
  if (query->query != DRM_XE_DEVICE_QUERY_MEM_REGIONS || mem_regions_query_fails) {
    errno = EINVAL;
    return -1;
  }
  unsigned vram_regions = vram_region ? (vram1_region ? 2 : 1) : 0;
  unsigned num_regions = 1 + vram_regions;
  unsigned size = sizeof(struct drm_xe_query_mem_regions) + num_regions * sizeof(struct drm_xe_mem_region);
  if (!query->size) {
    query->size = size;
    return 0;
  }
  struct drm_xe_query_mem_regions *regions = (void *)(uintptr_t)query->data;
  memset(regions, 0, size);
  regions->num_mem_regions = num_regions;
  regions->mem_regions[0].mem_class = DRM_XE_MEM_REGION_CLASS_SYSMEM;
  if (vram_regions >= 1)
    regions->mem_regions[1] = (struct drm_xe_mem_region){
        .mem_class = DRM_XE_MEM_REGION_CLASS_VRAM, .total_size = vram_total, .used = vram_used};
  if (vram_regions >= 2)
    regions->mem_regions[2] = (struct drm_xe_mem_region){
        .mem_class = DRM_XE_MEM_REGION_CLASS_VRAM, .total_size = vram1_total, .used = vram1_used};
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
  make_pci_root();
  gpu.sysfs_fd = pci_fd;
  for (unsigned i = 0; i < sizeof(connectors) / sizeof(*connectors); i++)
    connectors[i].enabled = connectors[i].dpms = NULL;
  sample_time = (nvtop_time){100, 0};
  runtime_status = "active\n";
  pm_control = "auto\n";
  pm_delay = "1000\n";
  meminfo = "MemTotal: 16384 kB\nMemAvailable: 6144 kB\n";
  memset(hwmon_fan_input, 0, sizeof(hwmon_fan_input));
  memset(hwmon_fan_max, 0, sizeof(hwmon_fan_max));
  memset(hwmon_pwm, 0, sizeof(hwmon_pwm));
  memset(xe_mem_freq, 0, sizeof(xe_mem_freq));
  memset(hwmon_power, 0, sizeof(hwmon_power));
  hwmon_fan1_input = "1200";
  hwmon_power[0][0] = "190000000";
  xe_mem_freq[0][0] = "2000";
  clock_mhz = 900;
  energy_uj = 1000000;
  hwmon_energy1_available = true;
  hwmon_energy2 = NULL;
  sensor_reads = ioctl_reads = link_reads = accounting_reads = meminfo_reads = sensor_delay_ms = 0;
  vram_total = MiB(8192);
  vram_used = MiB(2048);
  vram1_total = MiB(8192);
  vram1_used = 0;
  vram_region = true;
  vram1_region = false;
  mem_regions_query_fails = false;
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

// Exercise each engine class with the real parsers, including classes whose
// counters are not retained in gpu_process. A quiet refresh keeps past work.
static bool fdinfo_types(void) {
  const char *keys[2][5] = {{"render", "compute", "copy", "video", "video-enhance"},
                            {"rcs", "ccs", "bcs", "vcs", "vecs"}};
  // Copy-only work is of no known kind; without counters the work is unknown
  const enum gpu_process_type expected[] = {
      gpu_process_idle,  gpu_process_graphical, gpu_process_compute,           gpu_process_unknown,
      gpu_process_video, gpu_process_video,     gpu_process_graphical_compute, gpu_process_unknown};
  for (unsigned driver = 0; driver < 2; ++driver) {
    init_gpu();
    for (unsigned scenario = 0; scenario < sizeof(expected) / sizeof(*expected); ++scenario) {
      for (unsigned sample = 0; sample < 2; ++sample) {
        FILE *file = tmpfile();
        CHECK(file);
        fprintf(file, "drm-pdev: %s\ndrm-client-id: %u\n", gpu.base.pdev, scenario + 1);
        if (scenario != 7) {
          for (unsigned engine = 0; engine < 5; ++engine) {
            unsigned busy = (scenario == engine + 1 || (scenario == 6 && engine < 2)) ? 5 : 0;
            fprintf(file, "drm-%s-%s: %u%s\n", driver ? "cycles" : "engine", keys[driver][engine], busy,
                    driver ? "" : " ns");
          }
        }
        rewind(file);
        struct gpu_process process = {.pid = 100, .type = gpu_process_unknown};
        bool accepted = driver ? parse_drm_fdinfo_intel_xe(&gpu.base, file, &process)
                               : parse_drm_fdinfo_intel_i915(&gpu.base, file, &process);
        fclose(file);
        CHECK(accepted && process.type == expected[scenario]);
        if (sample && scenario == 1 && !driver)
          CHECK(GPUINFO_PROCESS_FIELD_VALID(&process, gpu_usage) && process.gpu_usage == 0);
        gpuinfo_intel_get_running_processes(&gpu.base);
        sample_time.tv_sec++;
      }
    }
    clear_process_cache(&gpu.last_update_process_cache);
    clear_process_cache(&gpu.current_update_process_cache);
  }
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
  CHECK(nvtop_time_u64(gpu.pacing.last_read) == UINT64_C(100100000000));
  CHECK(parse_cycles(7, 100, 1000, &process));
  // fdinfo was last read later than the sensors.
  sample_time = (nvtop_time){100, 500000000};
  gpuinfo_intel_get_running_processes(&gpu.base);
  CHECK(nvtop_time_u64(gpu.pacing.last_read) == UINT64_C(100500000000));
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
    CHECK(nvtop_time_u64(gpu.pacing.last_read) == UINT64_C(100500000000));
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
// the device does, rather than turning to N/A every other refresh. Not once the
// device slept: the next refresh may find it suspended, or already resuming.
static bool grace_process_values_until(const char *sleep_status) {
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
  // Asleep: the values are dropped, and not shown after the wake-up either
  runtime_status = sleep_status;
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

static bool grace_process_values(void) { return grace_process_values_until("suspended\n"); }
static bool grace_process_values_resuming(void) { return grace_process_values_until("resuming\n"); }

// A lit output keeps the device awake: pausing would only show stale values
static bool display_active(void) {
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

  clear_process_cache(&gpu.last_update_process_cache);
  clear_process_cache(&gpu.current_update_process_cache);
  return true;
}

static void advance(uint64_t milliseconds) {
  uint64_t now = nvtop_time_u64(sample_time) + milliseconds * UINT64_C(1000000);
  sample_time = (nvtop_time){now / UINT64_C(1000000000), now % UINT64_C(1000000000)};
}

// A busy GT is read at every refresh, and for 30 s from the refresh after the
// read that last saw it busy;
// i915 tells no idle GT and is always read, as is any device when nvtop does not
// let devices sleep
static bool busy_hold(void) {
  init_gpu();
  baseline_read();
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(!gpu.runtime_pm.idle_at_last_read && gpu.runtime_pm.last_read_complete);
  clock_mhz = 0;
  advance(100);
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(!gpu.base.device_reads_skipped && gpu.runtime_pm.idle_at_last_read);
  advance(100);
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(!gpu.base.device_reads_skipped);
  advance(29800);
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(!gpu.base.device_reads_skipped);
  // 30 s after the refresh that first found the GT idle: each refresh is held
  // by what the read before it saw
  advance(100);
  unsigned reads = sensor_reads;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(gpu.base.device_reads_skipped && sensor_reads == reads);

  for (unsigned let_sleep = 0; let_sleep < 2; let_sleep++) {
    init_gpu();
    gpu.driver = let_sleep ? DRIVER_I915 : DRIVER_XE;
    device_pm_set_policy((struct device_pm_policy){let_sleep, DEVICE_PM_DEFAULT_HOLD_S});
    clock_mhz = 0;
    baseline_read();
    for (unsigned i = 0; i < 4; i++) {
      gpuinfo_intel_refresh_dynamic_info(&gpu.base);
      CHECK(!gpu.base.device_reads_skipped);
      advance(i == 2 ? 40000 : 100);
    }
    // A sleeping device is left alone
    runtime_status = "suspended\n";
    gpuinfo_intel_refresh_dynamic_info(&gpu.base);
    CHECK(gpu.base.device_reads_skipped && gpu.base.runtime_state == gpu_runtime_state_suspended);
  }
  device_pm_set_policy((struct device_pm_policy){true, DEVICE_PM_DEFAULT_HOLD_S});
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

static bool energy_zero(void) {
  static const uint64_t energy_samples[] = {10000000, 0, 30000000};
  static const char *const package_samples[] = {"10000000", " \t0\n", "30000000"};
  for (unsigned scenario = 0; scenario < 3; ++scenario) {
    init_gpu();
    if (scenario == 0) {
      gpu.driver = DRIVER_I915;
      hwmon_energy2 = "50000000";
    }
    hwmon_energy1_available = scenario != 2;
    const struct gpuinfo_dynamic_info *info = &gpu.base.dynamic_info;
    for (unsigned sample = 0; sample < 3; ++sample) {
      energy_uj = energy_samples[sample];
      if (!hwmon_energy1_available)
        hwmon_energy2 = package_samples[sample];
      gpuinfo_intel_refresh_dynamic_info(&gpu.base);
      if (sample < 2)
        CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, power_draw));
      else
        CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, power_draw) && info->power_draw == 30000);
      advance(1000);
    }
  }
  return true;
}

static bool energy_channel_change(void) {
  init_gpu();
  const struct gpuinfo_dynamic_info *info = &gpu.base.dynamic_info;
  static const uint64_t card_samples[] = {10000000, 0, 0, 100000000, 110000000};
  static const char *const package_samples[] = {"50000000", "50000000", "80000000", "90000000", "100000000"};
  static const unsigned expected_power[] = {0, 0, 30000, 0, 10000};
  for (unsigned sample = 0; sample < sizeof(card_samples) / sizeof(*card_samples); ++sample) {
    energy_uj = card_samples[sample];
    hwmon_energy2 = package_samples[sample];
    gpuinfo_intel_refresh_dynamic_info(&gpu.base);
    if (expected_power[sample])
      CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, power_draw) && info->power_draw == expected_power[sample]);
    else
      CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, power_draw));
    advance(1000);
  }
  return true;
}

// ---- SR-IOV ------------------------------------------------------------------

static void sriov_sysfs(void) {
  sysfs_file_count = sysfs_link_count = 0;
#define FILE_(p, v)                                                                                                    \
  sysfs_files[sysfs_file_count++] = (typeof(sysfs_files[0])) { "/sys/bus/pci/devices/" p, v }
#define LINK_(p, v)                                                                                                    \
  sysfs_links[sysfs_link_count++] = (typeof(sysfs_links[0])) { "/sys/bus/pci/devices/" p, v }
  FILE_("0000:03:00.0/sriov_totalvfs", "4\n");
  FILE_("0000:03:00.0/sriov_numvfs", "2\n");
  FILE_("0000:03:00.0/sriov_admin/vf2/profile/vram_quota", "2147483648\n");
  LINK_("0000:03:00.0/virtfn0", "../0000:03:00.1");
  LINK_("0000:03:00.0/virtfn1", "../0000:03:00.2");
  LINK_("0000:03:00.1/physfn", "../0000:03:00.0");
  LINK_("0000:03:00.2/physfn", "../0000:03:00.0");
  LINK_("0000:03:00.1/driver", "../../../../bus/pci/drivers/xe");
  LINK_("0000:03:00.2/driver", "../../../../bus/pci/drivers/vfio-pci");
#undef FILE_
#undef LINK_
}

// A PF, the VF xe drives on the host and a regular GPU, as discovered
static void sriov_devices(struct list_head *devices, unsigned *count) {
  sriov_sysfs();
  intel_gpu_count = 3;
  gpu_infos = calloc(intel_gpu_count, sizeof(*gpu_infos));
  const char *pdevs[] = {"0000:01:00.0", "0000:03:00.0", "0000:03:00.1"};
  INIT_LIST_HEAD(devices);
  for (unsigned i = 0; i < intel_gpu_count; i++) {
    struct gpu_info_intel *dev = &gpu_infos[i];
    dev->base.vendor = &gpu_vendor_intel;
    dev->driver = DRIVER_XE;
    snprintf(dev->base.pdev, sizeof(dev->base.pdev), "%s", pdevs[i]);
    gpuinfo_intel_xe_detect_sriov(dev);
    list_add_tail(&dev->base.list, devices);
  }
  *count = intel_gpu_count;
  link_sriov_vfs(count);
}

static void free_sriov_devices(void) {
  for (unsigned i = 0; i < intel_gpu_count; i++) {
    gpuinfo_intel_xe_close_fn_pmu(&gpu_infos[i]);
    gpuinfo_intel_xe_free_sriov(&gpu_infos[i]);
    free(gpu_infos[i].base.processes);
    free(gpu_infos[i].retained_processes);
    clear_process_cache(&gpu_infos[i].last_update_process_cache);
    clear_process_cache(&gpu_infos[i].current_update_process_cache);
  }
  free(gpu_infos);
  gpu_infos = NULL;
  intel_gpu_count = 0;
  sysfs_file_count = sysfs_link_count = 0;
}

// The PF lists its functions; the VF xe drives on the host leaves the device list
static bool sriov_discovery(void) {
  struct list_head devices;
  unsigned count;
  sriov_devices(&devices, &count);
  struct gpu_info_intel *regular = &gpu_infos[0], *pf = &gpu_infos[1], *vf = &gpu_infos[2];
  CHECK(count == 2);
  CHECK(devices.next == &regular->base.list && regular->base.list.next == &pf->base.list &&
        pf->base.list.next == &devices);
  CHECK(regular->base.sriov_function_count == 0 && !regular->sriov_capable);
  CHECK(pf->sriov_capable && pf->sriov_numvfs == 2 && pf->base.sriov_function_count == 3);
  CHECK(!strcmp(pf->base.sriov_functions[0].pdev, "0000:03:00.0"));
  CHECK(!strcmp(pf->base.sriov_functions[1].pdev, "0000:03:00.1"));
  CHECK(!strcmp(pf->base.sriov_functions[2].pdev, "0000:03:00.2"));
  CHECK(pf->sriov_host_vfs[0] == vf && pf->sriov_host_vfs[1] == NULL);
  CHECK(vf->sriov_pf == pf && vf->sriov_vf_index == 1 && !strcmp(vf->sriov_pf_pdev, "0000:03:00.0"));
  CHECK(vf->base.sriov_function_count == 0);
  free_sriov_devices();
  return true;
}

// The driver of each VF, and the memory of the one xe drives on the host
static bool sriov_vf_memory(void) {
  struct list_head devices;
  unsigned count;
  sriov_devices(&devices, &count);
  struct gpu_info_intel *pf = &gpu_infos[1], *vf = &gpu_infos[2];
  vf->card_fd = 17;
  gpuinfo_intel_xe_refresh_sriov(pf);
  const struct gpu_sriov_function *functions = pf->base.sriov_functions;
  CHECK(!strcmp(functions[1].driver, "xe") && !strcmp(functions[2].driver, "vfio-pci"));
  CHECK(functions[1].memory_valid && functions[1].total_memory == MiB(8192) && functions[1].used_memory == MiB(2048));
  // The VF passed to a VM only has the size of its quota
  CHECK(!functions[2].memory_valid && functions[2].total_memory_valid && functions[2].total_memory == MiB(2048));
  // No PMU: the load of the functions stays unknown
  CHECK(pf->xe_fn_pmu.state == XE_FN_PMU_UNAVAILABLE);
  for (unsigned fn = 0; fn < 3; fn++)
    CHECK(!functions[fn].gpu_util_valid && !functions[fn].decoder_valid);
  // A host VF that reports no VRAM region gets its size from its quota
  vram_region = false;
  sysfs_files[sysfs_file_count++] =
      (typeof(sysfs_files[0])){"/sys/bus/pci/devices/0000:03:00.0/sriov_admin/vf1/profile/vram_quota", "4294967296\n"};
  gpuinfo_intel_xe_refresh_sriov(pf);
  CHECK(!functions[1].memory_valid && functions[1].total_memory_valid && functions[1].total_memory == MiB(4096));
  vram_region = true;
  // A VF that left xe is no longer queried
  sysfs_links[4].value = "../../../../bus/pci/drivers/vfio-pci";
  ioctl_reads = 0;
  gpuinfo_intel_xe_refresh_sriov(pf);
  CHECK(!functions[1].memory_valid && ioctl_reads == 0 && !strcmp(functions[1].driver, "vfio-pci"));
  free_sriov_devices();
  return true;
}

// A VF that reports its capacity but not its usage, like a kernel that needs
// CAP_PERFMON for it, gets the usage from its processes
static bool sriov_vf_memory_from_processes(void) {
  struct list_head devices;
  unsigned count;
  sriov_devices(&devices, &count);
  struct gpu_info_intel *pf = &gpu_infos[1], *vf = &gpu_infos[2];
  vf->card_fd = 17;
  vram_used = 0;
  gpuinfo_intel_xe_refresh_sriov(pf);
  struct gpu_sriov_function *functions = pf->base.sriov_functions;
  CHECK(functions[1].total_memory_valid && functions[1].total_memory == MiB(8192) && !functions[1].memory_valid);
  CHECK(functions[2].total_memory_valid);
  struct gpu_process processes[2] = {{.pid = 10}, {.pid = 20, .sriov_function = 1}};
  SET_GPUINFO_PROCESS(&processes[0], gpu_memory_usage, MiB(512));
  SET_GPUINFO_PROCESS(&processes[1], gpu_memory_usage, MiB(1024));
  struct gpu_process *own_processes = pf->base.processes;
  pf->base.processes = processes;
  pf->base.processes_count = 2;
  gpuinfo_fix_dynamic_info_from_process_info(&devices);
  CHECK(functions[1].memory_valid && functions[1].used_memory == MiB(1024));
  // No process shows what VF2 uses of its quota
  CHECK(!functions[2].memory_valid);
  pf->base.processes = own_processes;
  pf->base.processes_count = 0;
  free_sriov_devices();
  return true;
}

static FILE *pmu_counters[2][3];

static void set_counter(unsigned engine, unsigned fn, uint64_t value) {
  FILE *file = pmu_counters[engine][fn];
  rewind(file);
  fwrite(&value, sizeof(value), 1, file);
  fflush(file);
  lseek(fileno(file), 0, SEEK_SET);
}

// The load of each function and of the whole GPU, from the per-function counters
static bool sriov_function_load(void) {
  struct list_head devices;
  unsigned count;
  sriov_devices(&devices, &count);
  struct gpu_info_intel *pf = &gpu_infos[1];
  // A render and a video decode engine, counting at 1 kHz, for the 3 functions
  pf->xe_fn_pmu.state = XE_FN_PMU_READY;
  pf->xe_fn_pmu.num_functions = 3;
  pf->xe_fn_pmu.num_engines = 2;
  pf->xe_fn_pmu.class_capacity[DRM_XE_ENGINE_CLASS_RENDER] = 1;
  pf->xe_fn_pmu.class_capacity[DRM_XE_ENGINE_CLASS_VIDEO_DECODE] = 1;
  pf->xe_fn_pmu.class_complete = calloc(3, sizeof(*pf->xe_fn_pmu.class_complete));
  const unsigned classes[2] = {DRM_XE_ENGINE_CLASS_RENDER, DRM_XE_ENGINE_CLASS_VIDEO_DECODE};
  for (unsigned e = 0; e < 2; e++) {
    pf->xe_fn_pmu.engine[e].engine_class = classes[e];
    pf->xe_fn_pmu.engine[e].ref_clock = 1000;
    pf->xe_fn_pmu.engine[e].fd = malloc(3 * sizeof(int));
    pf->xe_fn_pmu.engine[e].prev_active = calloc(3, sizeof(uint64_t));
    for (unsigned fn = 0; fn < 3; fn++) {
      // The video counter of VF2 did not open
      if (e == 1 && fn == 2) {
        pf->xe_fn_pmu.engine[e].fd[fn] = -1;
        continue;
      }
      pmu_counters[e][fn] = tmpfile();
      CHECK(pmu_counters[e][fn]);
      pf->xe_fn_pmu.engine[e].fd[fn] = dup(fileno(pmu_counters[e][fn]));
      pf->xe_fn_pmu.class_complete[fn][classes[e]]++;
      set_counter(e, fn, 1000);
    }
  }
  sample_time = (nvtop_time){100, 0};
  gpuinfo_intel_xe_refresh_sriov(pf);
  CHECK(pf->xe_fn_pmu.have_prev && !GPUINFO_DYNAMIC_FIELD_VALID(&pf->base.dynamic_info, gpu_util_rate));
  // One second later: the PF 10% busy on render, VF1 30% on render and 40% on video
  sample_time.tv_sec++;
  set_counter(0, 0, 1100);
  set_counter(0, 1, 1300);
  set_counter(0, 2, 1000);
  set_counter(1, 0, 1000);
  set_counter(1, 1, 1400);
  for (unsigned e = 0; e < 2; e++)
    for (unsigned fn = 0; fn < 3; fn++)
      if (pf->xe_fn_pmu.engine[e].fd[fn] >= 0)
        lseek(pf->xe_fn_pmu.engine[e].fd[fn], 0, SEEK_SET);
  gpuinfo_intel_xe_refresh_sriov(pf);
  const struct gpuinfo_dynamic_info *info = &pf->base.dynamic_info;
  const struct gpu_sriov_function *functions = pf->base.sriov_functions;
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, gpu_util_rate) && info->gpu_util_rate == 40);
  CHECK(pf->base.gpu_util_rate_measured);
  // A video counter is missing: neither the device nor VF2 report the video load
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, decoder_rate));
  CHECK(functions[0].gpu_util_valid && functions[0].gpu_util_rate == 10);
  CHECK(functions[1].gpu_util_valid && functions[1].gpu_util_rate == 30);
  CHECK(functions[2].gpu_util_valid && functions[2].gpu_util_rate == 0);
  CHECK(functions[0].decoder_valid && functions[0].decoder_rate == 0);
  CHECK(functions[1].decoder_valid && functions[1].decoder_rate == 40 && functions[1].encoder_rate == 40);
  CHECK(!functions[2].decoder_valid);
  free_sriov_devices();
  for (unsigned e = 0; e < 2; e++)
    for (unsigned fn = 0; fn < 3; fn++)
      if (pmu_counters[e][fn])
        fclose(pmu_counters[e][fn]);
  memset(pmu_counters, 0, sizeof(pmu_counters));
  return true;
}

// The processes of the VF xe drives on the host are listed with the PF's
static bool sriov_vf_processes(void) {
  struct list_head devices;
  unsigned count;
  sriov_devices(&devices, &count);
  struct gpu_info_intel *pf = &gpu_infos[1], *vf = &gpu_infos[2];
  struct gpu_info *devs[2] = {&pf->base, &vf->base};
  pid_t pids[2] = {10, 20};
  for (unsigned i = 0; i < 2; i++) {
    devs[i]->processes = calloc(1, sizeof(*devs[i]->processes));
    devs[i]->processes_array_size = 1;
    devs[i]->processes_count = 1;
    devs[i]->processes[0].pid = pids[i];
    devs[i]->processes_query_succeeded = true;
  }
  sample_time = (nvtop_time){100, 0};
  gpuinfo_intel_get_running_processes(&pf->base);
  CHECK(pf->base.processes_count == 2 && pf->base.processes_query_succeeded);
  CHECK(pf->base.processes[0].pid == 10 && pf->base.processes[0].sriov_function == 0);
  CHECK(pf->base.processes[1].pid == 20 && pf->base.processes[1].sriov_function == 1);
  CHECK(vf->base.processes_count == 0);
  // A failed scan of the VF fails the list of the PF
  pf->base.processes_count = 0;
  vf->base.processes_count = 1;
  vf->base.processes_query_succeeded = false;
  gpuinfo_intel_get_running_processes(&pf->base);
  CHECK(pf->base.processes_count == 1 && !pf->base.processes_query_succeeded);
  free_sriov_devices();
  return true;
}

// Walk Xe's three fan channels in order and use the first readable speed/max pair, else the first PWM channel
static bool hwmon_fan_channels(void) {
  init_gpu();
  const struct gpuinfo_dynamic_info *info = &gpu.base.dynamic_info;

  // Invalid/absent fan1 input is skipped in favour of the next readable fan channel
  hwmon_fan1_input = "invalid";
  hwmon_fan2_input = "1500";
  hwmon_fan2_max = "3000";
  hwmon_pwm1 = "255";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_rpm) && info->fan_rpm == 1500);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_speed) && info->fan_speed == 50);

  // A real zero RPM on the first readable channel is valid and does not skip to fan3
  hwmon_fan1_input = NULL;
  hwmon_fan2_input = "0";
  hwmon_fan2_max = "3000";
  hwmon_fan3_input = "1800";
  hwmon_fan3_max = "3000";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_rpm) && info->fan_rpm == 0);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_speed) && info->fan_speed == 0);

  // fan3 is used when the earlier channels have no readable input
  hwmon_fan2_input = NULL;
  hwmon_fan3_input = "1800";
  hwmon_fan3_max = "3000";
  hwmon_pwm1 = "255";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_rpm) && info->fan_rpm == 1800);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_speed) && info->fan_speed == 60);

  // Missing or malformed max on the chosen fan does not fall back to another fan's max or to PWM
  hwmon_fan3_max = NULL;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_rpm) && info->fan_rpm == 1800);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, fan_speed));
  static const char *const bad_fan_max[] = {"", "0", "invalid", "-3000", "3000rpm", "99999999999999999999999"};
  for (unsigned i = 0; i < sizeof(bad_fan_max) / sizeof(*bad_fan_max); ++i) {
    hwmon_fan3_max = bad_fan_max[i];
    gpuinfo_intel_refresh_dynamic_info(&gpu.base);
    CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_rpm) && info->fan_rpm == 1800);
    CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, fan_speed));
  }

  // If no channel has a measured speed, take the first readable PWM channel
  hwmon_fan1_input = hwmon_fan2_input = hwmon_fan3_input = NULL;
  hwmon_pwm1 = "128";
  hwmon_pwm[2] = "255";
  hwmon_pwm[3] = "64";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, fan_rpm));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_speed) && info->fan_speed == 50);

  // pwm1 missing/invalid falls through to the first valid later PWM channel
  hwmon_pwm1 = "invalid";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_speed) && info->fan_speed == 100);

  hwmon_pwm[2] = "invalid";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_speed) && info->fan_speed == 25);
  return true;
}

// Read the maximum memory frequency from the first valid style of each Xe tile and take the highest tile value
static bool xe_mem_max_freq(void) {
  init_gpu();
  const struct gpuinfo_dynamic_info *info = &gpu.base.dynamic_info;

  // Default test fixture: tile0 PVC-style freq0 path
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, mem_clock_speed_max) && info->mem_clock_speed_max == 2000);

  // Crescent Island-style path on tile0
  xe_mem_freq[0][0] = NULL;
  xe_mem_freq[0][1] = "2400";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, mem_clock_speed_max) && info->mem_clock_speed_max == 2400);

  // A second tile contributes its maximum; the device reports the highest tile
  xe_mem_freq[1][1] = "2600";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, mem_clock_speed_max) && info->mem_clock_speed_max == 2600);

  // PVC-style path on tile1 is also considered, even when tile0 has a lower value
  xe_mem_freq[0][1] = "2100";
  xe_mem_freq[1][0] = "2800";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, mem_clock_speed_max) && info->mem_clock_speed_max == 2800);

  // Invalid and zero values on all tiles leave the field unset
  xe_mem_freq[0][0] = "0";
  xe_mem_freq[0][1] = "invalid";
  xe_mem_freq[1][0] = NULL;
  xe_mem_freq[1][1] = NULL;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, mem_clock_speed_max));
  return true;
}

// New 7.5 powerX_cap_max attributes are used after powerX_max/cap and before crit/rated_max
static bool hwmon_power_cap_max(void) {
  init_gpu();
  const struct gpuinfo_dynamic_info *info = &gpu.base.dynamic_info;

  // power1_max wins over power1_cap_max
  hwmon_power[0][0] = "140000000";
  hwmon_power[0][2] = "150000000";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, power_draw_max) && info->power_draw_max == 140000);

  // Card channel fallback from power1_cap_max
  hwmon_power[0][0] = NULL; // power1_max
  hwmon_power[0][1] = NULL; // power1_cap
  hwmon_power[0][2] = "150000000";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, power_draw_max) && info->power_draw_max == 150000);

  // The configured cap still wins over cap_max
  hwmon_power[0][1] = "170000000";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, power_draw_max) && info->power_draw_max == 170000);

  // Package channel fallback when card attrs are absent
  hwmon_power[0][1] = NULL;
  hwmon_power[0][2] = NULL;
  hwmon_power[1][0] = NULL;
  hwmon_power[1][1] = NULL;
  hwmon_power[1][2] = "120000000";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, power_draw_max) && info->power_draw_max == 120000);

  // A zero cap_max falls through to crit
  hwmon_power[1][2] = "0";
  hwmon_power[1][3] = "160000000";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, power_draw_max) && info->power_draw_max == 160000);

  // Zero cap_max with no later fallback leaves max power unset;
  // stale pointers from a failed getter must not keep the zero value.
  hwmon_power[1][3] = NULL;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, power_draw_max));

  // Malformed whitespace/negative values are ignored
  hwmon_power[1][2] = " \t-120000000";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, power_draw_max));

  // i915 only has power1; power2 attributes must not be consumed
  gpu.driver = DRIVER_I915;
  hwmon_power[1][2] = "120000000";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, power_draw_max));
  return true;
}

// Prefer measured fan1_input / fan1_max over target pwm1 duty; fall back to pwm1 only when fan1_input is unavailable
static bool hwmon_fan_speed(void) {
  init_gpu();
  const struct gpuinfo_dynamic_info *info = &gpu.base.dynamic_info;

  // fan1_input alone leaves fan_speed unset so the UI displays measured RPM
  hwmon_fan1_input = "1200";
  hwmon_fan1_max = NULL;
  hwmon_pwm1 = NULL;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_rpm) && info->fan_rpm == 1200);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, fan_speed));

  // fan1_input + pwm1 without fan1_max must NOT substitute target pwm1 for measured RPM
  hwmon_pwm1 = "128";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_rpm) && info->fan_rpm == 1200);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, fan_speed));

  // fan1_input + fan1_max computes measured percentage (min(fan_rpm * 100 / fan1_max, 100)), ignoring pwm1
  hwmon_fan1_input = "1200";
  hwmon_fan1_max = "3000";
  hwmon_pwm1 = "255";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_rpm) && info->fan_rpm == 1200);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_speed) && info->fan_speed == 40);

  // Real Battlemage values: 1887 * 100 / 4980 = 37%
  hwmon_fan1_input = "1887";
  hwmon_fan1_max = "4980";
  hwmon_pwm1 = "92";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_rpm) && info->fan_rpm == 1887);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_speed) && info->fan_speed == 37);

  // 0-RPM fan stop reports 0 RPM and 0%, not the target pwm1 duty
  hwmon_fan1_input = "0";
  hwmon_fan1_max = "3000";
  hwmon_pwm1 = "128";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_rpm) && info->fan_rpm == 0);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_speed) && info->fan_speed == 0);

  // Measured RPM above fan1_max clamps to 100%
  hwmon_fan1_input = "3500";
  hwmon_fan1_max = "3000";
  hwmon_pwm1 = "128";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_rpm) && info->fan_rpm == 3500);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_speed) && info->fan_speed == 100);

  // Large RPM values do not overflow 32-bit multiplication before division
  hwmon_fan1_input = "50000000";
  hwmon_fan1_max = "100000000";
  hwmon_pwm1 = NULL;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_rpm) && info->fan_rpm == 50000000);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_speed) && info->fan_speed == 50);

  // Surrounding whitespace in sysfs values is accepted
  hwmon_fan1_input = " 1500\n";
  hwmon_fan1_max = " 3000\n";
  hwmon_pwm1 = NULL;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_rpm) && info->fan_rpm == 1500);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_speed) && info->fan_speed == 50);

  // Zero or malformed fan1_max leaves fan_speed unset without falling back to pwm1
  hwmon_fan1_input = "1200";
  hwmon_pwm1 = "128";
  static const char *const bad_fan_max[] = {"0", "", "invalid", "-3000", "3000rpm", "99999999999999999999999"};
  for (unsigned i = 0; i < sizeof(bad_fan_max) / sizeof(*bad_fan_max); ++i) {
    hwmon_fan1_max = bad_fan_max[i];
    gpuinfo_intel_refresh_dynamic_info(&gpu.base);
    CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_rpm) && info->fan_rpm == 1200);
    CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, fan_speed));
  }

  // Missing fan1_input falls back to pwm1 (0..255 -> 0..100%)
  hwmon_fan1_input = NULL;
  hwmon_fan1_max = "3000";
  hwmon_pwm1 = NULL;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, fan_rpm));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, fan_speed));

  hwmon_pwm1 = "0";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, fan_rpm));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_speed) && info->fan_speed == 0);

  hwmon_pwm1 = "128";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, fan_rpm));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_speed) && info->fan_speed == 50);

  hwmon_pwm1 = "255";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, fan_rpm));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_speed) && info->fan_speed == 100);

  // Out-of-range pwm1 clamps to 100%, whitespace is accepted
  hwmon_pwm1 = "300";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, fan_rpm));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_speed) && info->fan_speed == 100);

  hwmon_pwm1 = " 64\n";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, fan_rpm));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_speed) && info->fan_speed == 25);

  // Malformed pwm1 leaves both fields unset
  static const char *const bad_pwm[] = {"", "invalid", "-5", "128abc", "99999999999999999999999"};
  for (unsigned i = 0; i < sizeof(bad_pwm) / sizeof(*bad_pwm); ++i) {
    hwmon_pwm1 = bad_pwm[i];
    gpuinfo_intel_refresh_dynamic_info(&gpu.base);
    CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, fan_rpm));
    CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, fan_speed));
  }

  // Unreadable/malformed fan1_input also falls back to pwm1
  hwmon_fan1_max = "3000";
  hwmon_pwm1 = "128";
  static const char *const bad_fan_input[] = {"", "invalid", "-10", "1200rpm", "99999999999999999999999"};
  for (unsigned i = 0; i < sizeof(bad_fan_input) / sizeof(*bad_fan_input); ++i) {
    hwmon_fan1_input = bad_fan_input[i];
    gpuinfo_intel_refresh_dynamic_info(&gpu.base);
    CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, fan_rpm));
    CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_speed) && info->fan_speed == 50);
  }

  // Both drivers (xe and i915) share the hwmon fan priority rule
  gpu.driver = DRIVER_I915;
  hwmon_fan1_input = "2000";
  hwmon_fan1_max = "4000";
  hwmon_pwm1 = "255";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_rpm) && info->fan_rpm == 2000);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_speed) && info->fan_speed == 50);

  hwmon_fan1_input = NULL;
  hwmon_pwm1 = "128";
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, fan_rpm));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, fan_speed) && info->fan_speed == 50);

  return true;
}

static bool xe_multitile_memory(void) {
  init_gpu();
  // Discovery counts the VRAM regions reported by the device query
  vram1_region = true;
  CHECK(gpuinfo_intel_xe_has_device_memory(&gpu) == 1);
  CHECK(gpu.xe_vram_region_count == 2);
  init_gpu();
  const struct gpuinfo_dynamic_info *info = &gpu.base.dynamic_info;

  // Single-tile default is unchanged
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(gpu.xe_vram_region_count == 1);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, total_memory) && info->total_memory == MiB(8192));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, used_memory) && info->used_memory == MiB(2048));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, free_memory) && info->free_memory == MiB(6144));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, mem_util_rate) && info->mem_util_rate == 25);

  // Two tiles sum capacity and usage from both VRAM regions
  vram1_region = true;
  vram1_total = MiB(4096);
  vram1_used = MiB(1024);
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(gpu.xe_vram_region_count == 2);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, total_memory) && info->total_memory == MiB(12288));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, used_memory) && info->used_memory == MiB(3072));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, free_memory) && info->free_memory == MiB(9216));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, mem_util_rate) && info->mem_util_rate == 25);

  // A single tile reporting nonzero usage is enough to report the summed usage
  vram_used = 0;
  vram1_total = MiB(8192);
  vram1_used = MiB(2048);
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, total_memory) && info->total_memory == MiB(16384));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, used_memory) && info->used_memory == MiB(2048));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, free_memory) && info->free_memory == MiB(14336));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, mem_util_rate) && info->mem_util_rate == 12);

  // Kernels before the CAP_PERFMON check was dropped report zero used on every
  // tile: only total memory is valid
  vram_used = 0;
  vram1_used = 0;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, total_memory) && info->total_memory == MiB(16384));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, used_memory));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, free_memory));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, mem_util_rate));

  // More used than total is clamped for free memory and utilization
  vram_used = MiB(8192);
  vram1_used = MiB(16384);
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, used_memory) && info->used_memory == MiB(24576));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, free_memory) && info->free_memory == 0);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, mem_util_rate) && info->mem_util_rate == 100);

  // Capacities that overflow the sum saturate instead of wrapping
  vram_total = ULLONG_MAX - MiB(1);
  vram_used = MiB(1);
  vram1_total = MiB(8192);
  vram1_used = 0;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, total_memory) && info->total_memory == ULLONG_MAX);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, used_memory) && info->used_memory == MiB(1));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, free_memory) && info->free_memory == ULLONG_MAX - MiB(1));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, mem_util_rate) && info->mem_util_rate == 0);

  // Usage that overflows the sum saturates and clamps
  vram_total = ULLONG_MAX - MiB(1);
  vram_used = ULLONG_MAX - MiB(1);
  vram1_total = 0;
  vram1_used = MiB(2);
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, used_memory) && info->used_memory == ULLONG_MAX);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, free_memory) && info->free_memory == 0);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, mem_util_rate) && info->mem_util_rate == 100);

  // Zero capacity with nonzero usage clamps utilization to 100 without dividing by zero
  vram1_region = false;
  vram_total = 0;
  vram_used = MiB(1);
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, total_memory) && info->total_memory == 0);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, used_memory) && info->used_memory == MiB(1));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, free_memory) && info->free_memory == 0);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(info, mem_util_rate) && info->mem_util_rate == 100);

  // A failed device query keeps the last known region count
  vram1_region = true;
  vram_total = MiB(8192);
  vram_used = MiB(2048);
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(gpu.xe_vram_region_count == 2);
  mem_regions_query_fails = true;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(gpu.xe_vram_region_count == 2);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, total_memory));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, used_memory));

  // Discovery failure leaves the region count unknown
  init_gpu();
  mem_regions_query_fails = true;
  CHECK(gpuinfo_intel_xe_has_device_memory(&gpu) < 0);
  CHECK(gpu.xe_vram_region_count == 0);

  // Without any VRAM region, memory stays unknown
  init_gpu();
  vram_region = false;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  info = &gpu.base.dynamic_info;
  CHECK(gpu.xe_vram_region_count == 0);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, total_memory));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, used_memory));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, free_memory));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(info, mem_util_rate));
  return true;
}

static bool parse_xe_memory(unsigned client_id, const char *lines, struct gpu_process *process) {
  FILE *file = tmpfile();
  CHECK(file);
  fprintf(file, "drm-pdev:\t%s\ndrm-client-id:\t%u\n%s", gpu.base.pdev, client_id, lines);
  rewind(file);
  memset(process, 0, sizeof(*process));
  process->pid = 100;
  bool ok = parse_drm_fdinfo_intel_xe(&gpu.base, file, process);
  fclose(file);
  CHECK(ok);
  return true;
}

static bool xe_multitile_fdinfo(void) {
  init_gpu();
  struct gpu_process process;

  // Without a device query, any VRAM tile index is accepted
  CHECK(parse_xe_memory(1,
                        "drm-resident-vram0:\t2048 KiB\n"
                        "drm-resident-vram1:\t4096 KiB\n"
                        "drm-shared-vram0:\t1024 KiB\n"
                        "drm-shared-vram1:\t2048 KiB\n",
                        &process));
  CHECK(GPUINFO_PROCESS_FIELD_VALID(&process, gpu_memory_usage) && process.gpu_memory_usage == MiB(6));
  CHECK(GPUINFO_PROCESS_FIELD_VALID(&process, gpu_memory_shared) && process.gpu_memory_shared == MiB(3));

  // Unknown count still rejects malformed and overflowing suffixes
  CHECK(parse_xe_memory(8,
                        "drm-resident-vram:\t1024 KiB\n"
                        "drm-resident-vram1x:\t1024 KiB\n"
                        "drm-resident-vram-1:\t1024 KiB\n"
                        "drm-resident-vram999999999999999999999999999999:\t1024 KiB\n"
                        "drm-shared-vram1x:\t1024 KiB\n",
                        &process));
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(&process, gpu_memory_usage));
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(&process, gpu_memory_shared));

  // A client using both tiles sums the resident and shared VRAM of each tile
  vram1_region = true;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(gpu.xe_vram_region_count == 2);
  CHECK(parse_xe_memory(2,
                        "drm-resident-vram0:\t2048 KiB\n"
                        "drm-resident-vram1:\t4096 KiB\n"
                        "drm-shared-vram0:\t1024 KiB\n"
                        "drm-shared-vram1:\t2048 KiB\n",
                        &process));
  CHECK(GPUINFO_PROCESS_FIELD_VALID(&process, gpu_memory_usage) && process.gpu_memory_usage == MiB(6));
  CHECK(GPUINFO_PROCESS_FIELD_VALID(&process, gpu_memory_shared) && process.gpu_memory_shared == MiB(3));

  // Keys for a region the device does not report, and malformed keys, are ignored
  CHECK(parse_xe_memory(3,
                        "drm-resident-vram0:\t2048 KiB\n"
                        "drm-resident-vram1:\t1024 KiB\n"
                        "drm-resident-vram2:\t8192 KiB\n"
                        "drm-shared-vram2:\t8192 KiB\n"
                        "drm-resident-vram:\t1024 KiB\n"
                        "drm-resident-vram1x:\t1024 KiB\n",
                        &process));
  CHECK(GPUINFO_PROCESS_FIELD_VALID(&process, gpu_memory_usage) && process.gpu_memory_usage == MiB(3));
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(&process, gpu_memory_shared));

  // A single-tile device ignores the vram1 keys
  vram1_region = false;
  gpuinfo_intel_refresh_dynamic_info(&gpu.base);
  CHECK(gpu.xe_vram_region_count == 1);
  CHECK(parse_xe_memory(4,
                        "drm-resident-vram0:\t2048 KiB\n"
                        "drm-resident-vram1:\t4096 KiB\n"
                        "drm-shared-vram0:\t1024 KiB\n"
                        "drm-shared-vram1:\t2048 KiB\n",
                        &process));
  CHECK(GPUINFO_PROCESS_FIELD_VALID(&process, gpu_memory_usage) && process.gpu_memory_usage == MiB(2));
  CHECK(GPUINFO_PROCESS_FIELD_VALID(&process, gpu_memory_shared) && process.gpu_memory_shared == MiB(1));

  // Discrete devices ignore the system and gtt regions
  CHECK(parse_xe_memory(5,
                        "drm-resident-system:\t1024 KiB\n"
                        "drm-resident-gtt:\t2048 KiB\n"
                        "drm-shared-system:\t512 KiB\n"
                        "drm-shared-gtt:\t256 KiB\n",
                        &process));
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(&process, gpu_memory_usage));
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(&process, gpu_memory_shared));

  // Integrated devices keep using the system and gtt regions
  gpu.base.static_info.memory_shared_with_host = true;
  CHECK(parse_xe_memory(6,
                        "drm-resident-system:\t1024 KiB\n"
                        "drm-resident-gtt:\t2048 KiB\n"
                        "drm-shared-system:\t512 KiB\n"
                        "drm-shared-gtt:\t256 KiB\n",
                        &process));
  CHECK(GPUINFO_PROCESS_FIELD_VALID(&process, gpu_memory_usage) && process.gpu_memory_usage == MiB(3));
  CHECK(GPUINFO_PROCESS_FIELD_VALID(&process, gpu_memory_shared) && process.gpu_memory_shared == (UINT64_C(768) << 10));

  // Integrated devices ignore the VRAM regions
  CHECK(parse_xe_memory(7,
                        "drm-resident-vram0:\t2048 KiB\n"
                        "drm-resident-vram1:\t4096 KiB\n"
                        "drm-shared-vram0:\t1024 KiB\n"
                        "drm-shared-vram1:\t2048 KiB\n",
                        &process));
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(&process, gpu_memory_usage));
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(&process, gpu_memory_shared));
  return true;
}

int main(int argc, char **argv) {
  static const struct {
    const char *name;
    bool (*run)(void);
  } cases[] = {{"suspending", suspending},
               {"fdinfo_types", fdinfo_types},
               {"hwmon_fan_channels", hwmon_fan_channels},
               {"hwmon_fan_speed", hwmon_fan_speed},
               {"xe_mem_max_freq", xe_mem_max_freq},
               {"hwmon_power_cap_max", hwmon_power_cap_max},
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
               {"grace_process_values_resuming", grace_process_values_resuming},
               {"energy_long_pause", energy_long_pause},
               {"energy_zero", energy_zero},
               {"energy_channel_change", energy_channel_change},
               {"display_active", display_active},
               {"busy_hold", busy_hold},
               {"sriov_discovery", sriov_discovery},
               {"sriov_vf_memory", sriov_vf_memory},
               {"sriov_vf_memory_from_processes", sriov_vf_memory_from_processes},
               {"sriov_function_load", sriov_function_load},
               {"sriov_vf_processes", sriov_vf_processes},
               {"xe_multitile_memory", xe_multitile_memory},
               {"xe_multitile_fdinfo", xe_multitile_fdinfo}};
  if (argc != 2)
    return EXIT_FAILURE;
  for (unsigned i = 0; i < sizeof(cases) / sizeof(*cases); ++i)
    if (!strcmp(argv[1], cases[i].name))
      return cases[i].run() ? EXIT_SUCCESS : EXIT_FAILURE;
  return EXIT_FAILURE;
}
