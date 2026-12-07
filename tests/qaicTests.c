/* SPDX-License-Identifier: GPL-3.0-or-later */

#include "nvtop/extract_processinfo_fdinfo.h"
#include "nvtop/qmonitor.h"
#include <fcntl.h>
#include <stdarg.h>
#include <sys/ioctl.h>

static int qaic_test_ioctl(int fd, unsigned long request, ...);
static struct nvtop_qmonitor *qaic_test_monitor_create(const char *pci_address);
static void qaic_test_monitor_read(struct nvtop_qmonitor *monitor, struct nvtop_qmonitor_sample *sample);
static void qaic_test_monitor_destroy(struct nvtop_qmonitor *monitor);
static int qaic_test_open(const char *path, int flags);
static bool qaic_test_register(processinfo_fdinfo_callback callback, struct gpu_info *info, const char *path);
static void qaic_test_drop(const struct gpu_info *info);
#define NVTOP_HAVE_QMONITOR
#define nvtop_qmonitor_create qaic_test_monitor_create
#define nvtop_qmonitor_read qaic_test_monitor_read
#define nvtop_qmonitor_destroy qaic_test_monitor_destroy
#define ioctl qaic_test_ioctl
#define open qaic_test_open
#define processinfo_register_fdinfo_callback qaic_test_register
#define processinfo_drop_callback qaic_test_drop
#include "../src/extract_npuinfo_qaic.c"
#undef processinfo_drop_callback
#undef processinfo_register_fdinfo_callback
#undef open
#undef ioctl
#undef nvtop_qmonitor_create
#undef nvtop_qmonitor_read
#undef nvtop_qmonitor_destroy
#include "nvtop/extract_gpuinfo.h"

#include <ftw.h>
#include <sys/stat.h>

#ifdef __has_include
#if __has_include(<drm/qaic_accel.h>)
#include <drm/qaic_accel.h>
_Static_assert(sizeof(struct nvtop_qaic_manage_msg) == sizeof(struct qaic_manage_msg), "QAIC manage ABI size");
_Static_assert(NVTOP_IOCTL_QAIC_MANAGE == DRM_IOCTL_QAIC_MANAGE, "QAIC ioctl ABI");
#endif
#endif

#define CHECK(condition)                                                                                               \
  do {                                                                                                                 \
    if (!(condition)) {                                                                                                \
      fprintf(stderr, "%s:%d: %s\n", __FILE__, __LINE__, #condition);                                                  \
      return false;                                                                                                    \
    }                                                                                                                  \
  } while (0)

static unsigned char response[QAIC_STATUS_SIZE];
static int query_error;
static bool request_valid;
static unsigned response_count = 1;
static struct nvtop_qmonitor_sample monitor_sample;
static unsigned monitor_creates, monitor_destroys, callback_registers, callback_drops;
static int node_open_error;

static int qaic_test_open(const char *path, int flags) {
  if (node_open_error) {
    errno = node_open_error;
    return -1;
  }
  return open(path, flags);
}

static bool qaic_test_register(processinfo_fdinfo_callback callback, struct gpu_info *info, const char *path) {
  ++callback_registers;
  return processinfo_register_fdinfo_callback(callback, info, path);
}

static void qaic_test_drop(const struct gpu_info *info) {
  ++callback_drops;
  processinfo_drop_callback(info);
}

static struct nvtop_qmonitor *qaic_test_monitor_create(const char *pci_address) {
  (void)pci_address;
  ++monitor_creates;
  return (struct nvtop_qmonitor *)&monitor_sample;
}

static void qaic_test_monitor_read(struct nvtop_qmonitor *monitor, struct nvtop_qmonitor_sample *sample) {
  *sample = monitor ? monitor_sample : (struct nvtop_qmonitor_sample){0};
}

static void qaic_test_monitor_destroy(struct nvtop_qmonitor *monitor) {
  if (monitor)
    ++monitor_destroys;
}

static void put_le32(unsigned offset, uint32_t value) {
  value = htole32(value);
  memcpy(response + offset, &value, sizeof(value));
}

/* A byte-level firmware fixture, including fields that must not become busy
 * time or PCIe traffic. There are 14 allocated NSPs and nonzero peak compute. */
static void status_fixture(void) {
  memset(response, 0, sizeof(response));
  struct nvtop_qaic_trans_header header = {.type = 3, .len = sizeof(response)};
  memcpy(response, &header, sizeof(header));
  put_le32(8, 14);
  response[16] = 12;
  put_le32(176, 32768 * 1024);
  put_le32(180, 24576 * 1024);
  response[190] = 16;
  response[191] = 2;
  put_le32(216, 1000000000);
  put_le32(220, 800000000);
  put_le32(224, 600000000);
  put_le32(228, 500000000);
  put_le32(232, 200000000);
  put_le32(240, 12345678);
  put_le32(248, 999999);
  query_error = 0;
  response_count = 1;
  request_valid = false;
}

static int qaic_test_ioctl(int fd, unsigned long request, ...) {
  va_list args;
  va_start(args, request);
  struct nvtop_qaic_manage_msg *msg = va_arg(args, struct nvtop_qaic_manage_msg *);
  va_end(args);
  const unsigned char *data = (const unsigned char *)(uintptr_t)msg->data;
  struct nvtop_qaic_trans_header header;
  memcpy(&header, data, sizeof(header));
  request_valid = fd >= 0 && request == NVTOP_IOCTL_QAIC_MANAGE && msg->count == 1 && msg->len == 24 &&
                  header.type == 1 && header.len == 24 && qaic_le32(data + 8) == 13;
  for (unsigned i = 12; i < 24; ++i)
    request_valid = request_valid && data[i] == 0;
  if (query_error) {
    errno = query_error;
    return -1;
  }
  memcpy((void *)(uintptr_t)msg->data, response, sizeof(response));
  msg->len = sizeof(response);
  msg->count = response_count;
  return 0;
}

static bool status_tests(void) {
  struct gpuinfo_dynamic_info dynamic = {0};
  status_fixture();
  CHECK(qaic_decode_status(response, sizeof(response), &dynamic));
  CHECK(dynamic.total_memory == (32768ULL << 20));
  CHECK(dynamic.used_memory == (8192ULL << 20));
  CHECK(dynamic.free_memory == (24576ULL << 20));
  CHECK(dynamic.mem_util_rate == 25);
  CHECK(dynamic.gpu_clock_speed == 1000 && dynamic.mem_clock_speed == 800);
  CHECK(dynamic.extra_clock_count == 3);
  CHECK(!strcmp(dynamic.extra_clocks[0].name, "COMPNOC") && dynamic.extra_clocks[0].speed == 600);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&dynamic, gpu_util_rate));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&dynamic, pcie_rx));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&dynamic, pcie_tx));

  /* Full allocation and fully free DDR are both legitimate readings. */
  put_le32(180, 0);
  CHECK(qaic_decode_status(response, sizeof(response), &dynamic));
  CHECK(dynamic.mem_util_rate == 100);
  put_le32(180, 32768 * 1024);
  CHECK(qaic_decode_status(response, sizeof(response), &dynamic));
  CHECK(dynamic.used_memory == 0 && dynamic.mem_util_rate == 0);

  memset(&dynamic, 0, sizeof(dynamic));
  put_le32(180, 32768 * 1024 + 1);
  CHECK(qaic_decode_status(response, sizeof(response), &dynamic));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&dynamic, used_memory));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&dynamic, total_memory));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&dynamic, gpu_clock_speed));

  /* DDR fields from an initialized card, compared against qaic-util's
   * 15663104 KB total and 15401547 KB free. */
  status_fixture();
  put_le32(176, 15663104);
  put_le32(180, 15401547);
  CHECK(qaic_decode_status(response, sizeof(response), &dynamic));
  CHECK(dynamic.total_memory == 16039018496ULL);
  CHECK(dynamic.free_memory == 15771184128ULL);
  CHECK(dynamic.used_memory == 267834368ULL);

  status_fixture();
  CHECK(!qaic_decode_status(response, 511, &dynamic));
  CHECK(!qaic_decode_status(response, QAIC_BUFFER_SIZE + 1, &dynamic));
  response[16] = 13;
  CHECK(!qaic_decode_status(response, sizeof(response), &dynamic));
  status_fixture();
  put_le32(12, 1);
  CHECK(!qaic_decode_status(response, sizeof(response), &dynamic));
  status_fixture();
  put_le32(8, 35);
  CHECK(!qaic_decode_status(response, sizeof(response), &dynamic));
  status_fixture();
  struct nvtop_qaic_trans_header header = {.type = 1, .len = sizeof(response)};
  memcpy(response, &header, sizeof(header));
  CHECK(!qaic_decode_status(response, sizeof(response), &dynamic));
  header.type = 2;
  memcpy(response, &header, sizeof(header));
  CHECK(qaic_decode_status(response, sizeof(response), &dynamic));
  header.len--;
  memcpy(response, &header, sizeof(header));
  CHECK(!qaic_decode_status(response, sizeof(response), &dynamic));
  return true;
}

static void write_file(const char *dir, const char *name, const char *contents) {
  char path[PATH_MAX];
  if (!qaic_path(path, sizeof(path), dir, name))
    abort();
  FILE *fp = fopen(path, "w");
  if (!fp || fputs(contents, fp) < 0 || fclose(fp))
    abort();
}

static bool query_tests(void) {
  struct gpu_info_qaic npu = {.fd = open("/dev/null", O_RDWR | O_CLOEXEC)};
  CHECK(npu.fd >= 0);
  snprintf(npu.sysfs_path, sizeof(npu.sysfs_path), "/nonexistent-nvtop-qaic-test");
  npu.base.vendor = &gpu_vendor_qaic;
  status_fixture();
  gpuinfo_qaic_refresh_dynamic_info(&npu.base);
  CHECK(request_valid && GPUINFO_DYNAMIC_FIELD_VALID(&npu.base.dynamic_info, used_memory));
  query_error = EACCES;
  gpuinfo_qaic_refresh_dynamic_info(&npu.base);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&npu.base.dynamic_info, used_memory));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&npu.base.dynamic_info, gpu_clock_speed));
  CHECK(npu.base.dynamic_info.extra_clock_count == 0);
  CHECK(npu.fd >= 0);
  status_fixture();
  response[16] = 255;
  gpuinfo_qaic_refresh_dynamic_info(&npu.base);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&npu.base.dynamic_info, total_memory));
  CHECK(npu.fd >= 0);
  status_fixture();
  response_count = 2;
  CHECK(!qaic_query_status(&npu));
  status_fixture();
  query_error = ENODEV;
  gpuinfo_qaic_refresh_dynamic_info(&npu.base);
  CHECK(npu.fd == -1);
  return true;
}

static bool monitor_bridge_tests(void) {
  struct gpu_info_qaic npu = {.fd = open("/dev/null", O_RDWR | O_CLOEXEC)};
  CHECK(npu.fd >= 0);
  snprintf(npu.sysfs_path, sizeof(npu.sysfs_path), "/nonexistent-nvtop-qaic-test");
  npu.base.vendor = &gpu_vendor_qaic;
  npu.monitor = (struct nvtop_qmonitor *)&monitor_sample;
  monitor_sample =
      (struct nvtop_qmonitor_sample){.hvx_percent = 25, .hmx_percent = 75, .hvx_valid = true, .hmx_valid = true};
  status_fixture();
  gpuinfo_qaic_refresh_dynamic_info(&npu.base);
  CHECK(npu.base.dynamic_info.hvx_util_rate == 25 && npu.base.dynamic_info.hmx_util_rate == 75);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&npu.base.dynamic_info, hvx_util_rate));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&npu.base.dynamic_info, hmx_util_rate));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&npu.base.dynamic_info, used_memory));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&npu.base.dynamic_info, gpu_util_rate));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&npu.base.dynamic_info, gpu_util_busiest_engine_rate));
  CHECK(npu.base.dynamic_info.gpu_util_rate == 50);
  CHECK(npu.base.gpu_util_rate_measured);
  // Round a half percentage point upward, regardless of which engine is busier.
  monitor_sample.hvx_percent = 76;
  monitor_sample.hmx_percent = 25;
  gpuinfo_qaic_refresh_dynamic_info(&npu.base);
  CHECK(npu.base.dynamic_info.gpu_util_rate == 51);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&npu.base.dynamic_info, gpu_util_busiest_engine_rate));
  // A missing engine cannot supply a complete average.
  monitor_sample.hmx_valid = false;
  gpuinfo_qaic_refresh_dynamic_info(&npu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&npu.base.dynamic_info, hvx_util_rate));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&npu.base.dynamic_info, gpu_util_rate));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&npu.base.dynamic_info, gpu_util_busiest_engine_rate));
  CHECK(!npu.base.gpu_util_rate_measured);
  // Losing QMonitor preserves firmware readings and clears stale utilization.
  monitor_sample = (struct nvtop_qmonitor_sample){0};
  gpuinfo_qaic_refresh_dynamic_info(&npu.base);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&npu.base.dynamic_info, hvx_util_rate));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&npu.base.dynamic_info, hmx_util_rate));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&npu.base.dynamic_info, gpu_util_rate));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&npu.base.dynamic_info, gpu_util_busiest_engine_rate));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&npu.base.dynamic_info, used_memory));
  // Independent QMonitor access still works when a direct query is denied.
  monitor_sample.hmx_valid = true;
  query_error = EACCES;
  gpuinfo_qaic_refresh_dynamic_info(&npu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&npu.base.dynamic_info, hmx_util_rate));
  CHECK(npu.base.dynamic_info.hmx_util_rate == 0);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&npu.base.dynamic_info, gpu_util_rate));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&npu.base.dynamic_info, gpu_util_busiest_engine_rate));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&npu.base.dynamic_info, used_memory));
  // Valid idle counters remain valid zeroes even without firmware access.
  monitor_sample.hvx_valid = true;
  gpuinfo_qaic_refresh_dynamic_info(&npu.base);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&npu.base.dynamic_info, gpu_util_rate));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&npu.base.dynamic_info, gpu_util_busiest_engine_rate));
  CHECK(npu.base.dynamic_info.gpu_util_rate == 0);
  CHECK(npu.base.gpu_util_rate_measured);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&npu.base.dynamic_info, used_memory));
  CHECK(close(npu.fd) == 0);
  monitor_sample = (struct nvtop_qmonitor_sample){0};
  npu.monitor = NULL;
  return true;
}

static bool hwmon_tests(const char *root) {
  struct gpu_info_qaic npu = {.fd = -1};
  snprintf(npu.sysfs_path, sizeof(npu.sysfs_path), "%s", root);
  char hwmon[PATH_MAX], sensor[PATH_MAX];
  CHECK(qaic_path(hwmon, sizeof(hwmon), root, "hwmon"));
  CHECK(mkdir(hwmon, 0700) == 0);
  CHECK(qaic_path(sensor, sizeof(sensor), hwmon, "hwmon5"));
  CHECK(mkdir(sensor, 0700) == 0);
  write_file(sensor, "temp2_input", "42000\n");
  write_file(sensor, "power1_input", "75000000\n");
  write_file(sensor, "power1_max", "150000000\n");
  qaic_refresh_hwmon(&npu);
  CHECK(npu.base.dynamic_info.gpu_temp == 42);
  CHECK(npu.base.dynamic_info.power_draw == 75000);
  CHECK(npu.base.dynamic_info.power_draw_max == 150000);
  write_file(sensor, "temp2_input", "-1000\n");
  write_file(sensor, "power1_input", "18446744073709551616\n");
  write_file(sensor, "power1_max", "0\n");
  RESET_ALL(npu.base.dynamic_info.valid);
  qaic_refresh_hwmon(&npu);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&npu.base.dynamic_info, gpu_temp));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&npu.base.dynamic_info, power_draw));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&npu.base.dynamic_info, power_draw_max));
  write_file(sensor, "temp2_input", "0\n");
  write_file(sensor, "power1_input", "0\n");
  qaic_refresh_hwmon(&npu);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&npu.base.dynamic_info, gpu_temp));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&npu.base.dynamic_info, power_draw));

  // Cloud AI 100 values: both channels agree, and power1 is used.
  write_file(sensor, "power1_input", "11000000\n");
  write_file(sensor, "power1_max", "75000000\n");
  write_file(sensor, "power2_input", "12000000\n");
  write_file(sensor, "power2_max", "76000000\n");
  RESET_ALL(npu.base.dynamic_info.valid);
  qaic_refresh_hwmon(&npu);
  CHECK(npu.base.dynamic_info.power_draw == 11000);
  CHECK(npu.base.dynamic_info.power_draw_max == 75000);

  // AI200 values: power1 reads 0 W of 2400 W, so power2 is used instead.
  write_file(sensor, "power1_input", "0\n");
  write_file(sensor, "power1_max", "2400000000\n");
  write_file(sensor, "power2_input", "23000000\n");
  write_file(sensor, "power2_max", "80000000\n");
  RESET_ALL(npu.base.dynamic_info.valid);
  qaic_refresh_hwmon(&npu);
  CHECK(npu.base.dynamic_info.power_draw == 23000);
  CHECK(npu.base.dynamic_info.power_draw_max == 80000);

  // Without a power1 channel, power2 is used.
  char file[PATH_MAX];
  CHECK(qaic_path(file, sizeof(file), sensor, "power1_input") && unlink(file) == 0);
  CHECK(qaic_path(file, sizeof(file), sensor, "power1_max") && unlink(file) == 0);
  RESET_ALL(npu.base.dynamic_info.valid);
  qaic_refresh_hwmon(&npu);
  CHECK(npu.base.dynamic_info.power_draw == 23000);
  CHECK(npu.base.dynamic_info.power_draw_max == 80000);
  return true;
}

static bool link_tests(const char *root) {
  write_file(root, "max_link_speed", "16.0 GT/s PCIe\n");
  write_file(root, "max_link_width", "8\n");
  nvtop_pcie_link link = {.speed = 32, .width = 16};
  qaic_limit_max_link(root, &link);
  CHECK(link.speed == 16 && link.width == 8);
  link = (nvtop_pcie_link){.speed = 8, .width = 4};
  qaic_limit_max_link(root, &link);
  CHECK(link.speed == 8 && link.width == 4);
  return true;
}

static bool node_tests(const char *root) {
  char pci[PATH_MAX], nodes[PATH_MAX], devices[PATH_MAX], path[PATH_MAX];
  CHECK(qaic_path(pci, sizeof(pci), root, "node-pci"));
  CHECK(qaic_path(nodes, sizeof(nodes), pci, "accel"));
  CHECK(qaic_path(devices, sizeof(devices), root, "node-devices"));
  CHECK(mkdir(pci, 0700) == 0 && mkdir(nodes, 0700) == 0 && mkdir(devices, 0700) == 0);
  write_file(nodes, "accel7", "");
  write_file(nodes, "accel8", "");
  CHECK(qaic_path(path, sizeof(path), devices, "accel7"));
  /* /dev/null supplies a real character device for the callback registration. */
  CHECK(symlink("/dev/null", path) == 0);
  CHECK(qaic_path(path, sizeof(path), devices, "accel8"));
  CHECK(symlink("/dev/zero", path) == 0);
  qaic_dev_root = devices;
  struct gpu_info_qaic npu = {.fd = -1};
  snprintf(npu.sysfs_path, sizeof(npu.sysfs_path), "%s", pci);
  CHECK(qaic_path(path, sizeof(path), pci, "driver"));
  CHECK(symlink("/sys/bus/pci/drivers/vfio-pci", path) == 0);
  qaic_open_node(&npu);
  CHECK(npu.fd == -1);
  CHECK(unlink(path) == 0);
  CHECK(symlink("/sys/bus/pci/drivers/qaic", path) == 0);
  unsigned registers = callback_registers, drops = callback_drops;
  unsigned creates = monitor_creates, destroys = monitor_destroys;
  node_open_error = EACCES;
  qaic_open_node(&npu);
  CHECK(npu.fd == -1 && npu.node_count == 2 && callback_registers == registers + 2);
  struct qaic_node *cached = npu.nodes;
  // A denied open keeps valid cached paths and registrations.
  qaic_open_node(&npu);
  CHECK(npu.nodes == cached && npu.fd == -1 && callback_registers == registers + 2);
  node_open_error = 0;
  qaic_open_node(&npu);
  CHECK(npu.fd >= 0);
  CHECK(fcntl(npu.fd, F_GETFD) & FD_CLOEXEC);
  /* Exercise the real /proc sweep on a character device whose fdinfo has no
   * DRM fields. Duplicating the descriptor must leave one row for this PID. */
  int duplicate = dup(npu.fd);
  CHECK(duplicate >= 0);
  LIST_HEAD(monitored_devices);
  npu.base.vendor = &gpu_vendor_qaic;
  list_add_tail(&npu.base.list, &monitored_devices);
  CHECK(gpuinfo_refresh_processes(&monitored_devices));
  unsigned own_entries = 0;
  for (unsigned i = 0; i < npu.base.processes_count; ++i) {
    struct gpu_process *process = &npu.base.processes[i];
    if (process->pid == getpid()) {
      ++own_entries;
      CHECK(process->type == gpu_process_compute);
      CHECK(GPUINFO_PROCESS_FIELD_VALID(process, cmdline));
      CHECK(!GPUINFO_PROCESS_FIELD_VALID(process, gpu_usage));
      CHECK(!GPUINFO_PROCESS_FIELD_VALID(process, gpu_memory_usage));
    }
  }
  CHECK(own_entries == 1);
  CHECK(close(duplicate) == 0);
  list_del(&npu.base.list);
  gpuinfo_clear_cache();
  free(npu.base.processes);
  // Enabling is idempotent; hiding releases the client, descriptor, and every
  // node registration. Showing it again creates exactly one new session.
  gpuinfo_set_device_monitored(&npu.base, true);
  CHECK(monitor_creates == creates + 1 && npu.monitor && npu.monitored);
  gpuinfo_set_device_monitored(&npu.base, true);
  CHECK(monitor_creates == creates + 1 && callback_registers == registers + 2);
  int old_fd = npu.fd;
  gpuinfo_set_device_monitored(&npu.base, false);
  CHECK(npu.fd == -1 && !npu.monitor && !npu.nodes && !npu.monitored);
  CHECK(callback_drops == drops + 2 && monitor_destroys == destroys + 1);
  CHECK(fcntl(old_fd, F_GETFD) == -1 && errno == EBADF);
  gpuinfo_set_device_monitored(&npu.base, true);
  CHECK(npu.fd >= 0 && npu.node_count == 2 && npu.monitor);
  CHECK(monitor_creates == creates + 2 && callback_registers == registers + 4);
  gpuinfo_set_device_monitored(&npu.base, false);
  CHECK(callback_drops == drops + 4 && monitor_destroys == destroys + 2);
  CHECK(qaic_accel_name("accel7") && !qaic_accel_name("accel") && !qaic_accel_name("accel7bad"));
  qaic_dev_root = "/dev/accel";
  return true;
}

static bool node_rebind_tests(const char *root, bool reused_path) {
  char pci[PATH_MAX], nodes[PATH_MAX], devices[PATH_MAX], path[PATH_MAX];
  CHECK(qaic_path(pci, sizeof(pci), root, reused_path ? "reused-pci" : "rebind-pci"));
  CHECK(qaic_path(nodes, sizeof(nodes), pci, "accel"));
  CHECK(qaic_path(devices, sizeof(devices), root, reused_path ? "reused-devices" : "rebind-devices"));
  CHECK(mkdir(pci, 0700) == 0 && mkdir(nodes, 0700) == 0 && mkdir(devices, 0700) == 0);
  CHECK(qaic_path(path, sizeof(path), pci, "driver"));
  CHECK(symlink("/sys/bus/pci/drivers/qaic", path) == 0);
  write_file(nodes, "accel7", "");
  CHECK(qaic_path(path, sizeof(path), devices, "accel7"));
  CHECK(symlink("/dev/null", path) == 0);
  qaic_dev_root = devices;
  struct gpu_info_qaic npu = {.fd = -1};
  npu.base.vendor = &gpu_vendor_qaic;
  snprintf(npu.sysfs_path, sizeof(npu.sysfs_path), "%s", pci);
  unsigned registers = callback_registers, drops = callback_drops;
  node_open_error = EACCES;
  qaic_open_node(&npu);
  CHECK(npu.fd == -1 && npu.node_count == 1 && callback_registers == registers + 1);
  CHECK(qaic_path(path, sizeof(path), nodes, "accel7"));
  CHECK(unlink(path) == 0);
  CHECK(qaic_path(path, sizeof(path), devices, "accel7"));
  if (!reused_path)
    CHECK(unlink(path) == 0);
  write_file(nodes, "accel8", "");
  CHECK(qaic_path(path, sizeof(path), devices, "accel8"));
  CHECK(symlink("/dev/zero", path) == 0);
  node_open_error = 0;
  qaic_open_node(&npu);
  CHECK(callback_drops == drops + 1);
  CHECK(npu.fd >= 0 && npu.node_count == 1 && !strcmp(npu.nodes[0].path, path));
  CHECK(callback_registers == registers + 2);
  struct stat opened, expected;
  CHECK(stat("/dev/zero", &expected) == 0 && fstat(npu.fd, &opened) == 0 && opened.st_rdev == expected.st_rdev);
  gpuinfo_qaic_set_monitored(&npu.base, false);
  CHECK(callback_drops == drops + 2);
  qaic_dev_root = "/dev/accel";
  return true;
}

static bool fdinfo_tests(void) {
  char contents[] = "drm-driver:\tqaic\ndrm-total-memory:\t128 MiB\ndrm-resident-memory:\t64 MiB\n";
  FILE *fp = fmemopen(contents, sizeof(contents) - 1, "r");
  CHECK(fp);
  struct gpu_process process = {0};
  CHECK(qaic_parse_fdinfo(NULL, fp, &process));
  fclose(fp);
  CHECK(process.type == gpu_process_compute);
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(&process, gpu_memory_usage));
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(&process, gpu_usage));
  char plain[] = "pos:\t0\nflags:\t02100002\nmnt_id:\t20\nino:\t7\n";
  fp = fmemopen(plain, sizeof(plain) - 1, "r");
  CHECK(fp);
  memset(&process, 0, sizeof(process));
  CHECK(qaic_parse_fdinfo(NULL, fp, &process));
  fclose(fp);
  CHECK(process.type == gpu_process_compute);
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(&process, gpu_usage));
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(&process, gpu_memory_usage));
  char other[] = "drm-driver:\tamdxdna\n";
  fp = fmemopen(other, sizeof(other) - 1, "r");
  CHECK(fp);
  CHECK(!qaic_parse_fdinfo(NULL, fp, &process));
  fclose(fp);
  return true;
}

static bool discovery_tests(const char *root) {
  // Every ID bound by the upstream driver is listed; other Qualcomm IDs and
  // other vendors' devices are not.
  static const struct {
    const char *address, *vendor, *device, *name;
  } pci[] = {
      {"0000:a1:00.0", "0x17cb\n", "0xa100\n", "Qualcomm Cloud AI 100"},
      {"0000:a2:00.0", "0x17cb\n", "0xa080\n", "Qualcomm Cloud AI 80"},
      {"0000:a3:00.0", "0x17cb\n", "0xa120\n", NULL},
      {"0000:a4:00.0", "0x10de\n", "0xa100\n", NULL},
      {"0000:a5:00.0", "0x17cb\n", "0xa110\n", "Qualcomm AI200"},
      {"0000:a6:00.0", "0x17cb\n", "0xa111\n", "Qualcomm AI200 VF"},
  };
  const char *ids[4], *names[4];
  unsigned expected = 0;
  for (unsigned i = 0; i < sizeof(pci) / sizeof(*pci); ++i) {
    char path[PATH_MAX];
    CHECK(qaic_path(path, sizeof(path), root, pci[i].address));
    CHECK(mkdir(path, 0700) == 0);
    write_file(path, "vendor", pci[i].vendor);
    write_file(path, "device", pci[i].device);
    if (pci[i].name) {
      ids[expected] = pci[i].address;
      names[expected++] = pci[i].name;
    }
  }
  qaic_pci_root = root;
  qaic_dev_root = "/nonexistent-nvtop-qaic-test";
  LIST_HEAD(devices);
  unsigned count;
  unsigned creates = monitor_creates;
  CHECK(gpuinfo_qaic_get_device_handles(&devices, &count));
  CHECK(count == expected);
  CHECK(monitor_creates == creates);
  struct gpu_info *info;
  unsigned seen = 0;
  list_for_each_entry(info, &devices, list) {
    CHECK(!strcmp(info->pdev, ids[seen]));
    gpuinfo_qaic_populate_static_info(info);
    CHECK(!strcmp(info->static_info.device_name, names[seen++]));
    CHECK(!info->static_info.memory_shared_with_host);
    CHECK(info->static_info.auxiliary_utilization == gpuinfo_auxiliary_utilization_hvx_hmx);
    gpuinfo_qaic_refresh_dynamic_info(info);
    CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&info->dynamic_info, total_memory));
    CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&info->dynamic_info, gpu_util_rate));
    gpuinfo_qaic_refresh_processes(info);
    CHECK(!info->processes_query_succeeded);
  }
  CHECK(gpuinfo_fix_dynamic_info_from_process_info(&devices));
  list_for_each_entry(info, &devices, list) {
    CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&info->dynamic_info, gpu_util_rate));
    CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&info->dynamic_info, used_memory));
  }
  gpuinfo_qaic_shutdown();
  CHECK(monitor_creates == creates); // Passive discovery never starts a worker.
  INIT_LIST_HEAD(&devices);
  CHECK(gpuinfo_qaic_get_device_handles(&devices, &count) && count == expected);
  gpuinfo_qaic_shutdown();
  CHECK(list_empty(&qaic_allocations));
  return true;
}

static int clean_entry(const char *path, const struct stat *statbuf, int type, struct FTW *ftwbuf) {
  (void)statbuf;
  (void)type;
  (void)ftwbuf;
  return remove(path);
}

int main(void) {
  char root[] = "/tmp/nvtop-qaic-tests-XXXXXX";
  if (!mkdtemp(root))
    return EXIT_FAILURE;
  bool ok = status_tests() && query_tests() && monitor_bridge_tests() && fdinfo_tests() && hwmon_tests(root) &&
            link_tests(root) && node_tests(root) && node_rebind_tests(root, false) && node_rebind_tests(root, true) &&
            discovery_tests(root);
  nftw(root, clean_entry, 16, FTW_DEPTH | FTW_PHYS);
  return ok ? EXIT_SUCCESS : EXIT_FAILURE;
}
