/* SPDX-License-Identifier: GPL-3.0-or-later */

/* Qualcomm Cloud AI accelerators bound to the Linux qaic driver, separate
 * from the Hexagon backend. Cloud AI 100 and AI200 have been tested; the other
 * IDs are those the upstream driver binds. A status reply in another layout
 * is rejected by the decoder and leaves memory and clocks unavailable.
 *
 * The Linux QAIC manage ioctl passes a little endian firmware status query.
 * Only the version 12 layout published in Qualcomm's BSD-3-Clause-Clear runtime is decoded:
 * lib/runtime-platform/inc/{QNncProtocol.h,QAicHostApiInfo.h} in
 * quic/software-kit-for-qualcomm-cloud-ai-100. No runtime SDK is needed.
 * NSP allocations and peakCompute describe resources, not compute busy time.
 * GEM fdinfo memory describes host DMA buffers, not the card's DDR allocations.
 * Neither is used as utilization or device memory here.
 */

#include "nvtop/device_discovery.h"
#include "nvtop/extract_gpuinfo_common.h"
#include "nvtop/extract_processinfo_fdinfo.h"
#include "nvtop/generic_netlink.h"
#include "nvtop/time.h"
#ifdef NVTOP_HAVE_QMONITOR
#include "nvtop/qmonitor.h"
#endif

#include <ctype.h>
#include <dirent.h>
#include <endian.h>
#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <unistd.h>

/* The two fixed Linux uAPI structures needed for DRM_IOCTL_QAIC_MANAGE
 * (include/uapi/drm/qaic_accel.h). Keep the monitor independent of libdrm
 * header versions, including releases predating the accel subsystem. */
struct nvtop_qaic_manage_msg {
  uint32_t len;
  uint32_t count;
  uint64_t data;
};

struct nvtop_qaic_trans_header {
  uint32_t type;
  uint32_t len;
};

#define NVTOP_IOCTL_QAIC_MANAGE _IOWR('d', 0x40, struct nvtop_qaic_manage_msg)
#define QAIC_BUFFER_SIZE 4096
#define QAIC_STATUS_REQUEST 13
#define QAIC_STATUS_RESPONSE 14
#define QAIC_STATUS_FORMAT 12
#define QAIC_STATUS_SIZE 512
/* Byte offsets from the beginning of the passthrough transaction. */
#define QAIC_RESOURCE_OFFSET 176
#define QAIC_PERFORMANCE_OFFSET 216

/* DRM RAS generic-netlink interface (include/uapi/drm/drm_ras.h). These
 * constants are transcribed so nvtop builds against older kernel headers. */
#define NVTOP_DRM_RAS_FAMILY_NAME "drm-ras"
#define NVTOP_DRM_RAS_FAMILY_VERSION 1
#define NVTOP_DRM_RAS_CMD_LIST_NODES 1
#define NVTOP_DRM_RAS_CMD_TELEMETRY_GET 7
#define NVTOP_DRM_RAS_NODE_TYPE_TELEMETRY 2
#define NVTOP_DRM_RAS_A_NODE_ID 1
#define NVTOP_DRM_RAS_A_NODE_DEVICE_NAME 2
#define NVTOP_DRM_RAS_A_NODE_NAME 3
#define NVTOP_DRM_RAS_A_NODE_TYPE 4
#define NVTOP_DRM_RAS_A_TELEMETRY_NODE_ID 1
#define NVTOP_DRM_RAS_A_TELEMETRY_FIELD 2
#define NVTOP_DRM_RAS_A_TELEMETRY_VALUE 4
#define NVTOP_DRM_RAS_A_TELEMETRY_STATUS 5

/* QAIC telemetry field IDs (include/uapi/drm/qaic_accel.h). */
#define NVTOP_QAIC_DEVINFO_THERMAL_SOC_MAX_TEMP 1
#define NVTOP_QAIC_DEVINFO_THERMAL_DDR_TEMP 4
#define NVTOP_QAIC_DEVINFO_BOARD_POWER 8
#define NVTOP_QAIC_DEVINFO_POWER_MAX 10
#define NVTOP_QAIC_DEVINFO_SOC_TDP 25
#define NVTOP_QAIC_DEVINFO_SOC_POWER 26
#define NVTOP_QAIC_TELEMETRY_NODE_NAME "qaic_telemetry"

// Wait after a failure that may clear on its own, doubled up to the maximum.
#define NVTOP_QAIC_TELEMETRY_RETRY_MIN_MS 2000
#define NVTOP_QAIC_TELEMETRY_RETRY_MAX_MS 60000

struct qaic_node {
  char path[PATH_MAX];
  bool registered;
};

struct gpu_info_qaic {
  struct gpu_info base;
  struct list_head allocation;
  const char *name;
  nvtop_device *pci_device;
  char sysfs_path[PATH_MAX];
  int fd;
  struct qaic_node *nodes;
  unsigned node_count;
  bool monitored;
  uint32_t ras_node_id;
  bool ras_node_valid;
  bool telemetry_off;          // Access denied: stop asking for this device
  uint64_t telemetry_retry_ns; // No telemetry request before this time, 0 if none
  unsigned telemetry_backoff_ms;
#ifdef NVTOP_HAVE_QMONITOR
  struct nvtop_qmonitor *monitor;
#endif
};

static LIST_HEAD(qaic_allocations);

/* PCI device IDs from drivers/accel/qaic/qaic_drv.c; names from the kernel's
 * accel/qaic documentation and Qualcomm's AI200 announcement. */
static const struct {
  unsigned device;
  const char *name;
} qaic_devices[] = {
    {0xa080, "Qualcomm Cloud AI 80"},
    {0xa100, "Qualcomm Cloud AI 100"},
    {0xa110, "Qualcomm AI200"},
    {0xa111, "Qualcomm AI200 VF"},
};

static const char *qaic_device_name(unsigned long long device) {
  for (size_t i = 0; i < sizeof(qaic_devices) / sizeof(*qaic_devices); ++i)
    if (qaic_devices[i].device == device)
      return qaic_devices[i].name;
  return NULL;
}
static const char *qaic_pci_root = "/sys/bus/pci/devices";
static const char *qaic_dev_root = "/dev/accel";
extern struct gpu_vendor gpu_vendor_qaic;

static bool qaic_path(char *path, size_t size, const char *dir, const char *file) {
  int len = snprintf(path, size, "%s/%s", dir, file);
  return len >= 0 && (size_t)len < size;
}

static bool qaic_read_unsigned(const char *dir, const char *file, unsigned base, unsigned long long *value) {
  char path[PATH_MAX], buf[64];
  if (!qaic_path(path, sizeof(path), dir, file))
    return false;
  FILE *fp = fopen(path, "r");
  if (!fp)
    return false;
  bool ok = fgets(buf, sizeof(buf), fp) != NULL;
  fclose(fp);
  if (!ok || !isdigit((unsigned char)buf[0]))
    return false;
  char *end;
  errno = 0;
  unsigned long long number = strtoull(buf, &end, base);
  if (errno || end == buf)
    return false;
  while (isspace((unsigned char)*end))
    ++end;
  if (*end)
    return false;
  *value = number;
  return true;
}

static uint32_t qaic_le32(const unsigned char *data) {
  uint32_t value;
  memcpy(&value, data, sizeof(value));
  return le32toh(value);
}

static bool qaic_decode_status(const unsigned char *data, size_t size, struct gpuinfo_dynamic_info *dynamic) {
  if (size < QAIC_STATUS_SIZE || size > QAIC_BUFFER_SIZE)
    return false;
  struct nvtop_qaic_trans_header header;
  memcpy(&header, data, sizeof(header));
  /* Upstream returns FROM_DEV (3); some platform drivers return TO_USR (2).
   * The transaction header is native endian; only its payload is little endian. */
  if ((header.type != 3 && header.type != 2) || header.len != size || qaic_le32(data + 8) != QAIC_STATUS_RESPONSE ||
      qaic_le32(data + 12) != 0 || data[16] != QAIC_STATUS_FORMAT)
    return false;

  /* Firmware reports DDR in KiB, matching qaic-util's KB values. The
   * published format-12 header's MB comments do not match live replies. */
  uint64_t total = (uint64_t)qaic_le32(data + QAIC_RESOURCE_OFFSET) << 10;
  uint64_t free = (uint64_t)qaic_le32(data + QAIC_RESOURCE_OFFSET + 4) << 10;
  if (total && free <= total) {
    SET_GPUINFO_DYNAMIC(dynamic, total_memory, total);
    SET_GPUINFO_DYNAMIC(dynamic, free_memory, free);
    SET_GPUINFO_DYNAMIC(dynamic, used_memory, total - free);
    SET_GPUINFO_DYNAMIC(dynamic, mem_util_rate, (total - free) * 100 / total);
  }
  unsigned nsp_hz = qaic_le32(data + QAIC_PERFORMANCE_OFFSET);
  unsigned ddr_hz = qaic_le32(data + QAIC_PERFORMANCE_OFFSET + 4);
  if (nsp_hz)
    SET_GPUINFO_DYNAMIC(dynamic, gpu_clock_speed, nsp_hz / 1000000);
  if (ddr_hz)
    SET_GPUINFO_DYNAMIC(dynamic, mem_clock_speed, ddr_hz / 1000000);
  dynamic->extra_clock_count = 0;
  static const char *const names[] = {"COMPNOC", "MEMNOC", "SYSNOC"};
  for (unsigned i = 0; i < 3; ++i) {
    unsigned hz = qaic_le32(data + QAIC_PERFORMANCE_OFFSET + 8 + i * 4);
    if (hz)
      gpuinfo_add_extra_clock(dynamic, names[i], hz / 1000000, true);
  }
  /* dramBw is device DRAM traffic. The PCIe RX/TX fields would mislabel it. */
  return true;
}

static bool qaic_query_status(struct gpu_info_qaic *npu) {
  if (npu->fd < 0)
    return false;
  unsigned char data[QAIC_BUFFER_SIZE] = {0};
  struct nvtop_qaic_trans_header header = {.type = 1, .len = 24};
  memcpy(data, &header, sizeof(header));
  uint32_t command = htole32(QAIC_STATUS_REQUEST);
  memcpy(data + sizeof(header), &command, sizeof(command));
  struct nvtop_qaic_manage_msg msg = {.len = header.len, .count = 1, .data = (uintptr_t)data};
  errno = 0;
  if (ioctl(npu->fd, NVTOP_IOCTL_QAIC_MANAGE, &msg) < 0)
    return false;
  return msg.count == 1 && qaic_decode_status(data, msg.len, &npu->base.dynamic_info);
}

/* One Generic Netlink socket serves every QAIC device. Each refresh looks the
 * device's telemetry node up again: drm-ras reuses freed node IDs, so after a
 * rebind a remembered ID could name the node of another card. */
static struct nvtop_genl_client qaic_genl = {.fd = -1};
// The kernel has no drm-ras family (before Linux 7.5): never ask again.
static bool qaic_genl_missing;

static bool qaic_genl_ready(void) {
  if (qaic_genl.fd >= 0)
    return true;
  if (qaic_genl_missing)
    return false;
  nvtop_genl_client_init(&qaic_genl, NVTOP_GENL_DEFAULT_TIMEOUT_MS);
  if (nvtop_genl_open(&qaic_genl, NVTOP_DRM_RAS_FAMILY_NAME))
    return true;
  if (errno == ENOENT)
    qaic_genl_missing = true;
  return false;
}

static void qaic_genl_shutdown(void) {
  nvtop_genl_close(&qaic_genl);
  qaic_genl_missing = false;
}

static uint64_t qaic_now_ns(void) {
  nvtop_time now;
  nvtop_get_current_time(&now);
  return nvtop_time_u64(now);
}

static void qaic_telemetry_reset(struct gpu_info_qaic *npu) {
  npu->ras_node_id = 0;
  npu->ras_node_valid = false;
  npu->telemetry_off = false;
  npu->telemetry_retry_ns = 0;
  npu->telemetry_backoff_ms = 0;
}

// A failure that may clear on its own (firmware busy or restarting, telemetry
// channel not up yet): wait before asking again, longer each time.
static void qaic_telemetry_retry_later(struct gpu_info_qaic *npu) {
  if (!npu->telemetry_backoff_ms)
    npu->telemetry_backoff_ms = NVTOP_QAIC_TELEMETRY_RETRY_MIN_MS;
  else if (npu->telemetry_backoff_ms < NVTOP_QAIC_TELEMETRY_RETRY_MAX_MS / 2)
    npu->telemetry_backoff_ms *= 2;
  else
    npu->telemetry_backoff_ms = NVTOP_QAIC_TELEMETRY_RETRY_MAX_MS;
  npu->telemetry_retry_ns = qaic_now_ns() + (uint64_t)npu->telemetry_backoff_ms * UINT64_C(1000000);
}

// Whether telemetry may be queried now. Clears an expired wait.
static bool qaic_telemetry_available(struct gpu_info_qaic *npu) {
  if (npu->telemetry_off || qaic_genl_missing)
    return false;
  if (npu->telemetry_retry_ns) {
    if (qaic_now_ns() < npu->telemetry_retry_ns)
      return false;
    npu->telemetry_retry_ns = 0;
  }
  return true;
}

struct qaic_telemetry_node_match {
  const char *pdev;
  uint32_t found_id;
  bool found;
};

static bool qaic_telemetry_node_cb(void *ctx, const unsigned char *attrs, size_t attrs_len) {
  struct qaic_telemetry_node_match *match = ctx;
  char device_name[64] = "";
  char node_name[64] = "";
  bool have_device_name = false, have_node_name = false, have_node_id = false, have_node_type = false;
  uint32_t node_id = 0, node_type = 0;
  struct nvtop_genl_attr_iter iter;
  struct nvtop_genl_attr attr;
  nvtop_genl_attr_iter_init(&iter, attrs, attrs_len);
  while (nvtop_genl_attr_next(&iter, &attr)) {
    switch (attr.type) {
    case NVTOP_DRM_RAS_A_NODE_ID:
      have_node_id = nvtop_genl_attr_get_u32(&attr, &node_id);
      break;
    case NVTOP_DRM_RAS_A_NODE_DEVICE_NAME:
      have_device_name = nvtop_genl_attr_get_string(&attr, device_name, sizeof(device_name));
      break;
    case NVTOP_DRM_RAS_A_NODE_NAME:
      have_node_name = nvtop_genl_attr_get_string(&attr, node_name, sizeof(node_name));
      break;
    case NVTOP_DRM_RAS_A_NODE_TYPE:
      have_node_type = nvtop_genl_attr_get_u32(&attr, &node_type);
      break;
    default:
      break;
    }
  }
  // The qaic driver names its node after the PCI address of the card.
  if (!match->found && have_node_id && have_device_name && have_node_name && have_node_type &&
      !strcmp(device_name, match->pdev) && !strcmp(node_name, NVTOP_QAIC_TELEMETRY_NODE_NAME) &&
      node_type == NVTOP_DRM_RAS_NODE_TYPE_TELEMETRY) {
    match->found = true;
    match->found_id = node_id;
  }
  return true;
}

static bool qaic_telemetry_find_node(struct gpu_info_qaic *npu) {
  if (!qaic_genl_ready()) {
    if (!qaic_genl_missing)
      qaic_telemetry_retry_later(npu);
    return false;
  }
  npu->ras_node_valid = false;
  struct qaic_telemetry_node_match match = {.pdev = npu->base.pdev};
  if (!nvtop_genl_dump(&qaic_genl, NVTOP_DRM_RAS_CMD_LIST_NODES, NVTOP_DRM_RAS_FAMILY_VERSION, NULL,
                       qaic_telemetry_node_cb, &match)) {
    nvtop_genl_close(&qaic_genl);
    qaic_telemetry_retry_later(npu);
    return false;
  }
  // The driver registers the node once the card firmware is up, and drops
  // it while the card restarts: look again later.
  if (!match.found) {
    qaic_telemetry_retry_later(npu);
    return false;
  }
  npu->ras_node_id = match.found_id;
  npu->ras_node_valid = true;
  return true;
}

struct qaic_telemetry_reply {
  bool have_value;
  bool have_status;
  int64_t value;
  int64_t status;
};

static bool qaic_telemetry_reply_cb(void *ctx, const unsigned char *attrs, size_t attrs_len) {
  struct qaic_telemetry_reply *reply = ctx;
  reply->have_value = false;
  reply->have_status = false;
  struct nvtop_genl_attr_iter iter;
  struct nvtop_genl_attr attr;
  nvtop_genl_attr_iter_init(&iter, attrs, attrs_len);
  while (nvtop_genl_attr_next(&iter, &attr)) {
    if (attr.type == NVTOP_DRM_RAS_A_TELEMETRY_VALUE)
      reply->have_value = nvtop_genl_attr_get_sint(&attr, &reply->value);
    else if (attr.type == NVTOP_DRM_RAS_A_TELEMETRY_STATUS)
      reply->have_status = nvtop_genl_attr_get_sint(&attr, &reply->status);
  }
  return true;
}

// Reads one field. False when it has no value; the caller may then try a
// fallback field, unless the failure stopped telemetry for this device.
static bool qaic_telemetry_read(struct gpu_info_qaic *npu, uint32_t field, int64_t *value) {
  if (!npu->ras_node_valid || npu->telemetry_off || npu->telemetry_retry_ns || qaic_genl.fd < 0)
    return false;
  struct nvtop_genl_attrs attrs;
  nvtop_genl_attrs_init(&attrs);
  if (!nvtop_genl_attrs_put_u32(&attrs, NVTOP_DRM_RAS_A_TELEMETRY_NODE_ID, npu->ras_node_id) ||
      !nvtop_genl_attrs_put_u32(&attrs, NVTOP_DRM_RAS_A_TELEMETRY_FIELD, field))
    return false;
  struct qaic_telemetry_reply reply = {0};
  if (!nvtop_genl_request(&qaic_genl, NVTOP_DRM_RAS_CMD_TELEMETRY_GET, NVTOP_DRM_RAS_FAMILY_VERSION, &attrs,
                          qaic_telemetry_reply_cb, &reply)) {
    switch (errno) {
    case EINVAL:
      // The driver does not list this field, the card sent a malformed
      // reply, or the card's /dev/accel node is missing (e.g. during a
      // rebind). None waits on the card: skip this field, and the next
      // refresh looks the node up again.
      break;
    case EACCES:
    case EPERM:
      // Reading needs read/write access to the card's /dev/accel node.
      npu->telemetry_off = true;
      npu->ras_node_valid = false;
      break;
    case ENOENT:
      // The node is gone (card restart, driver unbind): find it again later.
      npu->ras_node_valid = false;
      qaic_telemetry_retry_later(npu);
      break;
    case ENODEV:
    case ETIMEDOUT:
    case EINTR:
      // The card is offline or did not answer in time.
      qaic_telemetry_retry_later(npu);
      break;
    default:
      // Socket error or no reply: open a new socket later.
      nvtop_genl_close(&qaic_genl);
      qaic_telemetry_retry_later(npu);
      break;
    }
    return false;
  }
  // A non-zero status is the card's answer for a field it does not support.
  if (!reply.have_value || !reply.have_status || reply.status != 0)
    return false;
  npu->telemetry_backoff_ms = 0;
  *value = reply.value;
  return true;
}

static bool qaic_telemetry_temp(int64_t raw, unsigned *celsius) {
  if (raw < 0 || raw > 200)
    return false;
  *celsius = (unsigned)raw;
  return true;
}

static bool qaic_telemetry_power(int64_t raw, unsigned *milliwatts) {
  if (raw <= 0 || raw > 10000)
    return false;
  *milliwatts = (unsigned)((uint64_t)raw * 1000);
  return true;
}

// Whether the card reports its DDR temperature, asked once for the static info.
static bool qaic_telemetry_probe_mem_temp(struct gpu_info_qaic *npu) {
  int64_t raw;
  unsigned value;
  return qaic_telemetry_available(npu) && qaic_telemetry_find_node(npu) &&
         qaic_telemetry_read(npu, NVTOP_QAIC_DEVINFO_THERMAL_DDR_TEMP, &raw) && qaic_telemetry_temp(raw, &value);
}

static void qaic_refresh_telemetry(struct gpu_info_qaic *npu, struct gpuinfo_dynamic_info *dynamic) {
  if (npu->fd < 0)
    return;
  bool need_gpu_temp = !GPUINFO_DYNAMIC_FIELD_VALID(dynamic, gpu_temp);
  bool need_mem_temp = npu->base.static_info.mem_temp_sensor && !GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_temp);
  // Power draw and its limit come from the same source and channel: fill them
  // only when hwmon gave neither.
  bool need_power =
      !GPUINFO_DYNAMIC_FIELD_VALID(dynamic, power_draw) && !GPUINFO_DYNAMIC_FIELD_VALID(dynamic, power_draw_max);
  if (!need_gpu_temp && !need_mem_temp && !need_power)
    return;
  if (!qaic_telemetry_available(npu) || !qaic_telemetry_find_node(npu))
    return;

  int64_t raw;
  unsigned value;
  if (need_mem_temp && qaic_telemetry_read(npu, NVTOP_QAIC_DEVINFO_THERMAL_DDR_TEMP, &raw) &&
      qaic_telemetry_temp(raw, &value))
    SET_GPUINFO_DYNAMIC(dynamic, mem_temp, value);

  // The SoC temperature, as hwmon reports it.
  if (need_gpu_temp && qaic_telemetry_read(npu, NVTOP_QAIC_DEVINFO_THERMAL_SOC_MAX_TEMP, &raw) &&
      qaic_telemetry_temp(raw, &value))
    SET_GPUINFO_DYNAMIC(dynamic, gpu_temp, value);

  // Board power and its limit, or the SoC pair when the board reads nothing,
  // as with hwmon.
  if (need_power) {
    unsigned board_power;
    bool have_board_power =
        qaic_telemetry_read(npu, NVTOP_QAIC_DEVINFO_BOARD_POWER, &raw) && qaic_telemetry_power(raw, &board_power);
    if (have_board_power) {
      SET_GPUINFO_DYNAMIC(dynamic, power_draw, board_power);
      if (qaic_telemetry_read(npu, NVTOP_QAIC_DEVINFO_POWER_MAX, &raw) && qaic_telemetry_power(raw, &value))
        SET_GPUINFO_DYNAMIC(dynamic, power_draw_max, value);
    } else if (qaic_telemetry_read(npu, NVTOP_QAIC_DEVINFO_SOC_POWER, &raw) && qaic_telemetry_power(raw, &value)) {
      SET_GPUINFO_DYNAMIC(dynamic, power_draw, value);
      if (qaic_telemetry_read(npu, NVTOP_QAIC_DEVINFO_SOC_TDP, &raw) && qaic_telemetry_power(raw, &value))
        SET_GPUINFO_DYNAMIC(dynamic, power_draw_max, value);
    }
  }
}

static bool qaic_parse_fdinfo(struct gpu_info *info, FILE *fp, struct gpu_process *process) {
  (void)info;
  char *line = NULL;
  size_t capacity = 0;
  /* The dispatcher already matched this fd's character device number to a
   * node below the QAIC PCI device. Linux 6.8 has no accel show_fdinfo hook,
   * so its normal pos/flags/mnt_id/ino fields suffice to list the holder.
   * A driver name, when present, must still agree with that identification. */
  bool driver = true;
  while (getline(&line, &capacity, fp) >= 0) {
    line[strcspn(line, "\n")] = '\0';
    char *key, *value;
    if (extract_drm_fdinfo_key_value(line, &key, &value) && !strcmp(key, "drm-driver"))
      driver = !strcmp(value, "qaic");
  }
  free(line);
  if (driver)
    process->type = gpu_process_compute;
  return driver;
}

static bool qaic_accel_name(const char *name) {
  if (strncmp(name, "accel", 5) || !name[5])
    return false;
  for (const char *p = name + 5; *p; ++p)
    if (!isdigit((unsigned char)*p))
      return false;
  return true;
}

static void qaic_release_nodes(struct gpu_info_qaic *npu) {
  // The shared helper drops one entry at a time. Remove every registration
  // owned by this card, including devices exposing several accel nodes.
  for (unsigned i = 0; i < npu->node_count; ++i)
    if (npu->nodes[i].registered)
      processinfo_drop_callback(&npu->base);
  free(npu->nodes);
  npu->nodes = NULL;
  npu->node_count = 0;
}

static void qaic_discover_nodes(struct gpu_info_qaic *npu) {
  char path[PATH_MAX], driver[PATH_MAX];
  if (!qaic_path(path, sizeof(path), npu->sysfs_path, "driver"))
    return;
  ssize_t length = readlink(path, driver, sizeof(driver) - 1);
  if (length <= 0)
    return;
  driver[length] = '\0';
  const char *name = strrchr(driver, '/');
  if (strcmp(name ? name + 1 : driver, "qaic"))
    return;
  if (!qaic_path(path, sizeof(path), npu->sysfs_path, "accel"))
    return;
  struct dirent **entries;
  int count = scandir(path, &entries, NULL, alphasort);
  if (count < 0)
    return;
  npu->nodes = calloc((size_t)count, sizeof(*npu->nodes));
  for (int i = 0; i < count; ++i) {
    if (npu->nodes && qaic_accel_name(entries[i]->d_name) &&
        qaic_path(path, sizeof(path), qaic_dev_root, entries[i]->d_name)) {
      snprintf(npu->nodes[npu->node_count++].path, PATH_MAX, "%s", path);
    }
    free(entries[i]);
  }
  free(entries);
  if (!npu->node_count) {
    free(npu->nodes);
    npu->nodes = NULL;
  }
}

static void qaic_close_node(struct gpu_info_qaic *npu) {
  if (npu->fd >= 0)
    close(npu->fd);
  npu->fd = -1;
  qaic_telemetry_reset(npu);
  qaic_release_nodes(npu);
}

static bool qaic_node_belongs_to_device(const struct gpu_info_qaic *npu, const struct qaic_node *node) {
  char accel[PATH_MAX], child[PATH_MAX];
  const char *name = strrchr(node->path, '/');
  return name && qaic_path(accel, sizeof(accel), npu->sysfs_path, "accel") &&
         qaic_path(child, sizeof(child), accel, name + 1) && access(child, F_OK) == 0;
}

static void qaic_open_node(struct gpu_info_qaic *npu) {
  // A global /dev/accelN name can be reused by another card after rebind.
  // Validate the cached children without rescanning on permission failures.
  for (unsigned i = 0; i < npu->node_count; ++i) {
    if (!qaic_node_belongs_to_device(npu, &npu->nodes[i])) {
      qaic_release_nodes(npu);
      break;
    }
  }
  if (!npu->node_count)
    qaic_discover_nodes(npu);
  bool vanished = false;
  for (unsigned i = 0; i < npu->node_count; ++i) {
    struct qaic_node *node = &npu->nodes[i];
    // Registration needs only stat access. Cache paths and successful
    // registrations, so denied opens do not rescan or duplicate callbacks.
    if (!node->registered)
      node->registered = processinfo_register_fdinfo_callback(qaic_parse_fdinfo, &npu->base, node->path);
    if (npu->fd < 0) {
      npu->fd = open(node->path, O_RDWR | O_CLOEXEC);
      if (npu->fd < 0 && (errno == ENOENT || errno == ENOTDIR || errno == ENODEV))
        vanished = true;
      if (npu->fd >= 0 && !qaic_node_belongs_to_device(npu, node)) {
        close(npu->fd);
        npu->fd = -1;
        vanished = true;
      }
    }
  }
  // Permission failures keep the cache. A removed node must be rediscovered
  // on the next refresh, since a driver rebind may assign another accelN.
  if (npu->fd < 0 && vanished)
    qaic_release_nodes(npu);
}

static void gpuinfo_qaic_set_monitored(struct gpu_info *info, bool monitored) {
  struct gpu_info_qaic *npu = container_of(info, struct gpu_info_qaic, base);
  if (monitored && npu->monitored)
    return;
  npu->monitored = monitored;
  if (monitored) {
    qaic_open_node(npu);
#ifdef NVTOP_HAVE_QMONITOR
    npu->monitor = nvtop_qmonitor_create(info->pdev);
#endif
  } else {
#ifdef NVTOP_HAVE_QMONITOR
    nvtop_qmonitor_destroy(npu->monitor);
    npu->monitor = NULL;
#endif
    qaic_close_node(npu);
    RESET_ALL(info->dynamic_info.valid);
  }
}

static bool gpuinfo_qaic_init(void) { return access(qaic_pci_root, R_OK) == 0; }

static void gpuinfo_qaic_shutdown(void) {
  struct gpu_info_qaic *npu, *next;
  list_for_each_entry_safe(npu, next, &qaic_allocations, allocation) {
    gpuinfo_qaic_set_monitored(&npu->base, false);
    nvtop_device_unref(npu->pci_device);
    list_del(&npu->allocation);
    free(npu);
  }
  qaic_genl_shutdown();
}

static const char *gpuinfo_qaic_last_error_string(void) { return "Qualcomm Cloud AI query unavailable"; }

static void qaic_limit_max_link(const char *sysfs_path, nvtop_pcie_link *link) {
  /* The upstream bridge may support a wider link than the card. Read the
   * endpoint capability once during static discovery, then use the upstream
   * link for refreshes to avoid repeatedly waking a suspended endpoint. */
  char path[PATH_MAX];
  unsigned speed;
  if (!qaic_path(path, sizeof(path), sysfs_path, "max_link_speed"))
    return;
  FILE *fp = fopen(path, "r");
  if (!fp)
    return;
  bool valid = fscanf(fp, "%u", &speed) == 1 && speed > 0;
  fclose(fp);
  if (valid && speed < link->speed)
    link->speed = speed;
  unsigned long long width;
  if (qaic_read_unsigned(sysfs_path, "max_link_width", 10, &width) && width > 0 && width < link->width)
    link->width = (unsigned)width;
}

static bool gpuinfo_qaic_get_device_handles(struct list_head *devices, unsigned *count) {
  *count = 0;
  if (!list_empty(&qaic_allocations))
    return false;
  struct dirent **entries;
  int number = scandir(qaic_pci_root, &entries, NULL, alphasort);
  if (number < 0)
    return false;
  bool success = true;
  for (int i = 0; i < number; ++i) {
    char path[PATH_MAX];
    unsigned long long vendor, device;
    const char *name = NULL;
    if (success && strlen(entries[i]->d_name) < PDEV_LEN &&
        qaic_path(path, sizeof(path), qaic_pci_root, entries[i]->d_name) &&
        qaic_read_unsigned(path, "vendor", 0, &vendor) && vendor == 0x17cb &&
        qaic_read_unsigned(path, "device", 0, &device) && (name = qaic_device_name(device))) {
      struct gpu_info_qaic *npu = calloc(1, sizeof(*npu));
      if (!npu) {
        success = false;
      } else {
        npu->fd = -1;
        npu->name = name;
        npu->base.vendor = &gpu_vendor_qaic;
        snprintf(npu->base.pdev, sizeof(npu->base.pdev), "%.*s", PDEV_LEN - 1, entries[i]->d_name);
        snprintf(npu->sysfs_path, sizeof(npu->sysfs_path), "%s", path);
        nvtop_device_new_from_syspath(&npu->pci_device, path);
        list_add_tail(&npu->allocation, &qaic_allocations);
        list_add_tail(&npu->base.list, devices);
        // Discovery is passive. Sampling starts through the monitored-device
        // hook once the caller decides which devices to refresh.
        ++*count;
      }
    }
    free(entries[i]);
  }
  free(entries);
  /* Already registered devices stay valid even if a later allocation failed. */
  return success || *count > 0;
}

static void gpuinfo_qaic_populate_static_info(struct gpu_info *info) {
  struct gpu_info_qaic *npu = container_of(info, struct gpu_info_qaic, base);
  struct gpuinfo_static_info *stat = &info->static_info;
  RESET_ALL(stat->valid);
  stat->integrated_graphics = false;
  stat->memory_shared_with_host = false;
  stat->auxiliary_utilization = gpuinfo_auxiliary_utilization_hvx_hmx;
  stat->encode_decode_shared = false;
  stat->mem_temp_sensor = qaic_telemetry_probe_mem_temp(npu);
  snprintf(stat->device_name, sizeof(stat->device_name), "%s", npu->name);
  SET_VALID(gpuinfo_device_name_valid, stat->valid);
  nvtop_pcie_link link;
  if (npu->pci_device && nvtop_device_maximum_pcie_link(npu->pci_device, &link) >= 0) {
    qaic_limit_max_link(npu->sysfs_path, &link);
    SET_GPUINFO_STATIC(stat, max_pcie_gen, nvtop_pcie_gen_from_link_speed(link.speed));
    SET_GPUINFO_STATIC(stat, max_pcie_link_width, link.width);
  }
}

static void qaic_refresh_hwmon(struct gpu_info_qaic *npu) {
  char path[PATH_MAX];
  if (!qaic_path(path, sizeof(path), npu->sysfs_path, "hwmon"))
    return;
  struct dirent **entries;
  int count = scandir(path, &entries, NULL, alphasort);
  if (count < 0)
    return;
  struct gpuinfo_dynamic_info *dynamic = &npu->base.dynamic_info;
  for (int i = 0; i < count; ++i) {
    char sensor[PATH_MAX];
    if (!strncmp(entries[i]->d_name, "hwmon", 5) && qaic_path(sensor, sizeof(sensor), path, entries[i]->d_name)) {
      unsigned long long value, power;
      /* The current driver does not expose sensor labels. Channel 1 is assumed
       * to be the board and channel 2 the SoC. Readings on Cloud AI 100 and
       * AI200, idle and under a ResNet50 inference:
       *
       *   node             Cloud AI 100                AI200
       *   temp1 (board)    36-37 C, steady             empty
       *   temp2 (SoC)      38 C idle, 49 C load        57 C idle, 63 C load
       *   power1 (board)   11 W idle, 26 W load / 75   0 W / 2400 W, also load
       *   power2 (SoC)     same as power1              22 W idle, 35 W load / 80
       *
       * Temperature always uses the SoC (temp2): it tracks the load, and nvtop
       * prefers the hottest die reading over a board sensor. Use the board
       * power unless it reads 0, then the SoC power; input and limit come
       * from the same channel. */
      if (qaic_read_unsigned(sensor, "temp2_input", 10, &value) && value / 1000 <= UINT_MAX)
        SET_GPUINFO_DYNAMIC(dynamic, gpu_temp, value / 1000);
      bool power_valid = qaic_read_unsigned(sensor, "power1_input", 10, &power);
      const char *power_max = "power1_max";
      if ((!power_valid || power == 0) && qaic_read_unsigned(sensor, "power2_input", 10, &value)) {
        power = value;
        power_valid = true;
        power_max = "power2_max";
      }
      if (power_valid && power / 1000 <= UINT_MAX)
        SET_GPUINFO_DYNAMIC(dynamic, power_draw, power / 1000);
      if (qaic_read_unsigned(sensor, power_max, 10, &value) && value > 0 && value / 1000 <= UINT_MAX)
        SET_GPUINFO_DYNAMIC(dynamic, power_draw_max, value / 1000);
    }
    free(entries[i]);
  }
  free(entries);
}

static void gpuinfo_qaic_refresh_dynamic_info(struct gpu_info *info) {
  struct gpu_info_qaic *npu = container_of(info, struct gpu_info_qaic, base);
  struct gpuinfo_dynamic_info *dynamic = &info->dynamic_info;
  RESET_ALL(dynamic->valid);
  info->gpu_util_rate_measured = false;
  dynamic->extra_clock_count = 0;
  if (npu->fd < 0)
    qaic_open_node(npu);
  if (!qaic_query_status(npu) && (errno == ENODEV || errno == EBADF) && npu->fd >= 0)
    qaic_close_node(npu);
  qaic_refresh_hwmon(npu);
  qaic_refresh_telemetry(npu, dynamic);
#ifdef NVTOP_HAVE_QMONITOR
  struct nvtop_qmonitor_sample sample;
  nvtop_qmonitor_read(npu->monitor, &sample);
  if (sample.hvx_valid)
    SET_GPUINFO_DYNAMIC(dynamic, hvx_util_rate, sample.hvx_percent);
  if (sample.hmx_valid)
    SET_GPUINFO_DYNAMIC(dynamic, hmx_util_rate, sample.hmx_percent);
  if (sample.hvx_valid && sample.hmx_valid) {
    // The individual engine classes are shown in the HVX/HMX bars. The NPU
    // meter shows their rounded mean, only when both readings are available.
    SET_GPUINFO_DYNAMIC(dynamic, gpu_util_rate, (sample.hvx_percent + sample.hmx_percent + 1) / 2);
    info->gpu_util_rate_measured = true;
  }
#endif
  nvtop_pcie_link link;
  if (npu->pci_device && nvtop_device_current_pcie_link(npu->pci_device, &link) >= 0) {
    SET_GPUINFO_DYNAMIC(dynamic, pcie_link_gen, nvtop_pcie_gen_from_link_speed(link.speed));
    SET_GPUINFO_DYNAMIC(dynamic, pcie_link_width, link.width);
  }
}

static void gpuinfo_qaic_refresh_processes(struct gpu_info *info) {
  /* The generic sweep matches character device numbers and lists holders of
   * the accel node even when the kernel supplies no DRM fdinfo fields. It runs
   * before this callback; retain its rows and query status for the UI. */
  (void)info;
}

// The charts of nvtop, and those of the HVX and HMX units
static const enum plot_information qaic_default_plots[] = {plot_gpu_rate, plot_gpu_mem_rate, plot_hvx_util_rate,
                                                           plot_hmx_util_rate};

static const enum plot_information *gpuinfo_qaic_default_plots(const struct gpu_info *gpu_info, unsigned *count) {
  (void)gpu_info;
  *count = sizeof(qaic_default_plots) / sizeof(*qaic_default_plots);
  return qaic_default_plots;
}

struct gpu_vendor gpu_vendor_qaic = {
    .init = gpuinfo_qaic_init,
    .shutdown = gpuinfo_qaic_shutdown,
    .last_error_string = gpuinfo_qaic_last_error_string,
    .get_device_handles = gpuinfo_qaic_get_device_handles,
    .populate_static_info = gpuinfo_qaic_populate_static_info,
    .refresh_dynamic_info = gpuinfo_qaic_refresh_dynamic_info,
    .refresh_running_processes = gpuinfo_qaic_refresh_processes,
    .set_monitored = gpuinfo_qaic_set_monitored,
    .name = "Qualcomm Cloud AI",
    .processing_unit = gpu_processing_unit_npu,
    .default_plots = gpuinfo_qaic_default_plots,
};

__attribute__((constructor)) static void init_extract_npuinfo_qaic(void) { register_gpu_vendor(&gpu_vendor_qaic); }
