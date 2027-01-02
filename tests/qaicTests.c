/* SPDX-License-Identifier: GPL-3.0-or-later */

#include "nvtop/extract_processinfo_fdinfo.h"
#include "nvtop/qmonitor.h"
#include <fcntl.h>
#include <linux/genetlink.h>
#include <linux/netlink.h>
#include <stdarg.h>
#include <sys/ioctl.h>
#include <sys/socket.h>

static int qaic_test_ioctl(int fd, unsigned long request, ...);
static struct nvtop_qmonitor *qaic_test_monitor_create(const char *pci_address);
static void qaic_test_monitor_read(struct nvtop_qmonitor *monitor, struct nvtop_qmonitor_sample *sample);
static void qaic_test_monitor_destroy(struct nvtop_qmonitor *monitor);
static int qaic_test_open(const char *path, int flags);
static bool qaic_test_register(processinfo_fdinfo_callback callback, struct gpu_info *info, const char *path);
static void qaic_test_drop(const struct gpu_info *info);
static int qaic_test_socket(int domain, int type, int protocol);
static int qaic_test_bind(int fd, const struct sockaddr *addr, socklen_t addrlen);
static int qaic_test_setsockopt(int fd, int level, int optname, const void *optval, socklen_t optlen);
static ssize_t qaic_test_sendto(int fd, const void *buf, size_t len, int flags, const struct sockaddr *addr,
                                socklen_t addrlen);
static ssize_t qaic_test_recvfrom(int fd, void *buf, size_t len, int flags, struct sockaddr *addr, socklen_t *addrlen);
#define socket qaic_test_socket
#define bind qaic_test_bind
#define setsockopt qaic_test_setsockopt
#define sendto qaic_test_sendto
#define recvfrom qaic_test_recvfrom
#include "../src/generic_netlink.c"
#undef recvfrom
#undef sendto
#undef setsockopt
#undef bind
#undef socket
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

#define MOCK_GENL_FAMILY_ID 42
// Board temperature field; nvtop does not read it.
#define NVTOP_QAIC_DEVINFO_THERMAL_BOARD_TEMP 2
#define MOCK_GENL_MAX_DATAGRAMS 16
#define MOCK_GENL_DATAGRAM_SIZE 4096
struct mock_datagram {
  size_t len;
  unsigned char data[MOCK_GENL_DATAGRAM_SIZE];
};
static struct mock_datagram mock_datagrams[MOCK_GENL_MAX_DATAGRAMS];
static unsigned mock_datagram_head, mock_datagram_tail, mock_datagram_count;
static bool mock_genl_family_present;
static bool mock_genl_bind_fails;
static bool mock_genl_setsockopt_fails;
static bool mock_genl_send_fails;
static bool mock_genl_recv_fails;
static bool mock_genl_recv_eagain;
static bool mock_genl_list_fails;
static int mock_genl_telemetry_errno;
static int mock_genl_done_error;
static bool mock_genl_done_intr;
static unsigned mock_genl_open_count, mock_genl_send_count;
static struct {
  uint32_t id;
  uint32_t type;
  const char *device;
  const char *name;
} mock_nodes[8];
static unsigned mock_node_count;
static struct {
  bool present;
  bool has_status;
  int error;
  int64_t value;
  int64_t status;
} mock_fields[32];
static uint32_t mock_requested_fields[16];
static unsigned mock_requested_field_count;

static void mock_genl_reset(bool family_present) {
  mock_datagram_head = mock_datagram_tail = mock_datagram_count = 0;
  mock_genl_family_present = family_present;
  mock_genl_bind_fails = mock_genl_setsockopt_fails = mock_genl_send_fails = mock_genl_recv_fails =
      mock_genl_recv_eagain = mock_genl_list_fails = mock_genl_done_intr = false;
  mock_genl_telemetry_errno = 0;
  mock_genl_done_error = 0;
  mock_genl_open_count = mock_genl_send_count = 0;
  memset(mock_nodes, 0, sizeof(mock_nodes));
  mock_node_count = 0;
  memset(mock_fields, 0, sizeof(mock_fields));
  mock_requested_field_count = 0;
}

static bool mock_datagram_put_raw(struct mock_datagram *datagram, uint16_t type, const void *data, size_t len) {
  size_t attr_len = NLA_HDRLEN + len;
  size_t aligned_len = NLA_ALIGN(attr_len);
  if (datagram->len > sizeof(datagram->data) - aligned_len)
    return false;
  struct nlattr header = {.nla_len = (uint16_t)attr_len, .nla_type = type};
  memcpy(datagram->data + datagram->len, &header, NLA_HDRLEN);
  if (len)
    memcpy(datagram->data + datagram->len + NLA_HDRLEN, data, len);
  if (aligned_len > attr_len)
    memset(datagram->data + datagram->len + attr_len, 0, aligned_len - attr_len);
  datagram->len += aligned_len;
  uint32_t nlmsg_len = (uint32_t)datagram->len;
  memcpy(datagram->data + offsetof(struct nlmsghdr, nlmsg_len), &nlmsg_len, sizeof(nlmsg_len));
  return true;
}

static bool mock_datagram_put_u32(struct mock_datagram *datagram, uint16_t type, uint32_t value) {
  return mock_datagram_put_raw(datagram, type, &value, sizeof(value));
}

static bool mock_datagram_put_u16(struct mock_datagram *datagram, uint16_t type, uint16_t value) {
  return mock_datagram_put_raw(datagram, type, &value, sizeof(value));
}

static bool mock_datagram_put_string(struct mock_datagram *datagram, uint16_t type, const char *value) {
  return mock_datagram_put_raw(datagram, type, value, strlen(value) + 1);
}

static bool mock_datagram_put_sint(struct mock_datagram *datagram, uint16_t type, int64_t value) {
  int32_t v32 = (int32_t)value;
  if ((int64_t)v32 == value)
    return mock_datagram_put_raw(datagram, type, &v32, sizeof(v32));
  return mock_datagram_put_raw(datagram, type, &value, sizeof(value));
}

static void mock_datagram_start(struct mock_datagram *datagram, uint16_t type, uint16_t flags, uint32_t seq,
                                uint8_t cmd) {
  memset(datagram, 0, sizeof(*datagram));
  datagram->len = NLMSG_HDRLEN + GENL_HDRLEN;
  // Serialized with memcpy: the byte buffer is not a struct nlmsghdr object.
  struct nlmsghdr nlh = {
      .nlmsg_len = (uint32_t)datagram->len, .nlmsg_type = type, .nlmsg_flags = flags, .nlmsg_seq = seq};
  memcpy(datagram->data, &nlh, sizeof(nlh));
  struct genlmsghdr genlh = {.cmd = cmd, .version = 1};
  memcpy(datagram->data + NLMSG_HDRLEN, &genlh, sizeof(genlh));
}

static void mock_queue_datagram(const struct mock_datagram *datagram) {
  if (mock_datagram_count >= MOCK_GENL_MAX_DATAGRAMS)
    return;
  unsigned index = mock_datagram_tail;
  mock_datagrams[index] = *datagram;
  mock_datagram_tail = (mock_datagram_tail + 1) % MOCK_GENL_MAX_DATAGRAMS;
  ++mock_datagram_count;
}

static void mock_queue_error(uint32_t seq, int error) {
  struct mock_datagram datagram = {0};
  memset(&datagram, 0, sizeof(datagram));
  datagram.len = NLMSG_LENGTH(sizeof(struct nlmsgerr));
  struct nlmsghdr nlh = {.nlmsg_len = (uint32_t)datagram.len, .nlmsg_type = NLMSG_ERROR, .nlmsg_seq = seq};
  memcpy(datagram.data, &nlh, sizeof(nlh));
  struct nlmsgerr err = {.error = -error};
  memcpy(datagram.data + NLMSG_HDRLEN, &err, sizeof(err));
  mock_queue_datagram(&datagram);
}

static void mock_queue_done(uint32_t seq) {
  struct mock_datagram datagram = {0};
  memset(&datagram, 0, sizeof(datagram));
  datagram.len = NLMSG_LENGTH(sizeof(int));
  struct nlmsghdr nlh = {.nlmsg_len = (uint32_t)datagram.len,
                         .nlmsg_type = NLMSG_DONE,
                         .nlmsg_flags = NLM_F_MULTI | (mock_genl_done_intr ? NLM_F_DUMP_INTR : 0),
                         .nlmsg_seq = seq};
  memcpy(datagram.data, &nlh, sizeof(nlh));
  int done_error = mock_genl_done_error;
  memcpy(datagram.data + NLMSG_HDRLEN, &done_error, sizeof(done_error));
  mock_queue_datagram(&datagram);
}

static int qaic_test_socket(int domain, int type, int protocol) {
  if (domain != AF_NETLINK || !(type & SOCK_RAW) || protocol != NETLINK_GENERIC) {
    errno = EINVAL;
    return -1;
  }
  ++mock_genl_open_count;
  return open("/dev/null", O_RDONLY | O_CLOEXEC);
}

static int qaic_test_bind(int fd, const struct sockaddr *addr, socklen_t addrlen) {
  if (fd < 0 || !addr || addrlen < (socklen_t)sizeof(struct sockaddr_nl) ||
      ((const struct sockaddr_nl *)addr)->nl_family != AF_NETLINK || mock_genl_bind_fails) {
    errno = EADDRINUSE;
    return -1;
  }
  return 0;
}

static int qaic_test_setsockopt(int fd, int level, int optname, const void *optval, socklen_t optlen) {
  if (fd < 0 || level != SOL_SOCKET || optname != SO_RCVTIMEO || !optval || optlen != sizeof(struct timeval) ||
      mock_genl_setsockopt_fails) {
    errno = EINVAL;
    return -1;
  }
  return 0;
}

static ssize_t qaic_test_sendto(int fd, const void *buf, size_t len, int flags, const struct sockaddr *addr,
                                socklen_t addrlen) {
  (void)flags;
  if (fd < 0 || !buf || len < NLMSG_HDRLEN + GENL_HDRLEN || !addr || addrlen < (socklen_t)sizeof(struct sockaddr_nl) ||
      ((const struct sockaddr_nl *)addr)->nl_family != AF_NETLINK || mock_genl_send_fails) {
    errno = EIO;
    return -1;
  }
  struct nlmsghdr request_nlh;
  struct genlmsghdr request_genlh;
  memcpy(&request_nlh, buf, sizeof(request_nlh));
  memcpy(&request_genlh, (const unsigned char *)buf + NLMSG_HDRLEN, sizeof(request_genlh));
  const struct nlmsghdr *nlh = &request_nlh;
  const struct genlmsghdr *genlh = &request_genlh;
  if (nlh->nlmsg_len != len || nlh->nlmsg_len < NLMSG_HDRLEN + GENL_HDRLEN) {
    errno = EINVAL;
    return -1;
  }
  const unsigned char *attrs = (const unsigned char *)buf + NLMSG_HDRLEN + GENL_HDRLEN;
  size_t attrs_len = nlh->nlmsg_len - NLMSG_HDRLEN - GENL_HDRLEN;
  if (mock_datagram_count == 0)
    mock_datagram_head = mock_datagram_tail = 0;
  ++mock_genl_send_count;

  if (nlh->nlmsg_type == GENL_ID_CTRL && genlh->cmd == CTRL_CMD_GETFAMILY) {
    char family_name[32] = {0};
    struct nvtop_genl_attr_iter iter;
    struct nvtop_genl_attr attr;
    nvtop_genl_attr_iter_init(&iter, attrs, attrs_len);
    while (nvtop_genl_attr_next(&iter, &attr)) {
      if (attr.type == CTRL_ATTR_FAMILY_NAME)
        nvtop_genl_attr_get_string(&attr, family_name, sizeof(family_name));
    }
    if (!mock_genl_family_present || strcmp(family_name, NVTOP_DRM_RAS_FAMILY_NAME)) {
      mock_queue_error(nlh->nlmsg_seq, ENOENT);
    } else {
      struct mock_datagram datagram;
      mock_datagram_start(&datagram, GENL_ID_CTRL, 0, nlh->nlmsg_seq, CTRL_CMD_NEWFAMILY);
      mock_datagram_put_u16(&datagram, CTRL_ATTR_FAMILY_ID, MOCK_GENL_FAMILY_ID);
      mock_datagram_put_string(&datagram, CTRL_ATTR_FAMILY_NAME, NVTOP_DRM_RAS_FAMILY_NAME);
      mock_queue_datagram(&datagram);
    }
    return (ssize_t)len;
  }

  if (nlh->nlmsg_type != MOCK_GENL_FAMILY_ID) {
    mock_queue_error(nlh->nlmsg_seq, ENOTSUP);
    return (ssize_t)len;
  }

  if (genlh->cmd == NVTOP_DRM_RAS_CMD_LIST_NODES) {
    if (mock_genl_list_fails) {
      mock_queue_error(nlh->nlmsg_seq, EIO);
      return (ssize_t)len;
    }
    for (unsigned i = 0; i < mock_node_count; ++i) {
      struct mock_datagram datagram;
      mock_datagram_start(&datagram, MOCK_GENL_FAMILY_ID, NLM_F_MULTI, nlh->nlmsg_seq, NVTOP_DRM_RAS_CMD_LIST_NODES);
      mock_datagram_put_u32(&datagram, NVTOP_DRM_RAS_A_NODE_ID, mock_nodes[i].id);
      mock_datagram_put_string(&datagram, NVTOP_DRM_RAS_A_NODE_DEVICE_NAME, mock_nodes[i].device);
      mock_datagram_put_string(&datagram, NVTOP_DRM_RAS_A_NODE_NAME, mock_nodes[i].name);
      mock_datagram_put_u32(&datagram, NVTOP_DRM_RAS_A_NODE_TYPE, mock_nodes[i].type);
      mock_queue_datagram(&datagram);
    }
    mock_queue_done(nlh->nlmsg_seq);
    return (ssize_t)len;
  }

  if (genlh->cmd == NVTOP_DRM_RAS_CMD_TELEMETRY_GET) {
    if (mock_genl_telemetry_errno) {
      mock_queue_error(nlh->nlmsg_seq, mock_genl_telemetry_errno);
      return (ssize_t)len;
    }
    uint32_t node_id = 0, field = 0;
    bool have_field = false;
    struct nvtop_genl_attr_iter iter;
    struct nvtop_genl_attr attr;
    nvtop_genl_attr_iter_init(&iter, attrs, attrs_len);
    while (nvtop_genl_attr_next(&iter, &attr)) {
      if (attr.type == NVTOP_DRM_RAS_A_TELEMETRY_NODE_ID)
        nvtop_genl_attr_get_u32(&attr, &node_id);
      else if (attr.type == NVTOP_DRM_RAS_A_TELEMETRY_FIELD)
        have_field = nvtop_genl_attr_get_u32(&attr, &field);
    }
    if (have_field && mock_requested_field_count < 16)
      mock_requested_fields[mock_requested_field_count++] = field;
    bool telemetry_node = false;
    for (unsigned i = 0; i < mock_node_count; ++i)
      if (mock_nodes[i].id == node_id && mock_nodes[i].type == NVTOP_DRM_RAS_NODE_TYPE_TELEMETRY)
        telemetry_node = true;
    if (!telemetry_node) {
      mock_queue_error(nlh->nlmsg_seq, ENOENT);
      return (ssize_t)len;
    }
    if (!have_field || field >= 32 || !mock_fields[field].present) {
      mock_queue_error(nlh->nlmsg_seq, EINVAL);
      return (ssize_t)len;
    }
    if (mock_fields[field].error) {
      mock_queue_error(nlh->nlmsg_seq, mock_fields[field].error);
      return (ssize_t)len;
    }
    struct mock_datagram datagram;
    mock_datagram_start(&datagram, MOCK_GENL_FAMILY_ID, 0, nlh->nlmsg_seq, NVTOP_DRM_RAS_CMD_TELEMETRY_GET);
    mock_datagram_put_sint(&datagram, NVTOP_DRM_RAS_A_TELEMETRY_VALUE, mock_fields[field].value);
    mock_datagram_put_sint(&datagram, NVTOP_DRM_RAS_A_TELEMETRY_STATUS,
                           mock_fields[field].has_status ? mock_fields[field].status : 0);
    mock_queue_datagram(&datagram);
    return (ssize_t)len;
  }

  mock_queue_error(nlh->nlmsg_seq, EOPNOTSUPP);
  return (ssize_t)len;
}

static ssize_t qaic_test_recvfrom(int fd, void *buf, size_t len, int flags, struct sockaddr *addr, socklen_t *addrlen) {
  (void)flags;
  (void)addr;
  (void)addrlen;
  if (fd < 0 || !buf || mock_genl_recv_fails) {
    errno = EIO;
    return -1;
  }
  if (mock_genl_recv_eagain) {
    errno = EAGAIN;
    return -1;
  }
  if (mock_datagram_count == 0) {
    errno = EAGAIN;
    return -1;
  }
  const struct mock_datagram *datagram = &mock_datagrams[mock_datagram_head];
  size_t copy_len = datagram->len < len ? datagram->len : len;
  memcpy(buf, datagram->data, copy_len);
  mock_datagram_head = (mock_datagram_head + 1) % MOCK_GENL_MAX_DATAGRAMS;
  --mock_datagram_count;
  return (ssize_t)copy_len;
}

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

static bool generic_netlink_tests(void) {
  struct nvtop_genl_attrs attrs;
  nvtop_genl_attrs_init(&attrs);
  CHECK(nvtop_genl_attrs_put_u16(&attrs, 1, 0x1234));
  CHECK(nvtop_genl_attrs_put_u32(&attrs, 2, 0x12345678));
  CHECK(nvtop_genl_attrs_put_u64(&attrs, 3, UINT64_C(0x123456789abcdef0)));
  CHECK(nvtop_genl_attrs_put_string(&attrs, 4, "drm-ras"));
  CHECK(nvtop_genl_attrs_put_raw(&attrs, 5, "raw", 3));
  CHECK(!attrs.failed && attrs.len > 0);

  struct nvtop_genl_attr_iter iter;
  struct nvtop_genl_attr attr;
  nvtop_genl_attr_iter_init(&iter, attrs.data, attrs.len);
  uint16_t u16;
  uint32_t u32;
  uint64_t u64;
  char string[16];
  CHECK(nvtop_genl_attr_next(&iter, &attr) && attr.type == 1 && nvtop_genl_attr_get_u16(&attr, &u16) && u16 == 0x1234);
  CHECK(nvtop_genl_attr_next(&iter, &attr) && attr.type == 2 && nvtop_genl_attr_get_u32(&attr, &u32) &&
        u32 == 0x12345678);
  CHECK(nvtop_genl_attr_next(&iter, &attr) && attr.type == 3 && nvtop_genl_attr_get_u64(&attr, &u64) &&
        u64 == UINT64_C(0x123456789abcdef0));
  CHECK(nvtop_genl_attr_next(&iter, &attr) && attr.type == 4 &&
        nvtop_genl_attr_get_string(&attr, string, sizeof(string)) && !strcmp(string, "drm-ras"));
  CHECK(nvtop_genl_attr_next(&iter, &attr) && attr.type == 5 && attr.len == 3 && !memcmp(attr.data, "raw", 3));
  CHECK(!nvtop_genl_attr_next(&iter, &attr));

  struct nvtop_genl_attrs malformed;
  nvtop_genl_attrs_init(&malformed);
  CHECK(nvtop_genl_attrs_put_raw(&malformed, 1, "abc", 3)); // not NUL terminated
  nvtop_genl_attr_iter_init(&iter, malformed.data, malformed.len);
  CHECK(nvtop_genl_attr_next(&iter, &attr));
  CHECK(!nvtop_genl_attr_get_string(&attr, string, sizeof(string)));

  nvtop_genl_attrs_init(&malformed);
  CHECK(nvtop_genl_attrs_put_u32(&malformed, 2, 42));
  nvtop_genl_attr_iter_init(&iter, malformed.data, malformed.len);
  CHECK(nvtop_genl_attr_next(&iter, &attr));
  uint64_t uint_value;
  int64_t sint_value;
  CHECK(nvtop_genl_attr_get_uint(&attr, &uint_value) && uint_value == 42);
  CHECK(nvtop_genl_attr_get_sint(&attr, &sint_value) && sint_value == 42);
  nvtop_genl_attrs_init(&malformed);
  int64_t negative = -7;
  CHECK(nvtop_genl_attrs_put_raw(&malformed, 3, &negative, sizeof(negative)));
  nvtop_genl_attr_iter_init(&iter, malformed.data, malformed.len);
  CHECK(nvtop_genl_attr_next(&iter, &attr));
  CHECK(nvtop_genl_attr_get_sint(&attr, &sint_value) && sint_value == -7);

  // The end of the attributes leaves errno alone; a truncated header is a protocol error.
  nvtop_genl_attr_iter_init(&iter, attrs.data, 0);
  errno = 0;
  CHECK(!nvtop_genl_attr_next(&iter, &attr) && errno == 0);
  unsigned char truncated[NLA_HDRLEN - 1] = {0};
  nvtop_genl_attr_iter_init(&iter, truncated, sizeof(truncated));
  CHECK(!nvtop_genl_attr_next(&iter, &attr) && errno == EPROTO);
  unsigned char oversized[NLA_HDRLEN] = {0};
  struct nlattr bad_header = {.nla_len = 64, .nla_type = 1};
  memcpy(oversized, &bad_header, sizeof(bad_header));
  nvtop_genl_attr_iter_init(&iter, oversized, sizeof(oversized));
  CHECK(!nvtop_genl_attr_next(&iter, &attr));

  // Attribute builder records overflow instead of writing past its storage.
  nvtop_genl_attrs_init(&malformed);
  unsigned char large[600] = {0};
  CHECK(!nvtop_genl_attrs_put_raw(&malformed, 1, large, sizeof(large)));
  CHECK(malformed.failed);
  CHECK(!nvtop_genl_attrs_put_u32(&malformed, 2, 1));
  return true;
}

static void mock_add_node(uint32_t id, uint32_t type, const char *device, const char *name) {
  if (mock_node_count >= sizeof(mock_nodes) / sizeof(*mock_nodes))
    return;
  mock_nodes[mock_node_count].id = id;
  mock_nodes[mock_node_count].type = type;
  mock_nodes[mock_node_count].device = device;
  mock_nodes[mock_node_count].name = name;
  ++mock_node_count;
}

static void mock_set_field(uint32_t field, int64_t value) {
  if (field >= 32)
    return;
  mock_fields[field].present = true;
  mock_fields[field].value = value;
  mock_fields[field].status = 0;
  mock_fields[field].has_status = false;
}

static void mock_set_field_status(uint32_t field, int64_t value, int64_t status) {
  if (field >= 32)
    return;
  mock_fields[field].present = true;
  mock_fields[field].value = value;
  mock_fields[field].status = status;
  mock_fields[field].has_status = true;
}

static void mock_set_field_error(uint32_t field, int error) {
  if (field >= 32)
    return;
  mock_fields[field].present = true;
  mock_fields[field].error = error;
}

// Start a telemetry case from a closed shared socket and a fresh device.
static void telemetry_fresh(struct gpu_info_qaic *npu, bool family_present) {
  mock_genl_reset(family_present);
  qaic_genl_shutdown();
  qaic_telemetry_reset(npu);
  RESET_ALL(npu->base.dynamic_info.valid);
  npu->base.static_info.mem_temp_sensor = true;
}

// Let a pending retry wait run out.
static void telemetry_expire(struct gpu_info_qaic *npu) {
  if (npu->telemetry_retry_ns)
    npu->telemetry_retry_ns = 1;
  RESET_ALL(npu->base.dynamic_info.valid);
}

static bool telemetry_tests(void) {
  struct gpu_info_qaic npu = {.fd = open("/dev/null", O_RDWR | O_CLOEXEC)};
  CHECK(npu.fd >= 0);
  npu.base.vendor = &gpu_vendor_qaic;
  snprintf(npu.sysfs_path, sizeof(npu.sysfs_path), "/nonexistent-nvtop-qaic-test");
  snprintf(npu.base.pdev, sizeof(npu.base.pdev), "0000:c5:00.1");
  struct gpuinfo_dynamic_info *dynamic = &npu.base.dynamic_info;

  // Discover the QAIC telemetry node among unrelated nodes and read all missing metrics.
  telemetry_fresh(&npu, true);
  mock_add_node(3, NVTOP_DRM_RAS_NODE_TYPE_TELEMETRY, "0000:c4:00.0", "qaic_telemetry");
  mock_add_node(7, NVTOP_DRM_RAS_NODE_TYPE_TELEMETRY, "0000:c5:00.1", "qaic_telemetry");
  mock_add_node(9, 1, "0000:c5:00.1", "correctable-errors");
  mock_set_field(NVTOP_QAIC_DEVINFO_THERMAL_DDR_TEMP, 42);
  mock_set_field(NVTOP_QAIC_DEVINFO_THERMAL_SOC_MAX_TEMP, 63);
  mock_set_field(NVTOP_QAIC_DEVINFO_BOARD_POWER, 35);
  mock_set_field(NVTOP_QAIC_DEVINFO_SOC_POWER, 22);
  mock_set_field(NVTOP_QAIC_DEVINFO_POWER_MAX, 80);
  mock_set_field(NVTOP_QAIC_DEVINFO_SOC_TDP, 75);
  qaic_refresh_telemetry(&npu, dynamic);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_temp) && dynamic->mem_temp == 42);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, gpu_temp) && dynamic->gpu_temp == 63);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, power_draw) && dynamic->power_draw == 35000);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, power_draw_max) && dynamic->power_draw_max == 80000);
  CHECK(npu.ras_node_valid && npu.ras_node_id == 7);
  CHECK(mock_requested_field_count == 4);
  CHECK(mock_requested_fields[0] == NVTOP_QAIC_DEVINFO_THERMAL_DDR_TEMP);
  CHECK(mock_requested_fields[1] == NVTOP_QAIC_DEVINFO_THERMAL_SOC_MAX_TEMP);
  CHECK(mock_requested_fields[2] == NVTOP_QAIC_DEVINFO_BOARD_POWER);
  CHECK(mock_requested_fields[3] == NVTOP_QAIC_DEVINFO_POWER_MAX);

  // A second refresh reuses the socket and looks the node up again: one dump, four reads.
  unsigned sends = mock_genl_send_count;
  RESET_ALL(dynamic->valid);
  qaic_refresh_telemetry(&npu, dynamic);
  CHECK(mock_genl_open_count == 1 && mock_genl_send_count == sends + 5);

  // After a rebind, drm-ras may give the old ID to another card's node: the
  // refresh follows the card, not the ID.
  mock_nodes[0].id = 12; // 0000:c4:00.0 (was 3)
  mock_nodes[1].id = 3;  // 0000:c5:00.1 (was 7)
  mock_nodes[2].id = 7;  // the error counter node now has the old ID
  RESET_ALL(dynamic->valid);
  qaic_refresh_telemetry(&npu, dynamic);
  CHECK(npu.ras_node_valid && npu.ras_node_id == 3);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_temp) && dynamic->mem_temp == 42);
  mock_nodes[0].id = 3;
  mock_nodes[1].id = 7;
  mock_nodes[2].id = 9;

  // Two cards share the socket and each finds its own node.
  struct gpu_info_qaic other = {.fd = npu.fd};
  other.base.vendor = &gpu_vendor_qaic;
  snprintf(other.base.pdev, sizeof(other.base.pdev), "0000:c4:00.0");
  other.base.static_info.mem_temp_sensor = true;
  qaic_refresh_telemetry(&other, &other.base.dynamic_info);
  CHECK(mock_genl_open_count == 1 && other.ras_node_valid && other.ras_node_id == 3);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&other.base.dynamic_info, mem_temp));

  // Firmware status errors: the SoC temperature has no fallback, power uses the SoC pair.
  telemetry_fresh(&npu, true);
  mock_add_node(7, NVTOP_DRM_RAS_NODE_TYPE_TELEMETRY, "0000:c5:00.1", "qaic_telemetry");
  mock_set_field(NVTOP_QAIC_DEVINFO_THERMAL_DDR_TEMP, 41);
  mock_set_field_status(NVTOP_QAIC_DEVINFO_THERMAL_SOC_MAX_TEMP, 99, -EOPNOTSUPP);
  mock_set_field(NVTOP_QAIC_DEVINFO_THERMAL_BOARD_TEMP, 45);
  mock_set_field_status(NVTOP_QAIC_DEVINFO_BOARD_POWER, 50, -EOPNOTSUPP);
  mock_set_field(NVTOP_QAIC_DEVINFO_SOC_POWER, 22);
  // POWER_MAX is not listed; SOC_TDP is used with the SoC power.
  mock_set_field(NVTOP_QAIC_DEVINFO_SOC_TDP, 75);
  qaic_refresh_telemetry(&npu, dynamic);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_temp) && dynamic->mem_temp == 41);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, gpu_temp));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, power_draw) && dynamic->power_draw == 22000);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, power_draw_max) && dynamic->power_draw_max == 75000);
  CHECK(npu.ras_node_valid && !npu.telemetry_retry_ns && !npu.telemetry_off);

  // A field the driver does not list (-EINVAL) only affects that field.
  telemetry_fresh(&npu, true);
  mock_add_node(7, NVTOP_DRM_RAS_NODE_TYPE_TELEMETRY, "0000:c5:00.1", "qaic_telemetry");
  mock_set_field_error(NVTOP_QAIC_DEVINFO_THERMAL_DDR_TEMP, EINVAL);
  mock_set_field(NVTOP_QAIC_DEVINFO_THERMAL_SOC_MAX_TEMP, 50);
  qaic_refresh_telemetry(&npu, dynamic);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_temp));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, gpu_temp) && dynamic->gpu_temp == 50);
  CHECK(npu.ras_node_valid && !npu.telemetry_retry_ns && !npu.telemetry_off);

  // Fields already supplied by hwmon are not queried; only the new DDR temp is.
  telemetry_fresh(&npu, true);
  mock_add_node(7, NVTOP_DRM_RAS_NODE_TYPE_TELEMETRY, "0000:c5:00.1", "qaic_telemetry");
  mock_set_field(NVTOP_QAIC_DEVINFO_THERMAL_DDR_TEMP, 44);
  SET_GPUINFO_DYNAMIC(dynamic, gpu_temp, 50);
  SET_GPUINFO_DYNAMIC(dynamic, power_draw, 30000);
  SET_GPUINFO_DYNAMIC(dynamic, power_draw_max, 70000);
  qaic_refresh_telemetry(&npu, dynamic);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_temp) && dynamic->mem_temp == 44);
  CHECK(dynamic->gpu_temp == 50 && dynamic->power_draw == 30000 && dynamic->power_draw_max == 70000);
  CHECK(mock_requested_field_count == 1);
  CHECK(mock_requested_fields[0] == NVTOP_QAIC_DEVINFO_THERMAL_DDR_TEMP);

  // A power draw from hwmon is not paired with a telemetry limit from another channel.
  telemetry_fresh(&npu, true);
  mock_add_node(7, NVTOP_DRM_RAS_NODE_TYPE_TELEMETRY, "0000:c5:00.1", "qaic_telemetry");
  mock_set_field(NVTOP_QAIC_DEVINFO_THERMAL_DDR_TEMP, 44);
  mock_set_field(NVTOP_QAIC_DEVINFO_BOARD_POWER, 35);
  mock_set_field(NVTOP_QAIC_DEVINFO_POWER_MAX, 80);
  SET_GPUINFO_DYNAMIC(dynamic, gpu_temp, 50);
  SET_GPUINFO_DYNAMIC(dynamic, power_draw, 22000);
  qaic_refresh_telemetry(&npu, dynamic);
  CHECK(dynamic->power_draw == 22000 && !GPUINFO_DYNAMIC_FIELD_VALID(dynamic, power_draw_max));
  CHECK(mock_requested_field_count == 1);

  // A SoC TDP is not shown without the SoC power it goes with.
  telemetry_fresh(&npu, true);
  mock_add_node(7, NVTOP_DRM_RAS_NODE_TYPE_TELEMETRY, "0000:c5:00.1", "qaic_telemetry");
  mock_set_field(NVTOP_QAIC_DEVINFO_SOC_TDP, 75);
  qaic_refresh_telemetry(&npu, dynamic);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, power_draw) && !GPUINFO_DYNAMIC_FIELD_VALID(dynamic, power_draw_max));

  // Without a DDR sensor found at startup, the DDR temperature is not asked for.
  telemetry_fresh(&npu, true);
  npu.base.static_info.mem_temp_sensor = false;
  mock_add_node(7, NVTOP_DRM_RAS_NODE_TYPE_TELEMETRY, "0000:c5:00.1", "qaic_telemetry");
  mock_set_field(NVTOP_QAIC_DEVINFO_THERMAL_DDR_TEMP, 44);
  SET_GPUINFO_DYNAMIC(dynamic, gpu_temp, 50);
  SET_GPUINFO_DYNAMIC(dynamic, power_draw, 30000);
  SET_GPUINFO_DYNAMIC(dynamic, power_draw_max, 70000);
  qaic_refresh_telemetry(&npu, dynamic);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_temp) && mock_genl_open_count == 0);

  // The static probe reports a DDR sensor only when the card returns its temperature.
  telemetry_fresh(&npu, true);
  mock_add_node(7, NVTOP_DRM_RAS_NODE_TYPE_TELEMETRY, "0000:c5:00.1", "qaic_telemetry");
  mock_set_field(NVTOP_QAIC_DEVINFO_THERMAL_DDR_TEMP, 44);
  CHECK(qaic_telemetry_probe_mem_temp(&npu));
  telemetry_fresh(&npu, true);
  mock_add_node(7, NVTOP_DRM_RAS_NODE_TYPE_TELEMETRY, "0000:c5:00.1", "qaic_telemetry");
  mock_set_field_status(NVTOP_QAIC_DEVINFO_THERMAL_DDR_TEMP, 44, -EOPNOTSUPP);
  CHECK(!qaic_telemetry_probe_mem_temp(&npu));
  telemetry_fresh(&npu, true);
  CHECK(!qaic_telemetry_probe_mem_temp(&npu));
  telemetry_fresh(&npu, false);
  CHECK(!qaic_telemetry_probe_mem_temp(&npu));

  // A kernel without drm-ras is asked once, for every card, and never again.
  telemetry_fresh(&npu, false);
  qaic_refresh_telemetry(&npu, dynamic);
  CHECK(qaic_genl_missing && mock_genl_open_count == 1 && !npu.telemetry_retry_ns);
  for (unsigned i = 0; i < 3; ++i) {
    telemetry_expire(&npu);
    qaic_refresh_telemetry(&npu, dynamic);
  }
  qaic_refresh_telemetry(&other, &other.base.dynamic_info);
  CHECK(mock_genl_open_count == 1 && !GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_temp));

  // A socket error closes the socket and waits; a new socket is opened after the wait.
  telemetry_fresh(&npu, true);
  mock_add_node(7, NVTOP_DRM_RAS_NODE_TYPE_TELEMETRY, "0000:c5:00.1", "qaic_telemetry");
  mock_set_field(NVTOP_QAIC_DEVINFO_THERMAL_DDR_TEMP, 42);
  qaic_refresh_telemetry(&npu, dynamic);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_temp));
  RESET_ALL(dynamic->valid);
  mock_genl_send_fails = true;
  qaic_refresh_telemetry(&npu, dynamic);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_temp));
  CHECK(qaic_genl.fd < 0 && npu.telemetry_retry_ns);
  CHECK(npu.telemetry_backoff_ms == NVTOP_QAIC_TELEMETRY_RETRY_MIN_MS);
  mock_genl_send_fails = false;
  sends = mock_genl_send_count;
  RESET_ALL(dynamic->valid);
  qaic_refresh_telemetry(&npu, dynamic); // still waiting
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_temp) && mock_genl_send_count == sends);
  telemetry_expire(&npu);
  qaic_refresh_telemetry(&npu, dynamic);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_temp) && dynamic->mem_temp == 42);
  // Family lookup, node dump and the four reads.
  CHECK(mock_genl_open_count == 2 && mock_genl_send_count == sends + 6);
  CHECK(!npu.telemetry_retry_ns && npu.telemetry_backoff_ms == 0);

  // A failure mid-refresh stops the remaining reads.
  telemetry_fresh(&npu, true);
  mock_add_node(7, NVTOP_DRM_RAS_NODE_TYPE_TELEMETRY, "0000:c5:00.1", "qaic_telemetry");
  mock_set_field_error(NVTOP_QAIC_DEVINFO_THERMAL_DDR_TEMP, ETIMEDOUT);
  mock_set_field(NVTOP_QAIC_DEVINFO_THERMAL_SOC_MAX_TEMP, 50);
  mock_set_field(NVTOP_QAIC_DEVINFO_BOARD_POWER, 35);
  qaic_refresh_telemetry(&npu, dynamic);
  CHECK(mock_requested_field_count == 1 && !GPUINFO_DYNAMIC_FIELD_VALID(dynamic, gpu_temp));

  // Card offline or slow: wait, keeping the socket and the node.
  const int transient[] = {ETIMEDOUT, ENODEV, EINTR};
  for (unsigned i = 0; i < sizeof(transient) / sizeof(*transient); ++i) {
    telemetry_fresh(&npu, true);
    mock_add_node(7, NVTOP_DRM_RAS_NODE_TYPE_TELEMETRY, "0000:c5:00.1", "qaic_telemetry");
    mock_set_field(NVTOP_QAIC_DEVINFO_THERMAL_DDR_TEMP, 42);
    mock_genl_telemetry_errno = transient[i];
    qaic_refresh_telemetry(&npu, dynamic);
    CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_temp));
    CHECK(qaic_genl.fd >= 0 && npu.ras_node_valid && npu.telemetry_retry_ns && !npu.telemetry_off);
  }

  // Repeated failures double the wait up to its maximum, and never turn telemetry off.
  telemetry_fresh(&npu, true);
  mock_add_node(7, NVTOP_DRM_RAS_NODE_TYPE_TELEMETRY, "0000:c5:00.1", "qaic_telemetry");
  mock_set_field(NVTOP_QAIC_DEVINFO_THERMAL_DDR_TEMP, 42);
  mock_genl_telemetry_errno = ETIMEDOUT;
  unsigned expected = NVTOP_QAIC_TELEMETRY_RETRY_MIN_MS;
  for (unsigned i = 0; i < 10; ++i) {
    telemetry_expire(&npu);
    qaic_refresh_telemetry(&npu, dynamic);
    CHECK(npu.telemetry_backoff_ms == expected && !npu.telemetry_off);
    expected = expected * 2 < NVTOP_QAIC_TELEMETRY_RETRY_MAX_MS ? expected * 2 : NVTOP_QAIC_TELEMETRY_RETRY_MAX_MS;
  }
  CHECK(npu.telemetry_backoff_ms == NVTOP_QAIC_TELEMETRY_RETRY_MAX_MS);
  mock_genl_telemetry_errno = 0;
  telemetry_expire(&npu);
  qaic_refresh_telemetry(&npu, dynamic);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_temp) && npu.telemetry_backoff_ms == 0);

  // A removed node is looked up again after the wait.
  telemetry_fresh(&npu, true);
  mock_add_node(7, NVTOP_DRM_RAS_NODE_TYPE_TELEMETRY, "0000:c5:00.1", "qaic_telemetry");
  mock_set_field(NVTOP_QAIC_DEVINFO_THERMAL_DDR_TEMP, 42);
  mock_genl_telemetry_errno = ENOENT;
  qaic_refresh_telemetry(&npu, dynamic);
  CHECK(!npu.ras_node_valid && npu.telemetry_retry_ns && qaic_genl.fd >= 0);
  mock_genl_telemetry_errno = 0;
  mock_nodes[0].id = 11;
  telemetry_expire(&npu);
  qaic_refresh_telemetry(&npu, dynamic);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_temp) && npu.ras_node_valid && npu.ras_node_id == 11);

  // Access denied turns telemetry off for this card until it is closed.
  telemetry_fresh(&npu, true);
  mock_add_node(7, NVTOP_DRM_RAS_NODE_TYPE_TELEMETRY, "0000:c5:00.1", "qaic_telemetry");
  mock_set_field(NVTOP_QAIC_DEVINFO_THERMAL_DDR_TEMP, 42);
  mock_genl_telemetry_errno = EACCES;
  qaic_refresh_telemetry(&npu, dynamic);
  CHECK(npu.telemetry_off && !npu.ras_node_valid);
  sends = mock_genl_send_count;
  telemetry_expire(&npu);
  qaic_refresh_telemetry(&npu, dynamic);
  CHECK(mock_genl_send_count == sends && !GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_temp));
  mock_genl_telemetry_errno = 0;
  qaic_telemetry_reset(&npu);
  qaic_refresh_telemetry(&npu, dynamic);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_temp));

  // A card whose node is not registered yet is looked up again after the wait.
  telemetry_fresh(&npu, true);
  mock_add_node(9, 1, "0000:c5:00.1", "correctable-errors");
  mock_set_field(NVTOP_QAIC_DEVINFO_THERMAL_DDR_TEMP, 42);
  qaic_refresh_telemetry(&npu, dynamic);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_temp));
  CHECK(!npu.ras_node_valid && npu.telemetry_retry_ns && !npu.telemetry_off);
  mock_add_node(7, NVTOP_DRM_RAS_NODE_TYPE_TELEMETRY, "0000:c5:00.1", "qaic_telemetry");
  telemetry_expire(&npu);
  qaic_refresh_telemetry(&npu, dynamic);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_temp) && npu.ras_node_valid);

  // A failed or interrupted node dump is rejected even after receiving a node.
  telemetry_fresh(&npu, true);
  mock_add_node(7, NVTOP_DRM_RAS_NODE_TYPE_TELEMETRY, "0000:c5:00.1", "qaic_telemetry");
  mock_set_field(NVTOP_QAIC_DEVINFO_THERMAL_DDR_TEMP, 42);
  mock_genl_done_error = -EIO;
  qaic_refresh_telemetry(&npu, dynamic);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_temp));
  CHECK(!npu.ras_node_valid && npu.telemetry_retry_ns && qaic_genl.fd < 0);

  telemetry_fresh(&npu, true);
  mock_add_node(7, NVTOP_DRM_RAS_NODE_TYPE_TELEMETRY, "0000:c5:00.1", "qaic_telemetry");
  mock_set_field(NVTOP_QAIC_DEVINFO_THERMAL_DDR_TEMP, 42);
  mock_genl_done_intr = true;
  qaic_refresh_telemetry(&npu, dynamic);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_temp));
  CHECK(!npu.ras_node_valid && npu.telemetry_retry_ns);

  telemetry_fresh(&npu, true);
  mock_add_node(7, NVTOP_DRM_RAS_NODE_TYPE_TELEMETRY, "0000:c5:00.1", "qaic_telemetry");
  mock_set_field(NVTOP_QAIC_DEVINFO_THERMAL_DDR_TEMP, 42);
  mock_genl_list_fails = true;
  qaic_refresh_telemetry(&npu, dynamic);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_temp));
  CHECK(!npu.ras_node_valid && npu.telemetry_retry_ns);

  // Socket setup failures and a socket timeout wait, they are not a missing family.
  for (unsigned i = 0; i < 3; ++i) {
    telemetry_fresh(&npu, true);
    mock_set_field(NVTOP_QAIC_DEVINFO_THERMAL_DDR_TEMP, 42);
    mock_genl_bind_fails = i == 0;
    mock_genl_setsockopt_fails = i == 1;
    mock_genl_recv_eagain = i == 2;
    qaic_refresh_telemetry(&npu, dynamic);
    CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_temp));
    CHECK(!qaic_genl_missing && npu.telemetry_retry_ns && qaic_genl.fd < 0);
  }

  // Out-of-range temperatures/power are rejected and paired fallbacks are used.
  telemetry_fresh(&npu, true);
  mock_add_node(7, NVTOP_DRM_RAS_NODE_TYPE_TELEMETRY, "0000:c5:00.1", "qaic_telemetry");
  mock_set_field(NVTOP_QAIC_DEVINFO_THERMAL_DDR_TEMP, 201);
  mock_set_field(NVTOP_QAIC_DEVINFO_THERMAL_SOC_MAX_TEMP, 201);
  mock_set_field(NVTOP_QAIC_DEVINFO_BOARD_POWER, 0);
  mock_set_field(NVTOP_QAIC_DEVINFO_SOC_POWER, 22);
  mock_set_field(NVTOP_QAIC_DEVINFO_SOC_TDP, 75);
  qaic_refresh_telemetry(&npu, dynamic);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_temp));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, gpu_temp));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, power_draw) && dynamic->power_draw == 22000);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, power_draw_max) && dynamic->power_draw_max == 75000);

  // Board power is paired with board power max; it does not borrow SoC TDP.
  telemetry_fresh(&npu, true);
  mock_add_node(7, NVTOP_DRM_RAS_NODE_TYPE_TELEMETRY, "0000:c5:00.1", "qaic_telemetry");
  mock_set_field(NVTOP_QAIC_DEVINFO_THERMAL_DDR_TEMP, 42);
  mock_set_field(NVTOP_QAIC_DEVINFO_BOARD_POWER, 35);
  mock_set_field(NVTOP_QAIC_DEVINFO_SOC_TDP, 75);
  qaic_refresh_telemetry(&npu, dynamic);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, power_draw) && dynamic->power_draw == 35000);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, power_draw_max));

  // The regular QAIC refresh uses telemetry alongside firmware status and hwmon.
  telemetry_fresh(&npu, true);
  status_fixture();
  mock_add_node(7, NVTOP_DRM_RAS_NODE_TYPE_TELEMETRY, "0000:c5:00.1", "qaic_telemetry");
  mock_set_field(NVTOP_QAIC_DEVINFO_THERMAL_DDR_TEMP, 43);
  gpuinfo_qaic_refresh_dynamic_info(&npu.base);
  CHECK(request_valid && GPUINFO_DYNAMIC_FIELD_VALID(dynamic, used_memory));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_temp) && dynamic->mem_temp == 43);

  telemetry_fresh(&npu, false);
  qaic_genl_shutdown();
  CHECK(close(npu.fd) == 0);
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
  // No drm-ras telemetry: no DDR temperature sensor.
  mock_genl_reset(false);
  qaic_genl_shutdown();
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
    CHECK(!info->static_info.mem_temp_sensor);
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
  bool ok = generic_netlink_tests() && status_tests() && query_tests() && monitor_bridge_tests() && fdinfo_tests() &&
            hwmon_tests(root) && link_tests(root) && node_tests(root) && node_rebind_tests(root, false) &&
            node_rebind_tests(root, true) && discovery_tests(root) && telemetry_tests();
  nftw(root, clean_entry, 16, FTW_DEPTH | FTW_PHYS);
  return ok ? EXIT_SUCCESS : EXIT_FAILURE;
}
