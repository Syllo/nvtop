/* SPDX-License-Identifier: GPL-3.0-or-later */

#include "nvtop/extract_gpuinfo_amdgpu_metrics.h"

#include <string.h>

static bool valid_link(uint64_t width, uint64_t speed, nvtop_pcie_link *link) {
  if (width != 1 && width != 2 && width != 4 && width != 8 && width != 12 && width != 16 && width != 32)
    return false;
  if (speed != 25 && speed != 50 && speed != 80 && speed != 160 && speed != 320 && speed != 640)
    return false;
  link->width = width;
  link->speed = speed / 10; // 2.5 GT/s reads as 2, as in sysfs
  return true;
}

// Reads the first instance of a v1.9 attribute, the signed types being as wide as the unsigned ones
static uint64_t attribute_value(const unsigned char *value, unsigned type) {
  uint8_t u8;
  uint16_t u16;
  uint32_t u32;
  uint64_t u64;
  switch (type / 2) {
  case 0:
    memcpy(&u8, value, sizeof(u8));
    return u8;
  case 1:
    memcpy(&u16, value, sizeof(u16));
    return u16;
  case 2:
    memcpy(&u32, value, sizeof(u32));
    return u32;
  default:
    memcpy(&u64, value, sizeof(u64));
    return u64;
  }
}

static bool gpu_metrics_v1_9_pcie_link(const unsigned char *metrics, size_t size, nvtop_pcie_link *link) {
  int32_t attr_count;
  size_t offset = sizeof(struct amdgpu_metrics_table_header);
  if (size < offset + sizeof(attr_count))
    return false;
  memcpy(&attr_count, metrics + offset, sizeof(attr_count));
  offset += sizeof(attr_count);
  bool have_width = false, have_speed = false;
  uint64_t width = 0, speed = 0;
  for (int32_t i = 0; i < attr_count && !(have_width && have_speed); ++i) {
    uint64_t encoding;
    if (size - offset < sizeof(encoding))
      return false;
    memcpy(&encoding, metrics + offset, sizeof(encoding));
    offset += sizeof(encoding);
    unsigned type = AMDGPU_METRICS_ATTR_TYPE(encoding);
    if (type >= AMDGPU_METRICS_TYPE_MAX)
      return false;
    size_t type_size = (size_t)1 << (type / 2);
    size_t values_size = type_size * AMDGPU_METRICS_ATTR_INSTANCES(encoding);
    if (size - offset < values_size)
      return false;
    if (values_size > 0) {
      unsigned unit = AMDGPU_METRICS_ATTR_UNIT(encoding);
      uint64_t value = attribute_value(metrics + offset, type);
      switch (AMDGPU_METRICS_ATTR_ID(encoding)) {
      case AMDGPU_METRICS_ATTR_ID_PCIE_LINK_WIDTH:
        have_width = unit == AMDGPU_METRICS_UNIT_NONE;
        width = value;
        break;
      case AMDGPU_METRICS_ATTR_ID_PCIE_LINK_SPEED:
        have_speed = unit == AMDGPU_METRICS_UNIT_SPEED_2 || unit == AMDGPU_METRICS_UNIT_SPEED_1;
        speed = unit == AMDGPU_METRICS_UNIT_SPEED_1 && value < UINT64_MAX / 10 ? value * 10 : value;
        break;
      }
    }
    offset += values_size;
  }
  return have_width && have_speed && valid_link(width, speed, link);
}

// The firmware reads the link from the link controller of the GPU, so this is the link between the card and its
// slot. The revisions decoded are listed in the header. The fields hold all ones when the firmware does not fill them,
// and some kernels stored the PCIe generation instead of the speed: only exact link values are accepted.
bool amdgpu_gpu_metrics_pcie_link(const void *metrics, size_t size, nvtop_pcie_link *link) {
  struct amdgpu_metrics_table_header header;
  if (size < sizeof(header))
    return false;
  memcpy(&header, metrics, sizeof(header));
  if (header.format_revision != 1 || header.structure_size > size)
    return false;
  size = header.structure_size;
  if (header.content_revision >= 9)
    return gpu_metrics_v1_9_pcie_link(metrics, size, link);
  unsigned width, speed;
#define READ_LINK(head_type)                                                                                           \
  do {                                                                                                                 \
    struct head_type head;                                                                                             \
    if (size < sizeof(head))                                                                                           \
      return false;                                                                                                    \
    memcpy(&head, metrics, sizeof(head));                                                                              \
    width = head.pcie_link_width;                                                                                      \
    speed = head.pcie_link_speed;                                                                                      \
  } while (0)
  switch (header.content_revision) {
  case 0:
    if (size >= sizeof(struct amdgpu_gpu_metrics_v1_0_head))
      READ_LINK(amdgpu_gpu_metrics_v1_0_head);
    else // A table from a 32-bit x86 kernel
      READ_LINK(amdgpu_gpu_metrics_v1_0_x86_32_head);
    break;
  case 1:
  case 2:
  case 3:
    READ_LINK(amdgpu_gpu_metrics_v1_1_head);
    break;
  case 5:
    READ_LINK(amdgpu_gpu_metrics_v1_5_head);
    break;
  case 7:
  case 8:
    READ_LINK(amdgpu_gpu_metrics_v1_7_head);
    break;
  default: // v1.4 and v1.6, which no driver was found to report
    return false;
  }
#undef READ_LINK
  return valid_link(width, speed, link);
}
