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
