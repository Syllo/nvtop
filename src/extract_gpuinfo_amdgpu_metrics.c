/* SPDX-License-Identifier: GPL-3.0-or-later */

#include "nvtop/extract_gpuinfo_amdgpu_metrics.h"

#include <string.h>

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
  unsigned width, speed;
  if (header.content_revision == 0 && header.structure_size >= sizeof(struct amdgpu_gpu_metrics_v1_0_head)) {
    struct amdgpu_gpu_metrics_v1_0_head v1_0;
    memcpy(&v1_0, metrics, sizeof(v1_0));
    width = v1_0.pcie_link_width;
    speed = v1_0.pcie_link_speed;
  } else if (header.content_revision == 0) { // A smaller table, from a 32-bit x86 kernel
    struct amdgpu_gpu_metrics_v1_0_x86_32_head v1_0;
    if (header.structure_size < sizeof(v1_0))
      return false;
    memcpy(&v1_0, metrics, sizeof(v1_0));
    width = v1_0.pcie_link_width;
    speed = v1_0.pcie_link_speed;
  } else if (header.content_revision <= 3) {
    struct amdgpu_gpu_metrics_v1_1_head v1_1;
    if (header.structure_size < sizeof(v1_1))
      return false;
    memcpy(&v1_1, metrics, sizeof(v1_1));
    width = v1_1.pcie_link_width;
    speed = v1_1.pcie_link_speed;
  } else {
    return false;
  }
  if (width != 1 && width != 2 && width != 4 && width != 8 && width != 12 && width != 16 && width != 32)
    return false;
  if (speed != 25 && speed != 50 && speed != 80 && speed != 160 && speed != 320 && speed != 640)
    return false;
  link->width = width;
  link->speed = speed / 10; // 2.5 GT/s reads as 2, as in sysfs
  return true;
}
