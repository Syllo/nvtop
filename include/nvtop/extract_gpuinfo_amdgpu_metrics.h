/* SPDX-License-Identifier: GPL-3.0-or-later */

#ifndef NVTOP_EXTRACT_GPUINFO_AMDGPU_METRICS_H__
#define NVTOP_EXTRACT_GPUINFO_AMDGPU_METRICS_H__

#include "nvtop/device_discovery.h"

#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

// The gpu_metrics table of the amdgpu driver. Its format is given by the revision in its header, not by the GPU: the
// driver of each GPU reports one of these revisions, which can change with the kernel version. The GPUs are examples.
//
//   Revision     Layout                               Link decoded   Reported by
//   v1.0         fixed, 8-bit PCIe link fields        yes            Vega 12, Vega 20
//   v1.1 - v1.3  fixed, each extending the previous   yes            Navi 1x, RDNA 2 to 4, MI100, MI200, and MI300
//                                                                    on Linux 6.6
//   v1.4, v1.6   fixed                                no             no driver found
//   v1.5         fixed                                yes            MI300 on Linux 6.7 to 6.12
//   v1.7, v1.8   fixed, sharing their start           yes            MI300 on Linux 6.13 to 6.15 (v1.7) and 6.16 to
//                                                                    6.18 (v1.8)
//   v2.x, v3.0   fixed, without a PCIe link           no             APUs
//
// The leading fields of the tables up to the PCIe link, as laid out in the kernel's kgd_pp_interface.h.
// The layouts are those of a 64-bit kernel, where 64-bit fields are 8-byte aligned, whatever nvtop is built for. Only
// v1.0 differs on a 32-bit x86 kernel, which aligns them to 4 bytes.
#define AMDGPU_METRICS_U64 uint64_t __attribute__((aligned(8)))
#define AMDGPU_METRICS_U64_X86_32 uint64_t __attribute__((packed, aligned(4)))
struct amdgpu_metrics_table_header {
  uint16_t structure_size;
  uint8_t format_revision;
  uint8_t content_revision;
};

struct amdgpu_gpu_metrics_v1_0_head {
  struct amdgpu_metrics_table_header common_header;
  AMDGPU_METRICS_U64 system_clock_counter;
  uint16_t temperatures[6];
  uint16_t average_activities[3];
  uint16_t average_socket_power;
  uint32_t energy_accumulator;
  uint16_t average_clocks[7];
  uint16_t current_clocks[7];
  uint32_t throttle_status;
  uint16_t current_fan_speed;
  uint8_t pcie_link_width;
  uint8_t pcie_link_speed; // in 0.1 GT/s
};

// v1.0 on a 32-bit x86 kernel, a smaller table than on 64-bit kernels
struct amdgpu_gpu_metrics_v1_0_x86_32_head {
  struct amdgpu_metrics_table_header common_header;
  AMDGPU_METRICS_U64_X86_32 system_clock_counter;
  uint16_t temperatures[6];
  uint16_t average_activities[3];
  uint16_t average_socket_power;
  uint32_t energy_accumulator;
  uint16_t average_clocks[7];
  uint16_t current_clocks[7];
  uint32_t throttle_status;
  uint16_t current_fan_speed;
  uint8_t pcie_link_width;
  uint8_t pcie_link_speed; // in 0.1 GT/s
};

// Shared by v1.1 to v1.3, which only append fields
struct amdgpu_gpu_metrics_v1_1_head {
  struct amdgpu_metrics_table_header common_header;
  uint16_t temperatures[6];
  uint16_t average_activities[3];
  uint16_t average_socket_power;
  AMDGPU_METRICS_U64 energy_accumulator;
  AMDGPU_METRICS_U64 system_clock_counter;
  uint16_t average_clocks[7];
  uint16_t current_clocks[7];
  uint32_t throttle_status;
  uint16_t current_fan_speed;
  uint16_t pcie_link_width;
  uint16_t pcie_link_speed; // in 0.1 GT/s
};

// v1.5
struct amdgpu_gpu_metrics_v1_5_head {
  struct amdgpu_metrics_table_header common_header;
  uint16_t temperatures[3];
  uint16_t curr_socket_power;
  uint16_t average_activities[2];
  uint16_t vcn_activity[4];
  uint16_t jpeg_activity[32];
  AMDGPU_METRICS_U64 energy_accumulator;
  AMDGPU_METRICS_U64 system_clock_counter;
  uint32_t throttle_status;
  uint32_t gfxclk_lock_status;
  uint16_t pcie_link_width;
  uint16_t pcie_link_speed; // in 0.1 GT/s
};

// v1.7 and v1.8, which share their start
struct amdgpu_gpu_metrics_v1_7_head {
  struct amdgpu_metrics_table_header common_header;
  uint16_t temperatures[3];
  uint16_t curr_socket_power;
  uint16_t average_activities[2];
  AMDGPU_METRICS_U64 mem_max_bandwidth;
  AMDGPU_METRICS_U64 energy_accumulator;
  AMDGPU_METRICS_U64 system_clock_counter;
  uint32_t residencies[6];
  uint32_t gfxclk_lock_status;
  uint16_t pcie_link_width;
  uint16_t pcie_link_speed; // in 0.1 GT/s
};

// Decodes the current PCIe link from the gpu_metrics table of the amdgpu driver, the speed in the GT/s units of
// the sysfs link attributes.
bool amdgpu_gpu_metrics_pcie_link(const void *metrics, size_t size, nvtop_pcie_link *link);

#endif // NVTOP_EXTRACT_GPUINFO_AMDGPU_METRICS_H__
