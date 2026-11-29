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
//   v1.9 and on  stream of attributes                 yes            MI300 since Linux 6.19
//   v2.0         fixed, without a PCIe link           no             no driver found
//   v2.1 - v2.4  fixed, sharing their start, without  no             Renoir, Van Gogh, Rembrandt, Mendocino, Phoenix
//                a PCIe link
//   v3.0         fixed, without a PCIe link           no             Strix Point, Krackan, Strix Halo and later
//
// The utilization of the video engines is decoded from v1.1 to v1.3 and v2.1, as a single value for the whole video
// block, and per engine from v1.5, v1.7, v1.8 and v1.9 on. That of v3.0 is not: its unit depends on the driver
// and the kernel version. The PCIe bandwidth, not split by direction, is decoded from v1.5, v1.7, v1.8 and v1.9 on.
// The SoC and video clocks are decoded from every revision that has them: v1.0 to v1.3, v1.5, v1.7, v1.8, v1.9 on,
// v2.1 to v2.4 and v3.0. The fabric clock is decoded from v3.0 only: most APUs of v2.1 to v2.4 hold the memory clock
// in its place.
// The power of the graphics block alone, on APUs, is decoded from v3.0: the graphics power of v2.1 to v2.4 is the one
// of a rail the CPU cores share.
// So is the DRAM throughput of the APUs, for the whole SoC.
// So are the utilization, power and clock of their NPU.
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

// The instantaneous PCIe bandwidth, in GB/s, past the leading fields
#define AMDGPU_METRICS_V1_5_PCIE_BANDWIDTH_INST 136
#define AMDGPU_METRICS_V1_7_PCIE_BANDWIDTH_INST 96 // v1.8 as well, as laid out in a 64-bit kernel

// The current SoC and video clocks of v1.5, v1.7 and v1.8, one per die or engine, in MHz
#define AMDGPU_METRICS_V1_5_CURRENT_SOCCLK 328 // 4 instances, followed by those of VCLK and DCLK
#define AMDGPU_METRICS_V1_7_CURRENT_SOCCLK 312 // v1.8 as well, as laid out in a 64-bit kernel
#define AMDGPU_METRICS_CLOCK_INSTANCES 4

// The per-partition statistics of v1.7 and v1.8, at the end of their tables, as laid out in a 64-bit kernel
#define AMDGPU_METRICS_V1_7_SIZE 2208
#define AMDGPU_METRICS_V1_8_SIZE 3872
#define AMDGPU_METRICS_V1_7_XCP_STATS 344 // v1.8 as well
#define AMDGPU_METRICS_V1_7_XCP_STRIDE 232
#define AMDGPU_METRICS_V1_8_XCP_STRIDE 440
#define AMDGPU_METRICS_V1_7_XCP_VCN_BUSY 96 // In each partition
#define AMDGPU_METRICS_V1_8_XCP_VCN_BUSY 112
#define AMDGPU_METRICS_XCP_COUNT 8
#define AMDGPU_METRICS_XCP_VCN_COUNT 4

// v2.1 to v2.4, up to the current clocks
struct amdgpu_gpu_metrics_v2_1_head {
  struct amdgpu_metrics_table_header common_header;
  uint16_t temperature_gfx;
  uint16_t temperature_soc;
  uint16_t temperature_core[8];
  uint16_t temperature_l3[2];
  uint16_t average_gfx_activity;
  uint16_t average_mm_activity; // UVD or VCN, in hundredths of a percent
  AMDGPU_METRICS_U64 system_clock_counter;
  uint16_t average_powers[12];
  uint16_t average_clocks[6];
  uint16_t current_gfxclk;
  uint16_t current_socclk;
  uint16_t current_uclk;
  uint16_t current_fclk;
  uint16_t current_vclk;
  uint16_t current_dclk;
};

// v3.0, up to the average clocks
struct amdgpu_gpu_metrics_v3_0_head {
  struct amdgpu_metrics_table_header common_header;
  uint16_t temperature_gfx;
  uint16_t temperature_soc;
  uint16_t temperature_core[16];
  uint16_t temperature_skin;
  uint16_t average_gfx_activity;
  uint16_t average_vcn_activity;    // In a unit that depends on the driver and the kernel version
  uint16_t average_ipu_activity[8]; // Per NPU column, in %
  uint16_t average_core_c0_activity[16];
  uint16_t average_dram_reads; // MB/s
  uint16_t average_dram_writes;
  uint16_t average_ipu_reads;
  uint16_t average_ipu_writes;
  AMDGPU_METRICS_U64 system_clock_counter;
  uint32_t average_socket_power; // mW
  uint16_t average_ipu_power;
  uint32_t average_apu_power;
  uint32_t average_gfx_power;
  uint32_t average_dgpu_power;
  uint32_t average_all_core_power;
  uint16_t average_core_power[16];
  uint16_t average_sys_power;
  uint16_t stapm_power_limit;
  uint16_t current_stapm_power_limit;
  uint16_t average_gfxclk_frequency; // MHz
  uint16_t average_socclk_frequency;
  uint16_t average_vpeclk_frequency;
  uint16_t average_ipuclk_frequency;
  uint16_t average_fclk_frequency;
  uint16_t average_vclk_frequency;
  uint16_t average_uclk_frequency;
};

// From v1.9, the table is a packed stream of attributes after the header and a 32-bit attribute count. Each one is
// a 64-bit encoding of its unit, type, ID and instance count, followed by the values of its instances.
#define AMDGPU_METRICS_ATTR_UNIT(encoding) (((encoding) >> 24) & 0xff)
#define AMDGPU_METRICS_ATTR_TYPE(encoding) (((encoding) >> 20) & 0xf)
#define AMDGPU_METRICS_ATTR_ID(encoding) (((encoding) >> 10) & 0x3ff)
#define AMDGPU_METRICS_ATTR_INSTANCES(encoding) ((encoding) & 0x3ff)
#define AMDGPU_METRICS_ENCODE_ATTR(unit, type, id, instances)                                                          \
  (((uint64_t)(unit) << 24) | ((uint64_t)(type) << 20) | ((uint64_t)(id) << 10) | (instances))

// The kernel numbers attributes, types and units by their position in its enums
enum {
  AMDGPU_METRICS_ATTR_ID_PCIE_LINK_WIDTH = 16,
  AMDGPU_METRICS_ATTR_ID_PCIE_LINK_SPEED = 17,
  AMDGPU_METRICS_ATTR_ID_PCIE_BANDWIDTH_INST = 23,
  AMDGPU_METRICS_ATTR_ID_CURRENT_SOCCLK = 34,
  AMDGPU_METRICS_ATTR_ID_CURRENT_VCLK0 = 35,
  AMDGPU_METRICS_ATTR_ID_CURRENT_DCLK0 = 36,
  AMDGPU_METRICS_ATTR_ID_VCN_BUSY = 42,
};
enum {
  AMDGPU_METRICS_TYPE_U8,
  AMDGPU_METRICS_TYPE_S8,
  AMDGPU_METRICS_TYPE_U16,
  AMDGPU_METRICS_TYPE_S16,
  AMDGPU_METRICS_TYPE_U32,
  AMDGPU_METRICS_TYPE_S32,
  AMDGPU_METRICS_TYPE_U64,
  AMDGPU_METRICS_TYPE_S64,
  AMDGPU_METRICS_TYPE_MAX,
};
enum {
  AMDGPU_METRICS_UNIT_NONE = 0,
  AMDGPU_METRICS_UNIT_CLOCK_1 = 1, // MHz
  AMDGPU_METRICS_UNIT_SPEED_1 = 6, // GT/s
  AMDGPU_METRICS_UNIT_SPEED_2 = 7, // 0.1 GT/s
  AMDGPU_METRICS_UNIT_BW_1 = 8,    // GB/s
  AMDGPU_METRICS_UNIT_PERCENT = 10,
};

// Decodes the current PCIe link from the gpu_metrics table of the amdgpu driver, the speed in the GT/s units of
// the sysfs link attributes.
bool amdgpu_gpu_metrics_pcie_link(const void *metrics, size_t size, nvtop_pcie_link *link);

// The utilization of the video engines (VCN) of the whole device, in %. Engines the firmware does not report are left
// out; v1.1 to v1.3 report a single value for the whole video block.
struct amdgpu_metrics_engine_activity {
  unsigned average;
  unsigned busiest;
  unsigned engines;
};

// Decodes the utilization of the video engines from the gpu_metrics table
bool amdgpu_gpu_metrics_video_activity(const void *metrics, size_t size,
                                       struct amdgpu_metrics_engine_activity *activity);

// The clock domains reported besides the graphics and memory ones
enum amdgpu_metrics_clock {
  AMDGPU_METRICS_CLOCK_SOC,
  AMDGPU_METRICS_CLOCK_FABRIC,
  AMDGPU_METRICS_CLOCK_VIDEO0, // VCLK and DCLK of the first video engine
  AMDGPU_METRICS_CLOCK_DECODE0,
  AMDGPU_METRICS_CLOCK_VIDEO1, // Of the second one
  AMDGPU_METRICS_CLOCK_DECODE1,
  AMDGPU_METRICS_CLOCK_VPE, // Video processing engine
  AMDGPU_METRICS_CLOCK_COUNT,
};

// Decodes the clocks of the domains above from the gpu_metrics table, in MHz, 0 for those it does not report. Fails
// when it reports none.
bool amdgpu_gpu_metrics_clocks(const void *metrics, size_t size, unsigned clocks[AMDGPU_METRICS_CLOCK_COUNT]);

// Decodes the power of the graphics block of an APU from the gpu_metrics table, in mW
bool amdgpu_gpu_metrics_gfx_power(const void *metrics, size_t size, unsigned *milliwatts);

// Decodes the DRAM read and write throughput of an APU from the gpu_metrics table, for the whole SoC, in MB/s
bool amdgpu_gpu_metrics_dram_throughput(const void *metrics, size_t size, unsigned *reads, unsigned *writes);

// The NPU of an APU, whose firmware reports it in the gpu_metrics table of the graphics block
struct amdgpu_metrics_npu {
  bool activity_valid, power_valid, clock_valid;
  struct amdgpu_metrics_engine_activity activity; // Over its columns
  unsigned power;                                 // mW
  unsigned clock;                                 // MHz
};

// Decodes the NPU fields from the gpu_metrics table. Fails when it reports none.
bool amdgpu_gpu_metrics_npu(const void *metrics, size_t size, struct amdgpu_metrics_npu *npu);

// Decodes the instantaneous PCIe bandwidth of the device from the gpu_metrics table, in whole GB/s, as the driver
// rounds it. It is a single value: neither the driver nor the firmware headers say whether it sums both directions.
bool amdgpu_gpu_metrics_pcie_bandwidth(const void *metrics, size_t size, uint64_t *gigabytes_per_second);

#endif // NVTOP_EXTRACT_GPUINFO_AMDGPU_METRICS_H__
