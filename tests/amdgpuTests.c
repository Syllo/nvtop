/* SPDX-License-Identifier: GPL-3.0-or-later */

/* The gpu_metrics parsing of the amdgpu backend, checked without an AMD GPU. */
#include "nvtop/extract_gpuinfo_amdgpu_metrics.h"
#include "nvtop/extract_gpuinfo_common.h"
#include "nvtop/time.h"

#include <unistd.h>

static nvtop_time pm_test_now;
static unsigned pm_test_metrics_reads, pm_test_kfd_reads;
static int pm_test_suspend_on_clock = -1;
static bool pm_test_suspend_succeeded;
static bool pm_test_write(int directory, const char *attribute, const char *value);

static void pm_test_get_time(nvtop_time *now) {
  *now = pm_test_now;
  if (pm_test_suspend_on_clock >= 0) {
    pm_test_suspend_succeeded = pm_test_write(pm_test_suspend_on_clock, "power/runtime_status", "suspended\n");
    pm_test_suspend_on_clock = -1;
  }
}

static ssize_t pm_test_read_metrics(int fd, void *buffer, size_t count, off_t offset) {
  ++pm_test_metrics_reads;
  return pread(fd, buffer, count, offset);
}

static unsigned pm_test_occupancy;
static bool pm_test_kfd_known;

static bool pm_test_read_occupancy(const char *path, unsigned *occupancy) {
  (void)path;
  ++pm_test_kfd_reads;
  *occupancy = pm_test_occupancy;
  return pm_test_kfd_known;
}

#define AMDGPU_GET_TIME pm_test_get_time
#define AMDGPU_READ_METRICS pm_test_read_metrics
#define AMDGPU_READ_KFD_OCCUPANCY pm_test_read_occupancy
#define AMDGPU_KFD_PATH_EXISTS(path) ((void)(path), pm_test_kfd_known)
#include "../src/extract_gpuinfo_amdgpu.c"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define CHECK(condition)                                                                                               \
  do {                                                                                                                 \
    if (!(condition)) {                                                                                                \
      fprintf(stderr, "%s:%d: %s\n", __FILE__, __LINE__, #condition);                                                  \
      return false;                                                                                                    \
    }                                                                                                                  \
  } while (0)

// The table sizes and PCIe link offsets of the kernel's kgd_pp_interface.h, independently of the structures of nvtop
#define V1_0_SIZE 80
#define V1_0_WIDTH 74
#define V1_0_SPEED 75
#define V1_0_X86_32_SIZE 72 // The table of a 32-bit x86 kernel
#define V1_0_X86_32_WIDTH 70
#define V1_0_X86_32_SPEED 71
#define V1_3_SIZE 120
#define V1_3_WIDTH 74
#define V1_3_SPEED 76
#define V1_5_SIZE 360
#define V1_5_WIDTH 112
#define V1_5_SPEED 114
#define V1_7_SIZE 2208
#define V1_8_SIZE 3872
#define V1_7_WIDTH 68 // v1.8 as well
#define V1_7_SPEED 70
// The video engine utilization fields, in %
#define V1_3_MM_ACTIVITY 20  // The whole video block, v1.1 and v1.2 as well
#define V1_5_VCN_ACTIVITY 16 // 4 engines
#define V1_7_XCP_STATS 344   // 8 partitions, v1.8 as well
#define V1_7_XCP_STRIDE 232
#define V1_8_XCP_STRIDE 440
#define V1_7_XCP_VCN_BUSY 96 // 4 engines in each partition
#define V1_8_XCP_VCN_BUSY 112
#define V1_7_X86_32_SIZE 2192 // The table of a 32-bit x86 kernel, laid out differently
// The current clocks, in MHz: SoC, then VCLK and DCLK of both video engines, 2 bytes apart from VCLK on
#define V1_0_SOCCLK 56
#define V1_0_X86_32_SOCCLK 52
#define V1_3_SOCCLK 56 // v1.1 and v1.2 as well
#define V1_3_VCLK0 60
// Of MI300, 4 instances of SoC, VCLK and DCLK clocks
#define V1_5_SOCCLK 328
#define V1_7_SOCCLK 312 // v1.8 as well
// The APU tables (formats 2 and 3)
#define V2_1_SIZE 120
#define V2_4_SIZE 168
#define V2_1_MM_ACTIVITY 30 // v2.2 to v2.4 as well
#define V3_0_SIZE 264
#define V3_0_VCN_ACTIVITY 44
#define V2_1_SOCCLK 78       // Then the memory, fabric, VCLK and DCLK clocks
#define V3_0_SOCCLK 176      // Then VPECLK, the NPU clock, fabric and VCLK
#define V3_0_GFX_POWER 124   // In mW, 4 bytes
#define V3_0_DRAM_READS 94   // Then the writes, in MB/s
#define V3_0_NPU_ACTIVITY 46 // 8 NPU columns
#define V3_0_NPU_POWER 116   // In mW
#define V3_0_NPU_CLOCK 180   // In MHz
// The kernel's attribute IDs and unit of the v1.9 current clocks
enum { ATTR_ID_CURRENT_SOCCLK = 34, ATTR_ID_CURRENT_VCLK0 = 35, ATTR_ID_CURRENT_DCLK0 = 36, UNIT_CLOCK_1 = 1 };
// The instantaneous PCIe bandwidth, in GB/s
#define V1_5_PCIE_BANDWIDTH_INST 136
#define V1_7_PCIE_BANDWIDTH_INST 96 // v1.8 as well
// The kernel's attribute IDs and units of the v1.9 video engine utilization and PCIe bandwidth
enum { ATTR_ID_PCIE_BANDWIDTH_INST = 23, ATTR_ID_VCN_BUSY = 42, UNIT_BW_1 = 8, UNIT_PERCENT = 10 };

static size_t metrics_table(unsigned char *table, uint16_t size, uint8_t content_revision) {
  memset(table, 0xff, size); // The kernel fills the fields the firmware does not report with all ones
  struct amdgpu_metrics_table_header header = {size, 1, content_revision};
  memcpy(table, &header, sizeof(header));
  return size;
}

static size_t metrics_v1_0(unsigned char *table, uint8_t width, uint8_t speed) {
  size_t size = metrics_table(table, V1_0_SIZE, 0);
  table[V1_0_WIDTH] = width;
  table[V1_0_SPEED] = speed;
  return size;
}

static size_t metrics_v1_3(unsigned char *table, uint16_t width, uint16_t speed) {
  size_t size = metrics_table(table, V1_3_SIZE, 3);
  memcpy(table + V1_3_WIDTH, &width, sizeof(width));
  memcpy(table + V1_3_SPEED, &speed, sizeof(speed));
  return size;
}

static size_t metrics_v1_5_to_v1_8_table(unsigned char *table, uint8_t content_revision, uint16_t width,
                                         uint16_t speed) {
  size_t width_offset, speed_offset, size;
  if (content_revision == 5) {
    size = metrics_table(table, V1_5_SIZE, 5);
    width_offset = V1_5_WIDTH;
    speed_offset = V1_5_SPEED;
  } else {
    size = metrics_table(table, content_revision == 7 ? V1_7_SIZE : V1_8_SIZE, content_revision);
    width_offset = V1_7_WIDTH;
    speed_offset = V1_7_SPEED;
  }
  memcpy(table + width_offset, &width, sizeof(width));
  memcpy(table + speed_offset, &speed, sizeof(speed));
  return size;
}

/* The v1.5, v1.7 and v1.8 tables, behind a Gen5 x16 link */
static bool metrics_v1_5_to_v1_8(void) {
  static unsigned char table[4096];
  nvtop_pcie_link link;
  const uint8_t revisions[] = {5, 7, 8};
  for (size_t i = 0; i < sizeof(revisions); ++i) {
    size_t size = metrics_v1_5_to_v1_8_table(table, revisions[i], 16, 320);
    CHECK(amdgpu_gpu_metrics_pcie_link(table, size, &link));
    CHECK(link.width == 16 && link.speed == 32);
    CHECK(!amdgpu_gpu_metrics_pcie_link(table, size - 1, &link));
    // SR-IOV virtual functions without the link in the firmware metrics
    CHECK(!amdgpu_gpu_metrics_pcie_link(table, metrics_v1_5_to_v1_8_table(table, revisions[i], 0xffff, 0xffff), &link));
  }
  return true;
}

/* A Radeon RX 7900 XTX passed through to a virtual machine, behind a Gen3 x16 host link. */
static bool metrics_navi31_passthrough(void) {
  unsigned char table[256];
  nvtop_pcie_link link;
  size_t size = metrics_v1_3(table, 16, 80);
  CHECK(amdgpu_gpu_metrics_pcie_link(table, size, &link));
  CHECK(link.width == 16 && link.speed == 8);
  CHECK(nvtop_pcie_gen_from_link_speed(link.speed) == 3);
  return true;
}

static bool metrics_speeds(void) {
  static const struct {
    uint16_t metrics_speed;
    unsigned sysfs_speed, gen;
  } speeds[] = {{25, 2, 1}, {50, 5, 2}, {80, 8, 3}, {160, 16, 4}, {320, 32, 5}, {640, 64, 6}};
  unsigned char table[256];
  nvtop_pcie_link link;
  for (size_t i = 0; i < sizeof(speeds) / sizeof(speeds[0]); ++i) {
    CHECK(amdgpu_gpu_metrics_pcie_link(table, metrics_v1_3(table, 8, speeds[i].metrics_speed), &link));
    CHECK(link.speed == speeds[i].sysfs_speed && link.width == 8);
    CHECK(nvtop_pcie_gen_from_link_speed(link.speed) == speeds[i].gen);
  }
  return true;
}

/* Vega 20 uses the v1.0 table, with 8-bit fields. */
static bool metrics_v1_0_layout(void) {
  unsigned char table[256];
  nvtop_pcie_link link;
  CHECK(amdgpu_gpu_metrics_pcie_link(table, metrics_v1_0(table, 16, 160), &link));
  CHECK(link.width == 16 && link.speed == 16);
  return true;
}

/* The v1.0 table of a 32-bit x86 kernel, where 64-bit fields are 4-byte aligned */
static bool metrics_v1_0_x86_32_layout(void) {
  unsigned char table[256];
  nvtop_pcie_link link;
  size_t size = metrics_table(table, V1_0_X86_32_SIZE, 0);
  table[V1_0_X86_32_WIDTH] = 8;
  table[V1_0_X86_32_SPEED] = 80;
  CHECK(amdgpu_gpu_metrics_pcie_link(table, size, &link));
  CHECK(link.width == 8 && link.speed == 8);
  CHECK(!amdgpu_gpu_metrics_pcie_link(table, size - 1, &link));
  CHECK(!amdgpu_gpu_metrics_pcie_link(table, metrics_table(table, V1_0_X86_32_SIZE, 0), &link));
  return true;
}

static bool metrics_unreported(void) {
  unsigned char table[256];
  nvtop_pcie_link link;
  CHECK(!amdgpu_gpu_metrics_pcie_link(table, metrics_table(table, V1_3_SIZE, 3), &link));
  CHECK(!amdgpu_gpu_metrics_pcie_link(table, metrics_table(table, V1_0_SIZE, 0), &link));
  // Some kernels stored the PCIe generation rather than the speed
  CHECK(!amdgpu_gpu_metrics_pcie_link(table, metrics_v1_3(table, 16, 4), &link));
  CHECK(!amdgpu_gpu_metrics_pcie_link(table, metrics_v1_3(table, 0, 160), &link));
  CHECK(!amdgpu_gpu_metrics_pcie_link(table, metrics_v1_3(table, 6, 160), &link));
  return true;
}

static bool metrics_other_tables(void) {
  unsigned char table[256];
  nvtop_pcie_link link;
  size_t size = metrics_v1_3(table, 16, 160);
  // v1.4 and v1.6 lay the table out differently, v2.x are APU tables without a PCIe link
  table[offsetof(struct amdgpu_metrics_table_header, content_revision)] = 4;
  CHECK(!amdgpu_gpu_metrics_pcie_link(table, size, &link));
  table[offsetof(struct amdgpu_metrics_table_header, content_revision)] = 6;
  CHECK(!amdgpu_gpu_metrics_pcie_link(table, size, &link));
  table[offsetof(struct amdgpu_metrics_table_header, content_revision)] = 3;
  table[offsetof(struct amdgpu_metrics_table_header, format_revision)] = 2;
  CHECK(!amdgpu_gpu_metrics_pcie_link(table, size, &link));
  return true;
}

static bool metrics_truncated(void) {
  unsigned char table[256];
  nvtop_pcie_link link;
  size_t size = metrics_v1_3(table, 16, 160);
  CHECK(!amdgpu_gpu_metrics_pcie_link(table, size - 1, &link));
  CHECK(!amdgpu_gpu_metrics_pcie_link(table, 2, &link));
  // A table shorter than the fields it should hold
  struct amdgpu_metrics_table_header header = {sizeof(struct amdgpu_gpu_metrics_v1_1_head) - 1, 1, 3};
  memcpy(table, &header, sizeof(header));
  CHECK(!amdgpu_gpu_metrics_pcie_link(table, size, &link));
  return true;
}

// A v1.9 attribute stream, starting as the kernel ones do: scalars, an array, then the PCIe link
struct metrics_stream {
  unsigned char table[512];
  size_t size;
  int32_t attr_count;
};

static void stream_begin(struct metrics_stream *stream) {
  memset(stream, 0, sizeof(*stream));
  stream->size = sizeof(struct amdgpu_metrics_table_header) + sizeof(int32_t);
}

static void stream_attr(struct metrics_stream *stream, unsigned unit, unsigned type, unsigned id, unsigned instances,
                        uint64_t value) {
  uint64_t encoding = AMDGPU_METRICS_ENCODE_ATTR(unit, type, id, instances);
  memcpy(stream->table + stream->size, &encoding, sizeof(encoding));
  stream->size += sizeof(encoding);
  // The kernel writes the values in the byte order of the host, at the size of their type
  uint8_t u8 = value;
  uint16_t u16 = value;
  uint32_t u32 = value;
  const void *typed_value = type / 2 == 0   ? (const void *)&u8
                            : type / 2 == 1 ? (const void *)&u16
                            : type / 2 == 2 ? (const void *)&u32
                                            : (const void *)&value;
  size_t type_size = (size_t)1 << (type / 2);
  for (unsigned i = 0; i < instances; ++i) {
    memcpy(stream->table + stream->size, typed_value, type_size);
    stream->size += type_size;
  }
  stream->attr_count++;
}

static void stream_u16_array(struct metrics_stream *stream, unsigned unit, unsigned id, const uint16_t *values,
                             unsigned count) {
  uint64_t encoding = AMDGPU_METRICS_ENCODE_ATTR(unit, AMDGPU_METRICS_TYPE_U16, id, count);
  memcpy(stream->table + stream->size, &encoding, sizeof(encoding));
  stream->size += sizeof(encoding);
  memcpy(stream->table + stream->size, values, count * sizeof(*values));
  stream->size += count * sizeof(*values);
  stream->attr_count++;
}

static size_t stream_end(struct metrics_stream *stream) {
  struct amdgpu_metrics_table_header header = {stream->size, 1, 9};
  memcpy(stream->table, &header, sizeof(header));
  memcpy(stream->table + sizeof(header), &stream->attr_count, sizeof(stream->attr_count));
  return stream->size;
}

enum { TEMPERATURE_HOTSPOT = 0, ENERGY_ACCUMULATOR = 7, UNIT_TEMP_1 = 2 };

static size_t typical_stream(struct metrics_stream *stream, unsigned speed_unit, uint16_t width, uint16_t speed) {
  stream_begin(stream);
  stream_attr(stream, UNIT_TEMP_1, AMDGPU_METRICS_TYPE_U16, TEMPERATURE_HOTSPOT, 1, 45);
  stream_attr(stream, AMDGPU_METRICS_UNIT_NONE, AMDGPU_METRICS_TYPE_U64, ENERGY_ACCUMULATOR, 8, 123456789);
  stream_attr(stream, AMDGPU_METRICS_UNIT_NONE, AMDGPU_METRICS_TYPE_U16, AMDGPU_METRICS_ATTR_ID_PCIE_LINK_WIDTH, 1,
              width);
  stream_attr(stream, speed_unit, AMDGPU_METRICS_TYPE_U16, AMDGPU_METRICS_ATTR_ID_PCIE_LINK_SPEED, 1, speed);
  return stream_end(stream);
}

static bool metrics_v1_9_stream(void) {
  struct metrics_stream stream;
  nvtop_pcie_link link;
  CHECK(
      amdgpu_gpu_metrics_pcie_link(stream.table, typical_stream(&stream, AMDGPU_METRICS_UNIT_SPEED_2, 16, 320), &link));
  CHECK(link.width == 16 && link.speed == 32);
  CHECK(
      amdgpu_gpu_metrics_pcie_link(stream.table, typical_stream(&stream, AMDGPU_METRICS_UNIT_SPEED_1, 16, 16), &link));
  CHECK(link.width == 16 && link.speed == 16);
  // The attributes may come in any order
  stream_begin(&stream);
  stream_attr(&stream, AMDGPU_METRICS_UNIT_SPEED_2, AMDGPU_METRICS_TYPE_U32, AMDGPU_METRICS_ATTR_ID_PCIE_LINK_SPEED, 1,
              80);
  stream_attr(&stream, UNIT_TEMP_1, AMDGPU_METRICS_TYPE_S16, TEMPERATURE_HOTSPOT, 0, 0);
  stream_attr(&stream, AMDGPU_METRICS_UNIT_NONE, AMDGPU_METRICS_TYPE_U8, AMDGPU_METRICS_ATTR_ID_PCIE_LINK_WIDTH, 1, 4);
  CHECK(amdgpu_gpu_metrics_pcie_link(stream.table, stream_end(&stream), &link));
  CHECK(link.width == 4 && link.speed == 8);
  return true;
}

static bool metrics_v1_9_unreported(void) {
  struct metrics_stream stream;
  nvtop_pcie_link link;
  // The kernel leaves the link at all ones when the firmware does not report it, as for SR-IOV virtual functions
  CHECK(!amdgpu_gpu_metrics_pcie_link(stream.table,
                                      typical_stream(&stream, AMDGPU_METRICS_UNIT_SPEED_2, 0xffff, 0xffff), &link));
  // A speed in an unknown unit
  CHECK(!amdgpu_gpu_metrics_pcie_link(stream.table, typical_stream(&stream, UNIT_TEMP_1, 16, 320), &link));
  // No speed at all
  stream_begin(&stream);
  stream_attr(&stream, AMDGPU_METRICS_UNIT_NONE, AMDGPU_METRICS_TYPE_U16, AMDGPU_METRICS_ATTR_ID_PCIE_LINK_WIDTH, 1,
              16);
  CHECK(!amdgpu_gpu_metrics_pcie_link(stream.table, stream_end(&stream), &link));
  return true;
}

static bool metrics_v1_9_malformed(void) {
  struct metrics_stream stream;
  nvtop_pcie_link link;
  size_t size = typical_stream(&stream, AMDGPU_METRICS_UNIT_SPEED_2, 16, 320);
  // The table is cut in the speed value
  struct amdgpu_metrics_table_header header = {size - 1, 1, 9};
  memcpy(stream.table, &header, sizeof(header));
  CHECK(!amdgpu_gpu_metrics_pcie_link(stream.table, size, &link));
  // More attributes than the table holds
  stream_begin(&stream);
  stream_attr(&stream, UNIT_TEMP_1, AMDGPU_METRICS_TYPE_U16, TEMPERATURE_HOTSPOT, 1, 45);
  stream.attr_count = 3;
  CHECK(!amdgpu_gpu_metrics_pcie_link(stream.table, stream_end(&stream), &link));
  // An unknown type, whose size cannot be skipped
  stream_begin(&stream);
  stream_attr(&stream, UNIT_TEMP_1, AMDGPU_METRICS_TYPE_U16, TEMPERATURE_HOTSPOT, 1, 45);
  uint64_t encoding = AMDGPU_METRICS_ENCODE_ATTR(0, AMDGPU_METRICS_TYPE_MAX, TEMPERATURE_HOTSPOT, 1);
  memcpy(stream.table + sizeof(header) + sizeof(int32_t), &encoding, sizeof(encoding));
  stream_attr(&stream, AMDGPU_METRICS_UNIT_NONE, AMDGPU_METRICS_TYPE_U16, AMDGPU_METRICS_ATTR_ID_PCIE_LINK_WIDTH, 1,
              16);
  stream_attr(&stream, AMDGPU_METRICS_UNIT_SPEED_2, AMDGPU_METRICS_TYPE_U16, AMDGPU_METRICS_ATTR_ID_PCIE_LINK_SPEED, 1,
              320);
  CHECK(!amdgpu_gpu_metrics_pcie_link(stream.table, stream_end(&stream), &link));
  return true;
}

static void put_u16(unsigned char *table, size_t offset, uint16_t value) {
  memcpy(table + offset, &value, sizeof(value));
}

/* An RX 7900 XTX reports the busier of its two video engines, for the whole video block */
static bool metrics_video_v1_3(void) {
  unsigned char table[256];
  struct amdgpu_metrics_engine_activity activity;
  size_t size = metrics_table(table, V1_3_SIZE, 3);
  CHECK(!amdgpu_gpu_metrics_video_activity(table, size, &activity)); // Not reported
  put_u16(table, V1_3_MM_ACTIVITY, 37);
  CHECK(amdgpu_gpu_metrics_video_activity(table, size, &activity));
  CHECK(activity.average == 37 && activity.busiest == 37 && activity.engines == 1);
  put_u16(table, V1_3_MM_ACTIVITY, 101);
  CHECK(!amdgpu_gpu_metrics_video_activity(table, size, &activity));
  CHECK(!amdgpu_gpu_metrics_video_activity(table, V1_3_MM_ACTIVITY + 1, &activity)); // Truncated
  // v1.0 has no video engine utilization that nvtop uses
  CHECK(!amdgpu_gpu_metrics_video_activity(table, metrics_v1_0(table, 16, 160), &activity));
  return true;
}

/* Per engine tables, with the engines the firmware does not report left at all ones */
static bool metrics_video_v1_5(void) {
  unsigned char table[512];
  struct amdgpu_metrics_engine_activity activity;
  size_t size = metrics_table(table, V1_5_SIZE, 5);
  CHECK(!amdgpu_gpu_metrics_video_activity(table, size, &activity)); // No engine reported
  put_u16(table, V1_5_VCN_ACTIVITY, 10);
  put_u16(table, V1_5_VCN_ACTIVITY + 2, 91);
  CHECK(amdgpu_gpu_metrics_video_activity(table, size, &activity));
  CHECK(activity.average == 51 && activity.busiest == 91 && activity.engines == 2);
  // A table cut before the PCIe link, past the engines
  metrics_table(table, V1_5_WIDTH, 5);
  put_u16(table, V1_5_VCN_ACTIVITY, 10);
  CHECK(!amdgpu_gpu_metrics_video_activity(table, V1_5_WIDTH, &activity));
  return true;
}

static bool metrics_video_v1_7_v1_8(void) {
  static unsigned char table[4096];
  struct amdgpu_metrics_engine_activity activity;
  const struct {
    uint8_t revision;
    uint16_t size;
    size_t stride, vcn_busy;
  } tables[] = {{7, V1_7_SIZE, V1_7_XCP_STRIDE, V1_7_XCP_VCN_BUSY}, {8, V1_8_SIZE, V1_8_XCP_STRIDE, V1_8_XCP_VCN_BUSY}};
  for (size_t i = 0; i < sizeof(tables) / sizeof(*tables); ++i) {
    size_t size = metrics_table(table, tables[i].size, tables[i].revision);
    CHECK(!amdgpu_gpu_metrics_video_activity(table, size, &activity));
    // The first engine of the first partition, and the last one of the last partition
    put_u16(table, V1_7_XCP_STATS + tables[i].vcn_busy, 20);
    put_u16(table, V1_7_XCP_STATS + 7 * tables[i].stride + tables[i].vcn_busy + 3 * sizeof(uint16_t), 60);
    CHECK(amdgpu_gpu_metrics_video_activity(table, size, &activity));
    CHECK(activity.average == 40 && activity.busiest == 60 && activity.engines == 2);
  }
  // A 32-bit kernel lays out the partitions differently
  metrics_table(table, V1_7_X86_32_SIZE, 7);
  put_u16(table, V1_7_XCP_STATS + V1_7_XCP_VCN_BUSY, 20);
  CHECK(!amdgpu_gpu_metrics_video_activity(table, V1_7_X86_32_SIZE, &activity));
  return true;
}

static bool metrics_video_v1_9(void) {
  struct metrics_stream stream;
  struct amdgpu_metrics_engine_activity activity;
  const uint16_t vcn_busy[] = {100, 0, 0xffff, 0xffff};
  typical_stream(&stream, AMDGPU_METRICS_UNIT_SPEED_2, 16, 320);
  stream_u16_array(&stream, UNIT_PERCENT, ATTR_ID_VCN_BUSY, vcn_busy, 4);
  CHECK(amdgpu_gpu_metrics_video_activity(stream.table, stream_end(&stream), &activity));
  CHECK(activity.average == 50 && activity.busiest == 100 && activity.engines == 2);
  // In another unit, or missing
  typical_stream(&stream, AMDGPU_METRICS_UNIT_SPEED_2, 16, 320);
  stream_u16_array(&stream, UNIT_TEMP_1, ATTR_ID_VCN_BUSY, vcn_busy, 4);
  CHECK(!amdgpu_gpu_metrics_video_activity(stream.table, stream_end(&stream), &activity));
  CHECK(!amdgpu_gpu_metrics_video_activity(stream.table, typical_stream(&stream, AMDGPU_METRICS_UNIT_SPEED_2, 16, 320),
                                           &activity));
  return true;
}

static void put_u64(unsigned char *table, size_t offset, uint64_t value) {
  memcpy(table + offset, &value, sizeof(value));
}

static bool metrics_pcie_bandwidth_fixed(void) {
  static unsigned char table[4096];
  uint64_t bandwidth;
  const struct {
    uint8_t revision;
    uint16_t size;
    size_t offset;
  } tables[] = {{5, V1_5_SIZE, V1_5_PCIE_BANDWIDTH_INST},
                {7, V1_7_SIZE, V1_7_PCIE_BANDWIDTH_INST},
                {8, V1_8_SIZE, V1_7_PCIE_BANDWIDTH_INST}};
  for (size_t i = 0; i < sizeof(tables) / sizeof(*tables); ++i) {
    size_t size = metrics_table(table, tables[i].size, tables[i].revision);
    CHECK(!amdgpu_gpu_metrics_pcie_bandwidth(table, size, &bandwidth)); // Not reported
    put_u64(table, tables[i].offset, 12);
    CHECK(amdgpu_gpu_metrics_pcie_bandwidth(table, size, &bandwidth));
    CHECK(bandwidth == 12);
    put_u64(table, tables[i].offset, 0);
    CHECK(amdgpu_gpu_metrics_pcie_bandwidth(table, size, &bandwidth) && bandwidth == 0);
  }
  // Beyond what a PCIe link carries
  size_t size = metrics_table(table, V1_5_SIZE, 5);
  put_u64(table, V1_5_PCIE_BANDWIDTH_INST, 1024);
  CHECK(amdgpu_gpu_metrics_pcie_bandwidth(table, size, &bandwidth) && bandwidth == 1024);
  put_u64(table, V1_5_PCIE_BANDWIDTH_INST, 1025);
  CHECK(!amdgpu_gpu_metrics_pcie_bandwidth(table, size, &bandwidth));
  // A table cut in the bandwidth
  metrics_table(table, V1_5_PCIE_BANDWIDTH_INST + 4, 5);
  CHECK(!amdgpu_gpu_metrics_pcie_bandwidth(table, V1_5_PCIE_BANDWIDTH_INST + 4, &bandwidth));
  // A 32-bit kernel lays out v1.7 differently, and the dGPU tables do not have it
  metrics_table(table, V1_7_X86_32_SIZE, 7);
  put_u64(table, V1_7_PCIE_BANDWIDTH_INST, 12);
  CHECK(!amdgpu_gpu_metrics_pcie_bandwidth(table, V1_7_X86_32_SIZE, &bandwidth));
  CHECK(!amdgpu_gpu_metrics_pcie_bandwidth(table, metrics_v1_3(table, 16, 160), &bandwidth));
  return true;
}

static bool metrics_pcie_bandwidth_v1_9(void) {
  struct metrics_stream stream;
  uint64_t bandwidth;
  typical_stream(&stream, AMDGPU_METRICS_UNIT_SPEED_2, 16, 320);
  stream_attr(&stream, UNIT_BW_1, AMDGPU_METRICS_TYPE_U64, ATTR_ID_PCIE_BANDWIDTH_INST, 1, 40);
  CHECK(amdgpu_gpu_metrics_pcie_bandwidth(stream.table, stream_end(&stream), &bandwidth));
  CHECK(bandwidth == 40);
  typical_stream(&stream, AMDGPU_METRICS_UNIT_SPEED_2, 16, 320);
  stream_attr(&stream, UNIT_BW_1, AMDGPU_METRICS_TYPE_U64, ATTR_ID_PCIE_BANDWIDTH_INST, 1, UINT64_MAX);
  CHECK(!amdgpu_gpu_metrics_pcie_bandwidth(stream.table, stream_end(&stream), &bandwidth)); // Not reported
  typical_stream(&stream, AMDGPU_METRICS_UNIT_SPEED_2, 16, 320);
  stream_attr(&stream, UNIT_PERCENT, AMDGPU_METRICS_TYPE_U64, ATTR_ID_PCIE_BANDWIDTH_INST, 1, 40);
  CHECK(!amdgpu_gpu_metrics_pcie_bandwidth(stream.table, stream_end(&stream), &bandwidth)); // Another unit
  return true;
}

static size_t apu_table(unsigned char *table, uint16_t size, uint8_t format_revision, uint8_t content_revision) {
  memset(table, 0xff, size);
  struct amdgpu_metrics_table_header header = {size, format_revision, content_revision};
  memcpy(table, &header, sizeof(header));
  return size;
}

/* Phoenix reports v2.1, with a single value for the whole video block, in hundredths of a percent */
static bool metrics_video_apu(void) {
  unsigned char table[512];
  struct amdgpu_metrics_engine_activity activity;
  const struct {
    uint16_t size;
    uint8_t format, content;
    size_t offset;
  } tables[] = {{V2_1_SIZE, 2, 1, V2_1_MM_ACTIVITY}};
  for (size_t i = 0; i < sizeof(tables) / sizeof(*tables); ++i) {
    size_t size = apu_table(table, tables[i].size, tables[i].format, tables[i].content);
    CHECK(!amdgpu_gpu_metrics_video_activity(table, size, &activity)); // Not reported
    put_u16(table, tables[i].offset, 6449);
    CHECK(amdgpu_gpu_metrics_video_activity(table, size, &activity));
    CHECK(activity.average == 64 && activity.busiest == 64 && activity.engines == 1);
    put_u16(table, tables[i].offset, 50); // 0.5%
    CHECK(amdgpu_gpu_metrics_video_activity(table, size, &activity) && activity.average == 1);
    put_u16(table, tables[i].offset, 10000);
    CHECK(amdgpu_gpu_metrics_video_activity(table, size, &activity) && activity.average == 100);
    put_u16(table, tables[i].offset, 10001);
    CHECK(!amdgpu_gpu_metrics_video_activity(table, size, &activity));
    // The APU tables have no PCIe link or bandwidth
    nvtop_pcie_link link;
    uint64_t bandwidth;
    CHECK(!amdgpu_gpu_metrics_pcie_link(table, size, &link));
    CHECK(!amdgpu_gpu_metrics_pcie_bandwidth(table, size, &bandwidth));
  }
  // v2.2 to v2.4, which are not needed, v2.0, laid out differently, and unknown formats
  for (uint8_t content = 2; content <= 4; ++content) {
    apu_table(table, V2_4_SIZE, 2, content);
    put_u16(table, V2_1_MM_ACTIVITY, 6400);
    CHECK(!amdgpu_gpu_metrics_video_activity(table, V2_4_SIZE, &activity));
  }
  apu_table(table, V2_1_SIZE, 2, 0);
  put_u16(table, V2_1_MM_ACTIVITY, 6400);
  CHECK(!amdgpu_gpu_metrics_video_activity(table, V2_1_SIZE, &activity));
  apu_table(table, V3_0_SIZE, 4, 0);
  put_u16(table, V3_0_VCN_ACTIVITY, 6400);
  CHECK(!amdgpu_gpu_metrics_video_activity(table, V3_0_SIZE, &activity));
  // v3.0, whose unit depends on the driver and the kernel version
  apu_table(table, V3_0_SIZE, 3, 0);
  put_u16(table, V3_0_VCN_ACTIVITY, 6400);
  CHECK(!amdgpu_gpu_metrics_video_activity(table, V3_0_SIZE, &activity));
  return true;
}

static bool clocks_are(const unsigned clocks[AMDGPU_METRICS_CLOCK_COUNT], unsigned soc, unsigned fabric, unsigned vclk0,
                       unsigned dclk0, unsigned vclk1, unsigned dclk1, unsigned vpe) {
  return clocks[AMDGPU_METRICS_CLOCK_SOC] == soc && clocks[AMDGPU_METRICS_CLOCK_FABRIC] == fabric &&
         clocks[AMDGPU_METRICS_CLOCK_VIDEO0] == vclk0 && clocks[AMDGPU_METRICS_CLOCK_DECODE0] == dclk0 &&
         clocks[AMDGPU_METRICS_CLOCK_VIDEO1] == vclk1 && clocks[AMDGPU_METRICS_CLOCK_DECODE1] == dclk1 &&
         clocks[AMDGPU_METRICS_CLOCK_VPE] == vpe;
}

/* The dGPUs report their current clocks, a gated video engine at 0 */
static bool metrics_clocks_dgpu(void) {
  unsigned char table[256];
  unsigned clocks[AMDGPU_METRICS_CLOCK_COUNT];
  size_t size = metrics_table(table, V1_3_SIZE, 3);
  CHECK(!amdgpu_gpu_metrics_clocks(table, size, clocks)); // Not reported
  put_u16(table, V1_3_SOCCLK, 1200);
  put_u16(table, V1_3_VCLK0, 900);
  put_u16(table, V1_3_VCLK0 + 2, 800);
  put_u16(table, V1_3_VCLK0 + 4, 0);
  CHECK(amdgpu_gpu_metrics_clocks(table, size, clocks));
  CHECK(clocks_are(clocks, 1200, 0, 900, 800, 0, 0, 0));
  // v1.0, from 64-bit and 32-bit x86 kernels
  size = metrics_table(table, V1_0_SIZE, 0);
  put_u16(table, V1_0_SOCCLK, 1100);
  CHECK(amdgpu_gpu_metrics_clocks(table, size, clocks) && clocks_are(clocks, 1100, 0, 0, 0, 0, 0, 0));
  size = metrics_table(table, V1_0_X86_32_SIZE, 0);
  put_u16(table, V1_0_X86_32_SOCCLK, 1000);
  put_u16(table, V1_0_X86_32_SOCCLK + 10, 700); // DCLK1
  CHECK(amdgpu_gpu_metrics_clocks(table, size, clocks) && clocks_are(clocks, 1000, 0, 0, 0, 0, 700, 0));
  return true;
}

/* MI300 reports a clock per die or engine: the highest one is kept */
static bool metrics_clocks_mi300(void) {
  static unsigned char table[4096];
  unsigned clocks[AMDGPU_METRICS_CLOCK_COUNT];
  const struct {
    uint8_t revision;
    uint16_t size;
    size_t socclk;
  } tables[] = {{5, V1_5_SIZE, V1_5_SOCCLK}, {7, V1_7_SIZE, V1_7_SOCCLK}, {8, V1_8_SIZE, V1_7_SOCCLK}};
  for (size_t i = 0; i < sizeof(tables) / sizeof(*tables); ++i) {
    size_t size = metrics_table(table, tables[i].size, tables[i].revision);
    put_u16(table, tables[i].socclk, 1100);
    put_u16(table, tables[i].socclk + 2, 1300);
    put_u16(table, tables[i].socclk + 8 + 6, 1500); // The last VCLK
    put_u16(table, tables[i].socclk + 16, 1400);    // The first DCLK
    CHECK(amdgpu_gpu_metrics_clocks(table, size, clocks));
    CHECK(clocks_are(clocks, 1300, 0, 1500, 1400, 0, 0, 0));
  }
  // A 32-bit kernel lays out v1.7 differently
  metrics_table(table, V1_7_X86_32_SIZE, 7);
  put_u16(table, V1_7_SOCCLK, 1100);
  CHECK(!amdgpu_gpu_metrics_clocks(table, V1_7_X86_32_SIZE, &clocks[0]));
  // v1.9
  struct metrics_stream stream;
  const uint16_t socclk[] = {1100, 1300, 0xffff, 0xffff}, vclk[] = {0, 0, 0, 0},
                 dclk[] = {1400, 0xffff, 0xffff, 0xffff};
  typical_stream(&stream, AMDGPU_METRICS_UNIT_SPEED_2, 16, 320);
  stream_u16_array(&stream, UNIT_CLOCK_1, ATTR_ID_CURRENT_SOCCLK, socclk, 4);
  stream_u16_array(&stream, UNIT_CLOCK_1, ATTR_ID_CURRENT_VCLK0, vclk, 4);
  stream_u16_array(&stream, UNIT_TEMP_1, ATTR_ID_CURRENT_DCLK0, dclk, 4); // In another unit
  CHECK(amdgpu_gpu_metrics_clocks(stream.table, stream_end(&stream), clocks));
  CHECK(clocks_are(clocks, 1300, 0, 0, 0, 0, 0, 0));
  return true;
}

static bool metrics_clocks_apu(void) {
  unsigned char table[512];
  unsigned clocks[AMDGPU_METRICS_CLOCK_COUNT];
  size_t size = apu_table(table, V2_4_SIZE, 2, 4);
  CHECK(!amdgpu_gpu_metrics_clocks(table, size, clocks));
  put_u16(table, V2_1_SOCCLK, 800);
  put_u16(table, V2_1_SOCCLK + 2, 2800); // Memory, not an extra clock
  put_u16(table, V2_1_SOCCLK + 4, 1600); // Fabric, the memory clock on most of these APUs: left out
  put_u16(table, V2_1_SOCCLK + 6, 900);
  put_u16(table, V2_1_SOCCLK + 8, 700);
  CHECK(amdgpu_gpu_metrics_clocks(table, size, clocks));
  CHECK(clocks_are(clocks, 800, 0, 900, 700, 0, 0, 0));
  // Phoenix reports only the averaged clocks, 12 bytes before the current ones, in the same order
  size = apu_table(table, V2_1_SIZE, 2, 1);
  put_u16(table, V2_1_SOCCLK - 12, 700);
  put_u16(table, V2_1_SOCCLK - 12 + 4, 1500);
  put_u16(table, V2_1_SOCCLK - 12 + 6, 600);
  put_u16(table, V2_1_SOCCLK - 12 + 8, 0); // Gated
  CHECK(amdgpu_gpu_metrics_clocks(table, size, clocks));
  CHECK(clocks_are(clocks, 700, 0, 600, 0, 0, 0, 0));
  size = apu_table(table, V3_0_SIZE, 3, 0);
  put_u16(table, V3_0_SOCCLK, 900);
  put_u16(table, V3_0_SOCCLK + 2, 600);  // VPECLK
  put_u16(table, V3_0_SOCCLK + 4, 1800); // The NPU clock, not one of the GPU
  put_u16(table, V3_0_SOCCLK + 6, 2000);
  put_u16(table, V3_0_SOCCLK + 8, 1000);
  CHECK(amdgpu_gpu_metrics_clocks(table, size, clocks));
  CHECK(clocks_are(clocks, 900, 2000, 1000, 0, 0, 0, 600));
  return true;
}

static void put_u32(unsigned char *table, size_t offset, uint32_t value) {
  memcpy(table + offset, &value, sizeof(value));
}

/* Strix Point reports the power of its graphics block; older APUs only that of a rail shared with the CPU cores */
static bool metrics_gfx_power(void) {
  unsigned char table[512];
  unsigned milliwatts;
  size_t size = apu_table(table, V3_0_SIZE, 3, 0);
  CHECK(!amdgpu_gpu_metrics_gfx_power(table, size, &milliwatts)); // Not reported
  put_u32(table, V3_0_GFX_POWER, 7500);
  CHECK(amdgpu_gpu_metrics_gfx_power(table, size, &milliwatts) && milliwatts == 7500);
  CHECK(!amdgpu_gpu_metrics_gfx_power(table, size - 1, &milliwatts)); // Truncated
  CHECK(!amdgpu_gpu_metrics_gfx_power(table, apu_table(table, V2_4_SIZE, 2, 4), &milliwatts));
  CHECK(!amdgpu_gpu_metrics_gfx_power(table, metrics_v1_3(table, 16, 160), &milliwatts));
  return true;
}

static bool metrics_dram_throughput(void) {
  unsigned char table[512];
  unsigned reads, writes;
  size_t size = apu_table(table, V3_0_SIZE, 3, 0);
  CHECK(!amdgpu_gpu_metrics_dram_throughput(table, size, &reads, &writes)); // Not reported
  put_u16(table, V3_0_DRAM_READS, 12000);
  CHECK(!amdgpu_gpu_metrics_dram_throughput(table, size, &reads, &writes)); // The writes are not
  put_u16(table, V3_0_DRAM_READS + 2, 3000);
  CHECK(amdgpu_gpu_metrics_dram_throughput(table, size, &reads, &writes) && reads == 12000 && writes == 3000);
  put_u16(table, V3_0_DRAM_READS, 0);
  CHECK(amdgpu_gpu_metrics_dram_throughput(table, size, &reads, &writes) && reads == 0); // Idle
  CHECK(!amdgpu_gpu_metrics_dram_throughput(table, apu_table(table, V2_4_SIZE, 2, 4), &reads, &writes));
  return true;
}

static bool metrics_npu(void) {
  unsigned char table[512];
  struct amdgpu_metrics_npu npu;
  size_t size = apu_table(table, V3_0_SIZE, 3, 0);
  CHECK(!amdgpu_gpu_metrics_npu(table, size, &npu)); // Not reported
  put_u16(table, V3_0_NPU_CLOCK, 1800);
  CHECK(amdgpu_gpu_metrics_npu(table, size, &npu));
  CHECK(!npu.activity_valid && !npu.power_valid && npu.clock_valid && npu.clock == 1800);
  for (unsigned i = 0; i < 8; ++i)
    put_u16(table, V3_0_NPU_ACTIVITY + 2 * i, i < 4 ? 100 : 0);
  put_u16(table, V3_0_NPU_POWER, 2500);
  CHECK(amdgpu_gpu_metrics_npu(table, size, &npu));
  CHECK(npu.activity_valid && npu.activity.average == 50 && npu.activity.busiest == 100 && npu.activity.engines == 8);
  CHECK(npu.power_valid && npu.power == 2500);
  CHECK(!amdgpu_gpu_metrics_npu(table, apu_table(table, V2_4_SIZE, 2, 4), &npu));
  return true;
}

static bool fdinfo_types(void) {
  const struct {
    const char *counters;
    enum gpu_process_type type;
  } cases[] = {{"", gpu_process_idle},
               {"drm-engine-gfx: 0 ns\ndrm-engine-compute: 0 ns\n", gpu_process_idle},
               {"drm-engine-gfx: 5 ns\n", gpu_process_graphical},
               {"drm-engine-compute: 5 ns\n", gpu_process_compute},
               {"drm-engine-gfx: 5 ns\ndrm-engine-compute: 5 ns\n", gpu_process_graphical_compute},
               {"drm-engine-enc: 5 ns\n", gpu_process_video},
               {"drm-engine-enc_1: 5 ns\n", gpu_process_video},
               {"drm-engine-dec: 5 ns\n", gpu_process_video},
               {"drm-engine-jpeg: 5 ns\n", gpu_process_video},
               {"drm-engine-vpe: 5 ns\n", gpu_process_video},
               {"drm-engine-gfx: 5 ns\ndrm-engine-dec: 5 ns\n",
                (enum gpu_process_type)(gpu_process_graphical | gpu_process_video)},
               {"drm-engine-dma: 5 ns\n", gpu_process_unknown},
               {"drm-engine-dma: 5 ns\ndrm-engine-dec: 5 ns\n", gpu_process_video},
               {"drm-engine-dec: 0 ns\ndrm-engine-dma: 0 ns\n", gpu_process_idle},
               {"gfx0: 0%\n", gpu_process_graphical},
               {"enc0: 0%\n", gpu_process_video},
               {"dec0: 25%\n", gpu_process_video},
               {"compute0: 0%\n", gpu_process_compute}};
  struct gpu_info_amdgpu gpu = {0};
  snprintf(gpu.base.pdev, sizeof(gpu.base.pdev), "0000:01:00.0");
  for (unsigned i = 0; i < sizeof(cases) / sizeof(*cases); ++i) {
    for (unsigned sample = 0; sample < 2; ++sample) {
      FILE *file = tmpfile();
      CHECK(file);
      fprintf(file, "drm-pdev: %s\ndrm-client-id: %u\n%s", gpu.base.pdev, i + 1, cases[i].counters);
      rewind(file);
      struct gpu_process process = {.pid = 4242, .type = gpu_process_unknown};
      bool accepted = parse_drm_fdinfo_amd(&gpu.base, file, &process);
      fclose(file);
      CHECK(accepted && process.type == cases[i].type);
      swap_process_cache_for_next_update(&gpu);
    }
  }
  swap_process_cache_for_next_update(&gpu);
  return true;
}

static bool pcie_bw_option(void) {
  CHECK(!gpuinfo_amdgpu_pcie_bw_enabled());
  gpuinfo_set_amdgpu_pcie_bw_enabled(true);
  CHECK(gpuinfo_amdgpu_pcie_bw_enabled());
  gpuinfo_set_amdgpu_pcie_bw_enabled(false);
  CHECK(!gpuinfo_amdgpu_pcie_bw_enabled());
  return true;
}

// A process known to KFD is compute, and does the graphics or video work of
// its DRM clients too: the type does not depend on whether its usage is known
// yet.
static bool kfd_types(void) {
  const enum gpu_process_type graphic_video = (enum gpu_process_type)(gpu_process_graphical | gpu_process_video);
  const enum gpu_process_type compute_video = (enum gpu_process_type)(gpu_process_compute | gpu_process_video);
  const enum gpu_process_type drm[] = {gpu_process_unknown,   gpu_process_idle,    gpu_process_video,
                                       gpu_process_graphical, gpu_process_compute, gpu_process_graphical_compute,
                                       graphic_video};
  const enum gpu_process_type kfd[] = {
      gpu_process_compute, gpu_process_compute,           compute_video,       gpu_process_graphical_compute,
      gpu_process_compute, gpu_process_graphical_compute, gpu_process_all_work};
  for (unsigned i = 0; i < sizeof(drm) / sizeof(*drm); ++i)
    CHECK(kfd_process_type(drm[i]) == kfd[i]);
  return true;
}

static bool reserved_memory_regions(void) {
  char valid[] = "list_num=2\n[0] id=1 (PRE_OS_DISP_FW) size=0x12000000 start=0x10000000\n"
                 "[1] id=4294967295 (UNKNOWN) size=0x100000000 start=0x200000000\n";
  struct gpuinfo_static_info info = {0};
  FILE *file = fmemopen(valid, strlen(valid), "r");
  CHECK(file);
  amdgpu_read_reserved_memory_regions(file, &info);
  fclose(file);
  CHECK(info.reserved_memory_region_count == 2);
  CHECK(info.reserved_memory_regions[0].id == 1 && info.reserved_memory_regions[0].size == 0x12000000);
  CHECK(strcmp(info.reserved_memory_regions[0].name, "PRE_OS_DISP_FW") == 0);
  CHECK(info.reserved_memory_regions[1].id == UINT32_MAX && info.reserved_memory_regions[1].size == 0x100000000ULL);
  const char *invalid[] = {
      "MEM_RESERVED_INFO table not available\n",
      "list_num=0\n",
      "list_num=17\n",
      "list_num=2\n[0] id=1 (UNKNOWN) size=0x0 start=0x0\n",
      "list_num=1\n[1] id=1 (UNKNOWN) size=0x0 start=0x0\n",
      "list_num=1\n[0] id=4294967296 (UNKNOWN) size=0x0 start=0x0\n",
      "list_num=1\n[0] id=1 (UNKNOWN) size=0x10000000000000000 start=0x0\n",
  };
  for (unsigned index = 0; index < sizeof(invalid) / sizeof(*invalid); ++index) {
    file = fmemopen((void *)invalid[index], strlen(invalid[index]), "r");
    CHECK(file);
    amdgpu_read_reserved_memory_regions(file, &info);
    fclose(file);
    CHECK(info.reserved_memory_region_count == 0);
  }
  return true;
}

static unsigned pm_test_drm_sensor_reads, pm_test_drm_memory_reads;
static bool pm_test_fail_sensors;
static unsigned pm_test_gpu_load;

static int pm_test_query_sensor(amdgpu_device_handle device, unsigned sensor, unsigned size, void *data) {
  (void)device;
  ++pm_test_drm_sensor_reads;
  if (pm_test_fail_sensors || size != sizeof(uint32_t))
    return -EINVAL;
  *(uint32_t *)data = sensor == AMDGPU_INFO_SENSOR_GPU_LOAD ? pm_test_gpu_load : 1000;
  return 0;
}

static int pm_test_query_memory(amdgpu_device_handle device, unsigned query, unsigned size, void *data) {
  (void)device;
  ++pm_test_drm_memory_reads;
  if (query != AMDGPU_INFO_MEMORY || size != sizeof(struct drm_amdgpu_memory_info))
    return -EINVAL;
  *(struct drm_amdgpu_memory_info *)data =
      (struct drm_amdgpu_memory_info){.vram = {.total_heap_size = 500, .heap_usage = 50}};
  return 0;
}

static bool pm_test_write(int directory, const char *attribute, const char *value) {
  int fd = openat(directory, attribute, O_WRONLY | O_CREAT | O_TRUNC | O_CLOEXEC, 0600);
  if (fd < 0)
    return false;
  size_t length = strlen(value);
  bool ok = write(fd, value, length) == (ssize_t)length;
  close(fd);
  return ok;
}

struct pm_test_fixture {
  char root[sizeof("/tmp/nvtop-amdgpu-pm-test-XXXXXX")];
  struct gpu_info_amdgpu gpu;
  FILE *metrics;
};

static bool pm_test_init(struct pm_test_fixture *fixture) {
  strcpy(fixture->root, "/tmp/nvtop-amdgpu-pm-test-XXXXXX");
  CHECK(mkdtemp(fixture->root));
  int directory = open(fixture->root, O_RDONLY | O_DIRECTORY | O_CLOEXEC);
  CHECK(directory >= 0);
  fixture->metrics = tmpfile();
  CHECK(fixture->metrics);
  // Past the hold at the start of nvtop
  fixture->gpu = (struct gpu_info_amdgpu){.pacing = {.past_start = true},
                                          .sysfs_fd = directory,
                                          .fanHwmonFD = -1,
                                          .gpuMetricsFD = fileno(fixture->metrics),
                                          .have_max_clocks = true,
                                          .max_gpu_clock = 2000};
  CHECK(mkdirat(directory, "power", 0700) == 0);
  CHECK(pm_test_write(directory, "power/runtime_status", "active\n"));
  CHECK(pm_test_write(directory, "power/control", "auto\n"));
  CHECK(pm_test_write(directory, "power/autosuspend_delay_ms", "1000\n"));
  // The timings of these tests are for a hold of a minute
  device_pm_set_policy((struct device_pm_policy){true, 60});
  libdrm_amdgpu_handle = fixture;
  _amdgpu_query_sensor_info = pm_test_query_sensor;
  _amdgpu_query_info = pm_test_query_memory;
  return true;
}

static void pm_test_finish(struct pm_test_fixture *fixture) {
  int directory = fixture->gpu.sysfs_fd;
  const char *files[] = {"power/runtime_status",
                         "power/control",
                         "power/autosuspend_delay_ms",
                         "mem_info_vram_total",
                         "mem_info_vram_used",
                         "drm/card3/card3-HDMI-A-1/enabled",
                         "drm/card3/card3-HDMI-A-1/dpms",
                         "drm/card3/card3-HDMI-A-1/status"};
  for (size_t index = 0; index < sizeof(files) / sizeof(*files); ++index)
    unlinkat(directory, files[index], 0);
  unlinkat(directory, "drm/card3/card3-HDMI-A-1", AT_REMOVEDIR);
  unlinkat(directory, "drm/card3", AT_REMOVEDIR);
  unlinkat(directory, "drm", AT_REMOVEDIR);
  unlinkat(directory, "power", AT_REMOVEDIR);
  clear_amdgpu_process_cache(&fixture->gpu.last_update_process_cache);
  clear_amdgpu_process_cache(&fixture->gpu.current_update_process_cache);
  fclose(fixture->metrics);
  close(directory);
  rmdir(fixture->root);
  libdrm_amdgpu_handle = NULL;
}

static bool pm_test_make_connector(int directory, const char *status, const char *enabled, const char *dpms) {
  mkdirat(directory, "drm", 0700);
  mkdirat(directory, "drm/card3", 0700);
  mkdirat(directory, "drm/card3/card3-HDMI-A-1", 0700);
  return pm_test_write(directory, "drm/card3/card3-HDMI-A-1/status", status) &&
         pm_test_write(directory, "drm/card3/card3-HDMI-A-1/enabled", enabled) &&
         pm_test_write(directory, "drm/card3/card3-HDMI-A-1/dpms", dpms);
}

// An idle GPU is not read for a quiet period, about the autosuspend delay, to let
// it suspend; the processes are read at every refresh, KFD ones included
static bool runtime_pm_quiet_period(void) {
  struct pm_test_fixture fixture;
  CHECK(pm_test_init(&fixture));
  struct gpu_info_amdgpu *gpu = &fixture.gpu;
  struct gpu_info *base = &gpu->base;
  struct gpuinfo_dynamic_info *dynamic = &base->dynamic_info;
  struct gpu_process process = {.pid = 42};
  base->processes = &process;
  base->processes_count = 1;
  gpu->kfd_gpu_id = 10;
  gpu->kfd_cu_count = 8;
  pm_test_kfd_known = true;
  pm_test_occupancy = 0;
  CHECK(pm_test_write(gpu->sysfs_fd, "mem_info_vram_total", "4000\n"));
  CHECK(pm_test_write(gpu->sysfs_fd, "mem_info_vram_used", "800\n"));

  pm_test_now = (nvtop_time){0, 0};
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_drm_sensor_reads == 5 && pm_test_metrics_reads == 1 && pm_test_drm_memory_reads == 0);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, gpu_clock_speed) && dynamic->used_memory == 800);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, gpu_util_rate) && dynamic->gpu_util_rate == 0);
  SET_GPUINFO_DYNAMIC(&gpu->hardware_sample, encoder_rate, 0);
  SET_GPUINFO_DYNAMIC(&gpu->hardware_sample, encoder_busiest_engine_rate, 85);
  SET_GPUINFO_DYNAMIC(&gpu->hardware_sample, decoder_rate, 0);
  SET_GPUINFO_DYNAMIC(&gpu->hardware_sample, decoder_busiest_engine_rate, 95);
  SET_GPUINFO_DYNAMIC(&gpu->hardware_sample, pcie_rx, 1000);
  SET_GPUINFO_DYNAMIC(&gpu->hardware_sample, pcie_tx, 1000);
  SET_GPUINFO_DYNAMIC(&gpu->hardware_sample, pcie_throughput, 1000);
  gpuinfo_amdgpu_get_running_processes(base);
  CHECK(pm_test_kfd_reads == 1 && process.gpu_usage == 0 && process.type == gpu_process_compute && !gpu->in_use);

  // 1000 ms of autosuspend delay: quiet for 1.45 s
  pm_test_now = (nvtop_time){0, 400000000};
  CHECK(pm_test_write(gpu->sysfs_fd, "mem_info_vram_used", "1600\n"));
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(!base->device_reads_skipped);
  CHECK(pm_test_drm_sensor_reads == 5 && pm_test_metrics_reads == 1 && pm_test_drm_memory_reads == 0);
  CHECK(dynamic->used_memory == 1600 && dynamic->mem_util_rate == 40 && dynamic->gpu_clock_speed == 1000);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, encoder_busiest_engine_rate));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, decoder_busiest_engine_rate));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, pcie_rx) && !GPUINFO_DYNAMIC_FIELD_VALID(dynamic, pcie_tx) &&
        !GPUINFO_DYNAMIC_FIELD_VALID(dynamic, pcie_throughput));
  process = (struct gpu_process){.pid = 42};
  gpuinfo_amdgpu_get_running_processes(base);
  CHECK(pm_test_kfd_reads == 2 && process.type == gpu_process_compute);
  LIST_HEAD(devices);
  list_add_tail(&base->list, &devices);
  SET_GPUINFO_PROCESS(&process, gpu_usage, 4);
  SET_GPUINFO_PROCESS(&process, encode_usage, 2);
  SET_GPUINFO_PROCESS(&process, decode_usage, 3);
  gpuinfo_fix_dynamic_info_from_process_info(&devices);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, gpu_util_rate) && dynamic->gpu_util_rate == 4);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, encoder_rate) && dynamic->encoder_rate == 2);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, decoder_rate) && dynamic->decoder_rate == 3);

  pm_test_fail_sensors = true;
  pm_test_now = (nvtop_time){1, 450000000};
  CHECK(unlinkat(gpu->sysfs_fd, "mem_info_vram_used", 0) == 0);
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_drm_sensor_reads == 10 && pm_test_metrics_reads == 2 && pm_test_drm_memory_reads == 1);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, gpu_clock_speed) && dynamic->used_memory == 50);
  // Still awake after the quiet period: something else keeps it awake
  CHECK(gpu->pacing.awake_holds);
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_drm_sensor_reads == 15 && pm_test_metrics_reads == 3 && pm_test_drm_memory_reads == 2);

  // The quiet period follows the autosuspend delay
  CHECK(pm_test_write(gpu->sysfs_fd, "power/runtime_status", "suspended\n"));
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_write(gpu->sysfs_fd, "power/runtime_status", "active\n"));
  CHECK(pm_test_write(gpu->sysfs_fd, "power/autosuspend_delay_ms", "0\n"));
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_drm_sensor_reads == 20);
  pm_test_now.tv_nsec = 600000000;
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_drm_sensor_reads == 20);
  pm_test_now.tv_nsec = 650000000;
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_drm_sensor_reads == 25 && pm_test_metrics_reads == 5 && pm_test_drm_memory_reads == 4);
  pm_test_fail_sensors = false;
  pm_test_finish(&fixture);
  return true;
}

// A GPU running work stays awake: it is read at every refresh, until the work stops
static bool runtime_pm_busy(void) {
  struct pm_test_fixture fixture;
  CHECK(pm_test_init(&fixture));
  struct gpu_info_amdgpu *gpu = &fixture.gpu;
  struct gpu_info *base = &gpu->base;
  struct gpu_process process = {.pid = 42};
  base->processes = &process;
  base->processes_count = 1;
  gpu->kfd_gpu_id = 10;
  gpu->kfd_cu_count = 8;
  pm_test_kfd_known = true;
  pm_test_now = (nvtop_time){0, 0};
  unsigned reads = pm_test_drm_sensor_reads;

  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_drm_sensor_reads == reads + 5);
  // KFD waves in flight
  pm_test_occupancy = 4;
  gpuinfo_amdgpu_get_running_processes(base);
  CHECK(gpu->in_use && process.gpu_usage == 50 && process.type == gpu_process_compute);
  pm_test_now.tv_nsec = 100000000;
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_drm_sensor_reads == reads + 10);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&base->dynamic_info, gpu_util_rate));

  // DRM video work
  pm_test_occupancy = 0;
  process = (struct gpu_process){.pid = 42};
  SET_GPUINFO_PROCESS(&process, encode_usage, 2);
  gpuinfo_amdgpu_get_running_processes(base);
  CHECK(gpu->in_use);
  pm_test_now.tv_nsec = 200000000;
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_drm_sensor_reads == reads + 15);

  // Idle again: still read for a minute after the last work, then quiet until the GPU could suspend
  process = (struct gpu_process){.pid = 42};
  gpuinfo_amdgpu_get_running_processes(base);
  CHECK(!gpu->in_use && process.type == gpu_process_compute);
  pm_test_now = (nvtop_time){60, 100000000};
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_drm_sensor_reads == reads + 20 && gpu->pacing.busy_holds);
  pm_test_now = (nvtop_time){60, 300000000};
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_drm_sensor_reads == reads + 20 && !gpu->pacing.busy_holds);
  pm_test_now = (nvtop_time){61, 800000000};
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_drm_sensor_reads == reads + 25);
  pm_test_finish(&fixture);
  return true;
}

// The hardware sees the work of the processes nvtop cannot see (those of other
// users, without root): a sample with GPU, encoder or decoder activity is work
static bool runtime_pm_hardware_busy(void) {
  struct pm_test_fixture fixture;
  CHECK(pm_test_init(&fixture));
  struct gpu_info_amdgpu *gpu = &fixture.gpu;
  struct gpu_info *base = &gpu->base;
  pm_test_now = (nvtop_time){0, 0};
  unsigned reads = pm_test_drm_sensor_reads;
  pm_test_gpu_load = 25;
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  gpuinfo_amdgpu_get_running_processes(base);
  CHECK(pm_test_drm_sensor_reads == reads + 5 && !gpu->in_use);
  pm_test_now.tv_nsec = 100000000;
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_drm_sensor_reads == reads + 10 && base->dynamic_info.gpu_util_rate == 25);
  // Idle again: held from the last busy sample, then quiet
  pm_test_gpu_load = 0;
  pm_test_now.tv_nsec = 200000000;
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_drm_sensor_reads == reads + 15 && gpu->pacing.busy_holds);
  pm_test_now = (nvtop_time){60, 100000000};
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_drm_sensor_reads == reads + 20);
  pm_test_now = (nvtop_time){60, 300000000};
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_drm_sensor_reads == reads + 20 && !gpu->pacing.busy_holds);

  // Video work only
  pm_test_now = (nvtop_time){62, 0};
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_drm_sensor_reads == reads + 25);
  SET_GPUINFO_DYNAMIC(&gpu->hardware_sample, decoder_rate, 10);
  pm_test_now.tv_nsec = 100000000;
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_drm_sensor_reads == reads + 30 && gpu->pacing.busy_holds);
  pm_test_finish(&fixture);
  return true;
}

// A display that is on keeps the GPU awake. Anything else keeping it awake, such as a
// blanked display that recent kernels do not suspend with, shows as a GPU still
// active after a quiet period: it is read at each refresh for a minute, then
// nvtop is quiet again to check whether the GPU can suspend.
static bool runtime_pm_held_awake(void) {
  struct pm_test_fixture fixture;
  CHECK(pm_test_init(&fixture));
  struct gpu_info_amdgpu *gpu = &fixture.gpu;
  struct gpu_info *base = &gpu->base;
  int directory = gpu->sysfs_fd;
  pm_test_now = (nvtop_time){0, 0};
  unsigned reads = pm_test_drm_sensor_reads;
  CHECK(pm_test_make_connector(directory, "connected\n", "enabled\n", "Off\n"));
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_drm_sensor_reads == reads + 5);

  CHECK(pm_test_write(directory, "drm/card3/card3-HDMI-A-1/dpms", "On\n"));
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_drm_sensor_reads == reads + 15);
  CHECK(pm_test_write(directory, "drm/card3/card3-HDMI-A-1/enabled", "disabled\n"));
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_drm_sensor_reads == reads + 15);

  // Still awake after a quiet period: read at each refresh
  pm_test_now = (nvtop_time){1, 500000000};
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_drm_sensor_reads == reads + 20 && gpu->pacing.awake_holds);
  pm_test_now = (nvtop_time){61, 400000000};
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_drm_sensor_reads == reads + 25);
  // A minute later, quiet again to check whether the GPU can suspend
  pm_test_now = (nvtop_time){61, 600000000};
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_drm_sensor_reads == reads + 25 && !gpu->pacing.awake_holds);
  pm_test_now = (nvtop_time){62, 900000000};
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_drm_sensor_reads == reads + 30 && gpu->pacing.awake_holds);

  // The GPU suspended: checked again from scratch once it wakes
  CHECK(pm_test_write(directory, "power/runtime_status", "suspended\n"));
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(!gpu->pacing.started && !gpu->pacing.awake_holds && pm_test_drm_sensor_reads == reads + 30);
  pm_test_finish(&fixture);
  return true;
}

// The processes are read whatever the state of the GPU, the hardware only while it is active
static bool runtime_pm_suspend(void) {
  struct pm_test_fixture fixture;
  CHECK(pm_test_init(&fixture));
  struct gpu_info_amdgpu *gpu = &fixture.gpu;
  struct gpu_info *base = &gpu->base;
  struct gpuinfo_dynamic_info *dynamic = &base->dynamic_info;
  int directory = gpu->sysfs_fd;
  pm_test_now = (nvtop_time){0, 0};
  unsigned reads = pm_test_drm_sensor_reads, metrics_reads = pm_test_metrics_reads;

  struct amdgpu_process_info_cache *last = calloc(1, sizeof(*last)), *current = calloc(1, sizeof(*current));
  CHECK(last && current);
  HASH_ADD_CLIENT(gpu->last_update_process_cache, last);
  HASH_ADD_CLIENT(gpu->current_update_process_cache, current);
  CHECK(pm_test_write(directory, "power/runtime_status", "suspending\n"));
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_drm_sensor_reads == reads && pm_test_metrics_reads == metrics_reads);
  CHECK(!base->device_reads_skipped && base->runtime_state == gpu_runtime_state_suspending);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, gpu_util_rate));
  CHECK(gpu->last_update_process_cache && gpu->current_update_process_cache);

  CHECK(pm_test_write(directory, "power/runtime_status", "suspended\n"));
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(!base->device_reads_skipped && base->runtime_state == gpu_runtime_state_suspended);
  CHECK(base->gpu_util_rate_measured && GPUINFO_DYNAMIC_FIELD_VALID(dynamic, gpu_util_rate) && !dynamic->gpu_util_rate);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, gpu_clock_speed) &&
        GPUINFO_DYNAMIC_FIELD_VALID(dynamic, gpu_clock_speed_max));

  // A KFD process is compute while the GPU sleeps, without a read of its occupancy
  struct gpu_process process = {.pid = 42};
  base->processes = &process;
  base->processes_count = 1;
  gpu->kfd_gpu_id = 10;
  gpu->kfd_cu_count = 8;
  pm_test_kfd_known = true;
  unsigned kfd_reads = pm_test_kfd_reads;
  gpuinfo_amdgpu_get_running_processes(base);
  CHECK(process.type == gpu_process_compute && pm_test_kfd_reads == kfd_reads);
  base->processes_count = 0;

  CHECK(pm_test_write(directory, "power/runtime_status", "resuming\n"));
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, gpu_util_rate));
  CHECK(pm_test_drm_sensor_reads == reads && pm_test_metrics_reads == metrics_reads);

  // Awake again: read at once
  CHECK(pm_test_write(directory, "power/runtime_status", "active\n"));
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(base->runtime_state == gpu_runtime_state_running && pm_test_drm_sensor_reads == reads + 5);
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_drm_sensor_reads == reads + 5);
  pm_test_finish(&fixture);
  return true;
}

// A GPU that cannot suspend, or whose runtime PM cannot be followed, is read at every refresh
static bool runtime_pm_always_active(void) {
  struct pm_test_fixture fixture;
  CHECK(pm_test_init(&fixture));
  struct gpu_info_amdgpu *gpu = &fixture.gpu;
  struct gpu_info *base = &gpu->base;
  int directory = gpu->sysfs_fd;
  pm_test_now = (nvtop_time){0, 0};
  unsigned reads = pm_test_drm_sensor_reads;
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_drm_sensor_reads == reads + 5);

  const char *const settings[][2] = {{"power/control", "on\n"},
                                     {"power/autosuspend_delay_ms", "-1\n"},
                                     {"power/runtime_status", "error\n"},
                                     {"power/runtime_status", "unsupported\n"}};
  for (unsigned i = 0; i < sizeof(settings) / sizeof(*settings); ++i) {
    CHECK(pm_test_write(directory, "power/control", "auto\n"));
    CHECK(pm_test_write(directory, "power/autosuspend_delay_ms", "1000\n"));
    CHECK(pm_test_write(directory, "power/runtime_status", "active\n"));
    CHECK(pm_test_write(directory, settings[i][0], settings[i][1]));
    reads = pm_test_drm_sensor_reads;
    gpuinfo_amdgpu_refresh_dynamic_info(base);
    gpuinfo_amdgpu_refresh_dynamic_info(base);
    CHECK(pm_test_drm_sensor_reads == reads + 10);
    CHECK(!base->device_reads_skipped && base->runtime_state == gpu_runtime_state_running);
  }

  // Unreadable runtime status
  CHECK(unlinkat(directory, "power/runtime_status", 0) == 0);
  reads = pm_test_drm_sensor_reads;
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_drm_sensor_reads == reads + 10);

  // No sysfs directory
  int saved = gpu->sysfs_fd;
  gpu->sysfs_fd = -1;
  reads = pm_test_drm_sensor_reads;
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  gpu->sysfs_fd = saved;
  CHECK(pm_test_drm_sensor_reads == reads + 10);
  pm_test_finish(&fixture);
  return true;
}

// nvtop -s reads the GPU twice, 100 ms apart, and shows the second read: right
// after nvtop starts, it is a hardware sample too
static bool runtime_pm_startup_hold(void) {
  struct pm_test_fixture fixture;
  CHECK(pm_test_init(&fixture));
  struct gpu_info_amdgpu *gpu = &fixture.gpu;
  gpu->pacing = (struct device_pm_pacing){0};
  pm_test_now = (nvtop_time){0, 0};
  unsigned reads = pm_test_drm_sensor_reads, metrics_reads = pm_test_metrics_reads;
  gpuinfo_amdgpu_refresh_dynamic_info(&gpu->base);
  pm_test_now.tv_nsec = 100000000;
  gpuinfo_amdgpu_refresh_dynamic_info(&gpu->base);
  CHECK(pm_test_drm_sensor_reads == reads + 10 && pm_test_metrics_reads == metrics_reads + 2);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&gpu->base.dynamic_info, gpu_util_rate));
  pm_test_finish(&fixture);
  return true;
}

// The GPU suspended since the last refresh: it is not read. The check of a
// device suspending right after its quiet period is in deviceRuntimePmTests.
static bool runtime_pm_suspend_before_sample(void) {
  struct pm_test_fixture fixture;
  CHECK(pm_test_init(&fixture));
  struct gpu_info *base = &fixture.gpu.base;
  pm_test_now = (nvtop_time){0, 0};
  unsigned reads = pm_test_drm_sensor_reads, metrics_reads = pm_test_metrics_reads;
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_drm_sensor_reads == reads + 5);

  pm_test_now.tv_sec = 2;
  pm_test_suspend_on_clock = fixture.gpu.sysfs_fd;
  gpuinfo_amdgpu_refresh_dynamic_info(base);
  CHECK(pm_test_suspend_succeeded && base->runtime_state == gpu_runtime_state_suspended);
  CHECK(pm_test_drm_sensor_reads == reads + 5 && pm_test_metrics_reads == metrics_reads + 1);
  pm_test_finish(&fixture);
  return true;
}

int main(int argc, char **argv) {
  const struct {
    const char *name;
    bool (*run)(void);
  } tests[] = {
      {"fdinfo_types", fdinfo_types},
      {"kfd_types", kfd_types},
      {"pcie_bw_option", pcie_bw_option},
      {"reserved_memory_regions", reserved_memory_regions},
      {"runtime_pm_quiet_period", runtime_pm_quiet_period},
      {"runtime_pm_busy", runtime_pm_busy},
      {"runtime_pm_hardware_busy", runtime_pm_hardware_busy},
      {"runtime_pm_held_awake", runtime_pm_held_awake},
      {"runtime_pm_suspend", runtime_pm_suspend},
      {"runtime_pm_always_active", runtime_pm_always_active},
      {"runtime_pm_suspend_before_sample", runtime_pm_suspend_before_sample},
      {"runtime_pm_startup_hold", runtime_pm_startup_hold},
      {"metrics_navi31_passthrough", metrics_navi31_passthrough},
      {"metrics_speeds", metrics_speeds},
      {"metrics_v1_0_layout", metrics_v1_0_layout},
      {"metrics_v1_0_x86_32_layout", metrics_v1_0_x86_32_layout},
      {"metrics_unreported", metrics_unreported},
      {"metrics_other_tables", metrics_other_tables},
      {"metrics_truncated", metrics_truncated},
      {"metrics_v1_5_to_v1_8", metrics_v1_5_to_v1_8},
      {"metrics_v1_9_stream", metrics_v1_9_stream},
      {"metrics_v1_9_unreported", metrics_v1_9_unreported},
      {"metrics_v1_9_malformed", metrics_v1_9_malformed},
      {"metrics_video_v1_3", metrics_video_v1_3},
      {"metrics_video_v1_5", metrics_video_v1_5},
      {"metrics_video_v1_7_v1_8", metrics_video_v1_7_v1_8},
      {"metrics_video_v1_9", metrics_video_v1_9},
      {"metrics_video_apu", metrics_video_apu},
      {"metrics_clocks_dgpu", metrics_clocks_dgpu},
      {"metrics_clocks_mi300", metrics_clocks_mi300},
      {"metrics_clocks_apu", metrics_clocks_apu},
      {"metrics_gfx_power", metrics_gfx_power},
      {"metrics_dram_throughput", metrics_dram_throughput},
      {"metrics_npu", metrics_npu},
      {"metrics_pcie_bandwidth_fixed", metrics_pcie_bandwidth_fixed},
      {"metrics_pcie_bandwidth_v1_9", metrics_pcie_bandwidth_v1_9},
  };
  for (unsigned i = 0; argc == 2 && i < sizeof(tests) / sizeof(*tests); ++i)
    if (!strcmp(argv[1], tests[i].name))
      return tests[i].run() ? EXIT_SUCCESS : EXIT_FAILURE;
  fprintf(stderr, "Unknown test case\n");
  return EXIT_FAILURE;
}
