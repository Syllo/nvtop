/* SPDX-License-Identifier: GPL-3.0-or-later */

/* The gpu_metrics parsing of the amdgpu backend, checked without an AMD GPU. */
#include "nvtop/extract_gpuinfo_amdgpu_metrics.h"
#include "nvtop/extract_gpuinfo_common.h"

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

int main(int argc, char **argv) {
  const struct {
    const char *name;
    bool (*run)(void);
  } tests[] = {
      {"metrics_navi31_passthrough", metrics_navi31_passthrough},
      {"metrics_speeds", metrics_speeds},
      {"metrics_v1_0_layout", metrics_v1_0_layout},
      {"metrics_v1_0_x86_32_layout", metrics_v1_0_x86_32_layout},
      {"metrics_unreported", metrics_unreported},
      {"metrics_other_tables", metrics_other_tables},
      {"metrics_truncated", metrics_truncated},
      {"metrics_v1_5_to_v1_8", metrics_v1_5_to_v1_8},
  };
  for (unsigned i = 0; argc == 2 && i < sizeof(tests) / sizeof(*tests); ++i)
    if (!strcmp(argv[1], tests[i].name))
      return tests[i].run() ? EXIT_SUCCESS : EXIT_FAILURE;
  fprintf(stderr, "Unknown test case\n");
  return EXIT_FAILURE;
}
