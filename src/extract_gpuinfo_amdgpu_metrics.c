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

static size_t attribute_type_size(unsigned type) { return (size_t)1 << (type / 2); }

// A v1.9 attribute: its encoding and its values
struct metrics_attribute {
  unsigned unit, type, instances;
  const unsigned char *values;
};

// Finds the first attribute `id` with values in a v1.9 stream. Fails if it is missing, or if the stream is malformed
// before it.
static bool v1_9_find_attribute(const unsigned char *metrics, size_t size, unsigned id,
                                struct metrics_attribute *attribute) {
  int32_t attr_count;
  size_t offset = sizeof(struct amdgpu_metrics_table_header);
  if (size < offset + sizeof(attr_count))
    return false;
  memcpy(&attr_count, metrics + offset, sizeof(attr_count));
  offset += sizeof(attr_count);
  for (int32_t i = 0; i < attr_count; ++i) {
    uint64_t encoding;
    if (size - offset < sizeof(encoding))
      return false;
    memcpy(&encoding, metrics + offset, sizeof(encoding));
    offset += sizeof(encoding);
    unsigned type = AMDGPU_METRICS_ATTR_TYPE(encoding);
    if (type >= AMDGPU_METRICS_TYPE_MAX)
      return false;
    unsigned instances = AMDGPU_METRICS_ATTR_INSTANCES(encoding);
    size_t values_size = attribute_type_size(type) * instances;
    if (size - offset < values_size)
      return false;
    if (instances > 0 && AMDGPU_METRICS_ATTR_ID(encoding) == id) {
      attribute->unit = AMDGPU_METRICS_ATTR_UNIT(encoding);
      attribute->type = type;
      attribute->instances = instances;
      attribute->values = metrics + offset;
      return true;
    }
    offset += values_size;
  }
  return false;
}

static uint64_t attribute_instance(const struct metrics_attribute *attribute, unsigned instance) {
  return attribute_value(attribute->values + instance * attribute_type_size(attribute->type), attribute->type);
}

static bool gpu_metrics_v1_9_pcie_link(const unsigned char *metrics, size_t size, nvtop_pcie_link *link) {
  struct metrics_attribute width, speed;
  if (!v1_9_find_attribute(metrics, size, AMDGPU_METRICS_ATTR_ID_PCIE_LINK_WIDTH, &width) ||
      width.unit != AMDGPU_METRICS_UNIT_NONE ||
      !v1_9_find_attribute(metrics, size, AMDGPU_METRICS_ATTR_ID_PCIE_LINK_SPEED, &speed) ||
      (speed.unit != AMDGPU_METRICS_UNIT_SPEED_2 && speed.unit != AMDGPU_METRICS_UNIT_SPEED_1))
    return false;
  uint64_t speed_value = attribute_instance(&speed, 0);
  if (speed.unit == AMDGPU_METRICS_UNIT_SPEED_1)
    speed_value = speed_value < UINT64_MAX / 10 ? speed_value * 10 : speed_value;
  return valid_link(attribute_instance(&width, 0), speed_value, link);
}

// Checks the header of a table, and returns the size it gives, 0 if the table cannot be decoded. Formats 2 and 3 are
// those of the APUs.
static size_t metrics_table_size(const void *metrics, size_t size, struct amdgpu_metrics_table_header *header) {
  if (size < sizeof(*header))
    return 0;
  memcpy(header, metrics, sizeof(*header));
  if (header->format_revision < 1 || header->format_revision > 3 || header->structure_size > size)
    return 0;
  return header->structure_size;
}

static bool is_apu_v2_1(const struct amdgpu_metrics_table_header *header, size_t size) {
  return header->format_revision == 2 && header->content_revision >= 1 && header->content_revision <= 4 &&
         size >= sizeof(struct amdgpu_gpu_metrics_v2_1_head);
}

static bool is_apu_v3_0(const struct amdgpu_metrics_table_header *header, size_t size) {
  return header->format_revision == 3 && header->content_revision == 0 &&
         size >= sizeof(struct amdgpu_gpu_metrics_v3_0_head);
}

// The firmware reads the link from the link controller of the GPU, so this is the link between the card and its
// slot. The revisions decoded are listed in the header. The fields hold all ones when the firmware does not fill them,
// and some kernels stored the PCIe generation instead of the speed: only exact link values are accepted.
bool amdgpu_gpu_metrics_pcie_link(const void *metrics, size_t size, nvtop_pcie_link *link) {
  struct amdgpu_metrics_table_header header;
  size = metrics_table_size(metrics, size, &header);
  if (!size || header.format_revision != 1) // The APU tables have no PCIe link
    return false;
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

static void add_engine_activity(struct amdgpu_metrics_engine_activity *activity, unsigned *sum, uint64_t value) {
  if (value > 100) // All ones for the engines the firmware does not report
    return;
  *sum += value;
  activity->busiest = value > activity->busiest ? value : activity->busiest;
  activity->engines++;
}

static void add_engine_activities(struct amdgpu_metrics_engine_activity *activity, unsigned *sum,
                                  const unsigned char *values, unsigned count) {
  for (unsigned i = 0; i < count; ++i) {
    uint16_t value;
    memcpy(&value, values + i * sizeof(value), sizeof(value));
    add_engine_activity(activity, sum, value);
  }
}

// The video engines of the dGPU tables
static bool dgpu_video_activity(const struct amdgpu_metrics_table_header *header, const unsigned char *table,
                                size_t size, struct amdgpu_metrics_engine_activity *activity, unsigned *sum) {
  switch (header->content_revision) {
  case 1:
  case 2:
  case 3: {
    struct amdgpu_gpu_metrics_v1_1_head head;
    if (size < sizeof(head))
      return false;
    memcpy(&head, table, sizeof(head));
    add_engine_activity(activity, sum, head.average_activities[2]);
    break;
  }
  case 5: {
    struct amdgpu_gpu_metrics_v1_5_head head;
    if (size < sizeof(head))
      return false;
    memcpy(&head, table, sizeof(head));
    for (unsigned i = 0; i < sizeof(head.vcn_activity) / sizeof(*head.vcn_activity); ++i)
      add_engine_activity(activity, sum, head.vcn_activity[i]);
    break;
  }
  case 7:
  case 8: {
    // The partitions are only laid out as in a 64-bit kernel table, which is larger than in a 32-bit one
    bool v1_7 = header->content_revision == 7;
    if (size < (v1_7 ? AMDGPU_METRICS_V1_7_SIZE : AMDGPU_METRICS_V1_8_SIZE))
      return false;
    size_t stride = v1_7 ? AMDGPU_METRICS_V1_7_XCP_STRIDE : AMDGPU_METRICS_V1_8_XCP_STRIDE;
    size_t vcn_busy = v1_7 ? AMDGPU_METRICS_V1_7_XCP_VCN_BUSY : AMDGPU_METRICS_V1_8_XCP_VCN_BUSY;
    for (unsigned xcp = 0; xcp < AMDGPU_METRICS_XCP_COUNT; ++xcp)
      add_engine_activities(activity, sum, table + AMDGPU_METRICS_V1_7_XCP_STATS + xcp * stride + vcn_busy,
                            AMDGPU_METRICS_XCP_VCN_COUNT);
    break;
  }
  default:
    if (header->content_revision < 9)
      return false;
    struct metrics_attribute vcn_busy;
    if (!v1_9_find_attribute(table, size, AMDGPU_METRICS_ATTR_ID_VCN_BUSY, &vcn_busy) ||
        vcn_busy.unit != AMDGPU_METRICS_UNIT_PERCENT)
      return false;
    for (unsigned i = 0; i < vcn_busy.instances; ++i)
      add_engine_activity(activity, sum, attribute_instance(&vcn_busy, i));
    break;
  }
  return true;
}

bool amdgpu_gpu_metrics_video_activity(const void *metrics, size_t size,
                                       struct amdgpu_metrics_engine_activity *activity) {
  struct amdgpu_metrics_table_header header;
  size = metrics_table_size(metrics, size, &header);
  if (!size)
    return false;
  const unsigned char *table = metrics;
  unsigned sum = 0;
  activity->busiest = 0;
  activity->engines = 0;
  if (header.format_revision != 1) {
    // The APUs report a single value for the whole video block. It is only decoded from v2.1, in hundredths of a
    // percent as its firmware headers say and as the driver of Phoenix divides it for its own sensor: Phoenix is the
    // only APU of v2.x with a shared encode and decode meter, which is all this value is used for. v2.2 to v2.4 are not
    // needed, and Van Gogh reports them in percent with its newer firmware. The unit of v3.0 depends on the driver and
    // the kernel version, so it is not decoded either: vcn_busy_percent reports it there.
    if (!is_apu_v2_1(&header, size) || header.content_revision != 1)
      return false;
    struct amdgpu_gpu_metrics_v2_1_head head;
    memcpy(&head, metrics, sizeof(head));
    if (head.average_mm_activity <= 10000)
      add_engine_activity(activity, &sum, (head.average_mm_activity + 50) / 100);
  } else if (!dgpu_video_activity(&header, table, size, activity, &sum)) {
    return false;
  }
  if (!activity->engines)
    return false;
  activity->average = (sum + activity->engines / 2) / activity->engines;
  return true;
}

bool amdgpu_gpu_metrics_pcie_bandwidth(const void *metrics, size_t size, uint64_t *gigabytes_per_second) {
  struct amdgpu_metrics_table_header header;
  size = metrics_table_size(metrics, size, &header);
  if (!size || header.format_revision != 1)
    return false;
  const unsigned char *table = metrics;
  uint64_t bandwidth;
  switch (header.content_revision) {
  case 5:
    if (size < AMDGPU_METRICS_V1_5_PCIE_BANDWIDTH_INST + sizeof(bandwidth))
      return false;
    memcpy(&bandwidth, table + AMDGPU_METRICS_V1_5_PCIE_BANDWIDTH_INST, sizeof(bandwidth));
    break;
  case 7:
  case 8:
    // Only laid out as in a 64-bit kernel table, which is larger than in a 32-bit one
    if (size < (header.content_revision == 7 ? AMDGPU_METRICS_V1_7_SIZE : AMDGPU_METRICS_V1_8_SIZE))
      return false;
    memcpy(&bandwidth, table + AMDGPU_METRICS_V1_7_PCIE_BANDWIDTH_INST, sizeof(bandwidth));
    break;
  default: {
    struct metrics_attribute attribute;
    if (header.content_revision < 9 ||
        !v1_9_find_attribute(table, size, AMDGPU_METRICS_ATTR_ID_PCIE_BANDWIDTH_INST, &attribute) ||
        attribute.unit != AMDGPU_METRICS_UNIT_BW_1)
      return false;
    bandwidth = attribute_instance(&attribute, 0);
    break;
  }
  }
  // All ones when the firmware does not report it; far above what a PCIe 6 x16 link carries is not a bandwidth either
  if (bandwidth > 1024)
    return false;
  *gigabytes_per_second = bandwidth;
  return true;
}

// A clock in MHz, or 0 for all ones (not reported) and implausible values
static unsigned clock_mhz(uint64_t value) { return value > 0 && value < 0xffff ? (unsigned)value : 0; }

// The highest of the clocks reported for several dies or engines
static unsigned highest_clock(const unsigned char *values, unsigned count) {
  unsigned highest = 0;
  for (unsigned i = 0; i < count; ++i) {
    uint16_t value;
    memcpy(&value, values + i * sizeof(value), sizeof(value));
    unsigned mhz = clock_mhz(value);
    highest = mhz > highest ? mhz : highest;
  }
  return highest;
}

static unsigned highest_attribute_clock(const unsigned char *metrics, size_t size, unsigned id) {
  struct metrics_attribute attribute;
  if (!v1_9_find_attribute(metrics, size, id, &attribute) || attribute.unit != AMDGPU_METRICS_UNIT_CLOCK_1)
    return 0;
  unsigned highest = 0;
  for (unsigned i = 0; i < attribute.instances; ++i) {
    unsigned mhz = clock_mhz(attribute_instance(&attribute, i));
    highest = mhz > highest ? mhz : highest;
  }
  return highest;
}

// v1.0 to v1.3: the current clocks are graphics, SoC, memory, then VCLK and DCLK of both video engines. RDNA 4 reports
// those of the first video engine for the second one as well.
static void dgpu_current_clocks(const uint16_t current_clocks[7], unsigned clocks[AMDGPU_METRICS_CLOCK_COUNT]) {
  clocks[AMDGPU_METRICS_CLOCK_SOC] = clock_mhz(current_clocks[1]);
  clocks[AMDGPU_METRICS_CLOCK_VIDEO0] = clock_mhz(current_clocks[3]);
  clocks[AMDGPU_METRICS_CLOCK_DECODE0] = clock_mhz(current_clocks[4]);
  clocks[AMDGPU_METRICS_CLOCK_VIDEO1] = clock_mhz(current_clocks[5]);
  clocks[AMDGPU_METRICS_CLOCK_DECODE1] = clock_mhz(current_clocks[6]);
}

bool amdgpu_gpu_metrics_clocks(const void *metrics, size_t size, unsigned clocks[AMDGPU_METRICS_CLOCK_COUNT]) {
  memset(clocks, 0, AMDGPU_METRICS_CLOCK_COUNT * sizeof(*clocks));
  struct amdgpu_metrics_table_header header;
  size = metrics_table_size(metrics, size, &header);
  if (!size)
    return false;
  const unsigned char *table = metrics;
  if (header.format_revision == 2) {
    if (!is_apu_v2_1(&header, size))
      return false;
    struct amdgpu_gpu_metrics_v2_1_head head;
    memcpy(&head, metrics, sizeof(head));
    // Renoir and Van Gogh report the current clocks, Rembrandt, Mendocino, Phoenix and the older Van Gogh firmware only
    // the averaged ones, in the order graphics, SoC, memory, fabric, VCLK and DCLK. The fabric clock is left out: all
    // but Renoir report the memory clock in its place.
    const uint16_t current[] = {head.current_socclk, head.current_vclk, head.current_dclk};
    const uint16_t averaged[] = {head.average_clocks[1], head.average_clocks[4], head.average_clocks[5]};
    const enum amdgpu_metrics_clock domains[] = {AMDGPU_METRICS_CLOCK_SOC, AMDGPU_METRICS_CLOCK_VIDEO0,
                                                 AMDGPU_METRICS_CLOCK_DECODE0};
    for (size_t i = 0; i < sizeof(domains) / sizeof(*domains); ++i)
      clocks[domains[i]] = current[i] != 0xffff ? clock_mhz(current[i]) : clock_mhz(averaged[i]);
  } else if (header.format_revision == 3) {
    if (!is_apu_v3_0(&header, size))
      return false;
    struct amdgpu_gpu_metrics_v3_0_head head; // Only time filtered clocks
    memcpy(&head, metrics, sizeof(head));
    clocks[AMDGPU_METRICS_CLOCK_SOC] = clock_mhz(head.average_socclk_frequency);
    clocks[AMDGPU_METRICS_CLOCK_FABRIC] = clock_mhz(head.average_fclk_frequency);
    clocks[AMDGPU_METRICS_CLOCK_VIDEO0] = clock_mhz(head.average_vclk_frequency);
    clocks[AMDGPU_METRICS_CLOCK_VPE] = clock_mhz(head.average_vpeclk_frequency);
  } else {
    switch (header.content_revision) {
    case 0:
      if (size >= sizeof(struct amdgpu_gpu_metrics_v1_0_head)) {
        struct amdgpu_gpu_metrics_v1_0_head head;
        memcpy(&head, metrics, sizeof(head));
        dgpu_current_clocks(head.current_clocks, clocks);
      } else if (size >= sizeof(struct amdgpu_gpu_metrics_v1_0_x86_32_head)) { // A table from a 32-bit x86 kernel
        struct amdgpu_gpu_metrics_v1_0_x86_32_head head;
        memcpy(&head, metrics, sizeof(head));
        dgpu_current_clocks(head.current_clocks, clocks);
      }
      break;
    case 1:
    case 2:
    case 3:
      if (size >= sizeof(struct amdgpu_gpu_metrics_v1_1_head)) {
        struct amdgpu_gpu_metrics_v1_1_head head;
        memcpy(&head, metrics, sizeof(head));
        dgpu_current_clocks(head.current_clocks, clocks);
      }
      break;
    case 5:
    case 7:
    case 8: {
      size_t socclk = AMDGPU_METRICS_V1_5_CURRENT_SOCCLK;
      size_t needed = socclk + 3 * AMDGPU_METRICS_CLOCK_INSTANCES * sizeof(uint16_t);
      if (header.content_revision != 5) {
        // Only laid out as in a 64-bit kernel table, which is larger than in a 32-bit one
        socclk = AMDGPU_METRICS_V1_7_CURRENT_SOCCLK;
        needed = header.content_revision == 7 ? AMDGPU_METRICS_V1_7_SIZE : AMDGPU_METRICS_V1_8_SIZE;
      }
      if (size < needed)
        return false;
      const size_t instances_size = AMDGPU_METRICS_CLOCK_INSTANCES * sizeof(uint16_t);
      clocks[AMDGPU_METRICS_CLOCK_SOC] = highest_clock(table + socclk, AMDGPU_METRICS_CLOCK_INSTANCES);
      clocks[AMDGPU_METRICS_CLOCK_VIDEO0] =
          highest_clock(table + socclk + instances_size, AMDGPU_METRICS_CLOCK_INSTANCES);
      clocks[AMDGPU_METRICS_CLOCK_DECODE0] =
          highest_clock(table + socclk + 2 * instances_size, AMDGPU_METRICS_CLOCK_INSTANCES);
      break;
    }
    default:
      if (header.content_revision < 9)
        return false;
      clocks[AMDGPU_METRICS_CLOCK_SOC] = highest_attribute_clock(table, size, AMDGPU_METRICS_ATTR_ID_CURRENT_SOCCLK);
      clocks[AMDGPU_METRICS_CLOCK_VIDEO0] = highest_attribute_clock(table, size, AMDGPU_METRICS_ATTR_ID_CURRENT_VCLK0);
      clocks[AMDGPU_METRICS_CLOCK_DECODE0] = highest_attribute_clock(table, size, AMDGPU_METRICS_ATTR_ID_CURRENT_DCLK0);
      break;
    }
  }
  for (unsigned i = 0; i < AMDGPU_METRICS_CLOCK_COUNT; ++i)
    if (clocks[i])
      return true;
  return false;
}

bool amdgpu_gpu_metrics_gfx_power(const void *metrics, size_t size, unsigned *milliwatts) {
  struct amdgpu_metrics_table_header header;
  size = metrics_table_size(metrics, size, &header);
  if (!size || !is_apu_v3_0(&header, size))
    return false;
  struct amdgpu_gpu_metrics_v3_0_head head;
  memcpy(&head, metrics, sizeof(head));
  // All ones when the firmware does not report it; an APU graphics block draws far less than 1 kW
  if (head.average_gfx_power > 1000000)
    return false;
  *milliwatts = head.average_gfx_power;
  return true;
}

bool amdgpu_gpu_metrics_dram_throughput(const void *metrics, size_t size, unsigned *reads, unsigned *writes) {
  struct amdgpu_metrics_table_header header;
  size = metrics_table_size(metrics, size, &header);
  if (!size || !is_apu_v3_0(&header, size))
    return false;
  struct amdgpu_gpu_metrics_v3_0_head head;
  memcpy(&head, metrics, sizeof(head));
  // All ones when the driver has no sample yet. The values are 16-bit: a throughput beyond 65535 MB/s does not fit, and
  // some drivers let it wrap around.
  if (head.average_dram_reads == 0xffff || head.average_dram_writes == 0xffff)
    return false;
  *reads = head.average_dram_reads;
  *writes = head.average_dram_writes;
  return true;
}

bool amdgpu_gpu_metrics_npu(const void *metrics, size_t size, struct amdgpu_metrics_npu *npu) {
  memset(npu, 0, sizeof(*npu));
  struct amdgpu_metrics_table_header header;
  size = metrics_table_size(metrics, size, &header);
  if (!size || !is_apu_v3_0(&header, size))
    return false;
  struct amdgpu_gpu_metrics_v3_0_head head;
  memcpy(&head, metrics, sizeof(head));
  unsigned sum = 0;
  for (unsigned i = 0; i < sizeof(head.average_ipu_activity) / sizeof(*head.average_ipu_activity); ++i)
    add_engine_activity(&npu->activity, &sum, head.average_ipu_activity[i]);
  if (npu->activity.engines) {
    npu->activity.average = (sum + npu->activity.engines / 2) / npu->activity.engines;
    npu->activity_valid = true;
  }
  if (head.average_ipu_power != 0xffff) { // Not reported
    npu->power = head.average_ipu_power;
    npu->power_valid = true;
  }
  npu->clock = clock_mhz(head.average_ipuclk_frequency);
  npu->clock_valid = npu->clock > 0;
  return npu->activity_valid || npu->power_valid || npu->clock_valid;
}
