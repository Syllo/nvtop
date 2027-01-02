/*
 *
 * Copyright (C) 2021-2022 Maxime Schmitt <maxime.schmitt91@gmail.com>
 *
 * This file is part of Nvtop.
 *
 * Nvtop is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * Nvtop is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with nvtop.  If not, see <http://www.gnu.org/licenses/>.
 *
 */

#ifndef EXTRACT_GPUINFO_COMMON_H__
#define EXTRACT_GPUINFO_COMMON_H__

#include <limits.h>
#include <stdbool.h>
#include <stdint.h>
#include <sys/types.h>

#include "list.h"
#include "nvtop/plot_information.h"
#include "nvtop/time.h"

#define STRINGIFY(x) STRINGIFY_HELPER_(x)
#define STRINGIFY_HELPER_(x) #x

#define IS_VALID(x, y) ((y)[(x) / CHAR_BIT] & (1 << ((x) % CHAR_BIT)))
#define SET_VALID(x, y) ((y)[(x) / CHAR_BIT] |= (1 << ((x) % CHAR_BIT)))
#define RESET_VALID(x, y) ((y)[(x) / CHAR_BIT] &= ~(1 << ((x) % CHAR_BIT)))
#define RESET_ALL(y) memset(y, 0, sizeof(y))

#define SET_VALUE(structPtr, field, value, prefix)                                                                     \
  do {                                                                                                                 \
    (structPtr)->field = (value);                                                                                      \
    SET_VALID(prefix##field##_valid, (structPtr)->valid);                                                              \
  } while (0)
#define INVALIDATE_VALUE(structPtr, field, prefix)                                                                     \
  do {                                                                                                                 \
    RESET_VALID(prefix##field##_valid, (structPtr)->valid);                                                            \
  } while (0)
#define VALUE_IS_VALID(structPtr, field, prefix) IS_VALID(prefix##field##_valid, (structPtr)->valid)

#define SET_GPUINFO_STATIC(structPtr, field, value) SET_VALUE(structPtr, field, value, gpuinfo_)
#define RESET_GPUINFO_STATIC(structPtr, field) INVALIDATE_VALUE(structPtr, field, gpuinfo_)
#define GPUINFO_STATIC_FIELD_VALID(structPtr, field) VALUE_IS_VALID(structPtr, field, gpuinfo_)
enum gpuinfo_static_info_valid {
  gpuinfo_device_name_valid = 0,
  gpuinfo_device_architecture_valid,
  gpuinfo_max_pcie_gen_valid,
  gpuinfo_max_pcie_link_width_valid,
  gpuinfo_temperature_shutdown_threshold_valid,
  gpuinfo_temperature_slowdown_threshold_valid,
  gpuinfo_temperature_mem_max_threshold_valid,
  gpuinfo_temperature_hotspot_slowdown_threshold_valid,
  gpuinfo_n_shared_cores_valid,
  gpuinfo_l2cache_size_valid,
  gpuinfo_n_exec_engines_valid,
  gpuinfo_engine_count_valid,
  gpuinfo_memory_type_valid,
  gpuinfo_apple_slot_valid,
  gpuinfo_mpx_die_index_valid,
  gpuinfo_c2c_link_count_valid,
  gpuinfo_nvlink_link_count_valid,
  gpuinfo_nvlink_version_valid,
  gpuinfo_static_info_count,
};

#define MAX_DEVICE_NAME 128
#define MAX_RESERVED_MEMORY_REGIONS 16
#define MAX_RESERVED_MEMORY_REGION_NAME 32

struct gpuinfo_reserved_memory_region {
  unsigned id;
  char name[MAX_RESERVED_MEMORY_REGION_NAME];
  unsigned long long size;
};

// Metrics shown in the two auxiliary utilization bars. Zero preserves the
// encode/decode display for backends that leave this field unset.
enum gpuinfo_auxiliary_utilization {
  gpuinfo_auxiliary_utilization_encode_decode = 0,
  gpuinfo_auxiliary_utilization_hvx_hmx,
};

struct gpuinfo_static_info {
  char device_name[MAX_DEVICE_NAME];
  char device_architecture[MAX_DEVICE_NAME];
  unsigned max_pcie_gen;
  unsigned max_pcie_link_width;
  unsigned temperature_shutdown_threshold; // Shutdown threshold in degrees Celsius
  unsigned temperature_slowdown_threshold; // Slowdown threshold in degrees Celsius
  unsigned temperature_mem_max_threshold;  // Device memory max operating temperature in degrees Celsius
  unsigned temperature_hotspot_slowdown_threshold; // Hotspot slowdown threshold in degrees Celsius
  unsigned n_shared_cores;
  unsigned l2cache_size; // In bytes
  unsigned n_exec_engines;
  unsigned engine_count;
  bool c2c_attachment;     // Attached over NVLink-C2C instead of PCIe
  bool mem_temp_sensor;    // Reports a device memory temperature (mem_temp)
  unsigned c2c_link_count; // Number of NVLink-C2C links, 0 when unknown or none
  // Valid when the device has NVLink: its active links, 0 when no bridge
  // connects it
  unsigned nvlink_link_count;
  unsigned nvlink_version; // NVLink version (e.g. 3 for NVLink 3.0)
  bool ecc_supported;      // Reports memory ECC error counts (ecc_corrected, ecc_uncorrected)
  bool integrated_graphics;
  enum gpuinfo_auxiliary_utilization auxiliary_utilization;
  bool encode_decode_shared; // Applies to the encode/decode auxiliary bars only
  bool memory_shared_with_host; // True if device memory is shared with the host (e.g. UMA)
  char memory_type[8];
  unsigned reserved_memory_region_count;
  struct gpuinfo_reserved_memory_region reserved_memory_regions[MAX_RESERVED_MEMORY_REGIONS];
  // Apple chassis metadata, populated by the macOS backend from the GPU's
  // IOPCIDevice. Other backends leave these invalid; do not read them unless
  // the matching *_valid bit is set. The PCI address itself goes through the
  // usual gpu_info.pdev field.
  // Chassis slot label published by Apple as AAPL,slot-name ("Slot-1" on a
  // MacPro7,1, "PCI Slot 2" on other Intel Macs). Multi-die cards share the
  // slot label; mpx_die_index disambiguates them.
  char apple_slot[32];
  // 0-indexed die position inside the slot, parsed from the GD<y> ACPI device
  // segment of the AMD driver path. 0 for single-die cards; 0 or 1 for a
  // W6800X/W6900X Duo.
  unsigned mpx_die_index;
  unsigned char valid[(gpuinfo_static_info_count + CHAR_BIT - 1) / CHAR_BIT];
};

#define SET_GPUINFO_DYNAMIC(structPtr, field, value) SET_VALUE(structPtr, field, value, gpuinfo_)
#define RESET_GPUINFO_DYNAMIC(structPtr, field) INVALIDATE_VALUE(structPtr, field, gpuinfo_)
#define GPUINFO_DYNAMIC_FIELD_VALID(structPtr, field) VALUE_IS_VALID(structPtr, field, gpuinfo_)
enum gpuinfo_dynamic_info_valid {
  gpuinfo_gpu_clock_speed_valid = 0,
  gpuinfo_gpu_clock_speed_max_valid,
  gpuinfo_mem_clock_speed_valid,
  gpuinfo_mem_clock_speed_max_valid,
  gpuinfo_gpu_util_rate_valid,
  gpuinfo_mem_util_rate_valid,
  gpuinfo_hvx_util_rate_valid,
  gpuinfo_hmx_util_rate_valid,
  gpuinfo_encoder_rate_valid,
  gpuinfo_decoder_rate_valid,
  gpuinfo_encoder_busiest_engine_rate_valid,
  gpuinfo_decoder_busiest_engine_rate_valid,
  gpuinfo_total_memory_valid,
  gpuinfo_free_memory_valid,
  gpuinfo_used_memory_valid,
  gpuinfo_reserved_memory_valid,
  gpuinfo_system_total_memory_valid,
  gpuinfo_system_free_memory_valid,
  gpuinfo_pcie_link_gen_valid,
  gpuinfo_pcie_link_width_valid,
  gpuinfo_pcie_rx_valid,
  gpuinfo_pcie_tx_valid,
  gpuinfo_pcie_throughput_valid,
  gpuinfo_fan_speed_valid,
  gpuinfo_fan_rpm_valid,
  gpuinfo_gpu_temp_valid,
  gpuinfo_gpu_hotspot_temp_valid,
  gpuinfo_mem_temp_valid,
  gpuinfo_power_draw_valid,
  gpuinfo_power_draw_max_valid,
  gpuinfo_effective_load_rate_valid,
  gpuinfo_gpu_util_busiest_engine_rate_valid,
  gpuinfo_multi_instance_mode_valid,
  gpuinfo_ecc_corrected_valid,
  gpuinfo_ecc_uncorrected_valid,
  gpuinfo_extra_clocks_valid,
  gpuinfo_nvlink_rx_valid,
  gpuinfo_nvlink_tx_valid,
  gpuinfo_nvlink_flit_errors_valid,
  gpuinfo_nvlink_crc_errors_valid,
  gpuinfo_nvlink_ecc_errors_valid,
  gpuinfo_dynamic_info_count,
};

// Clock domains a driver exposes on top of the graphics and memory ones, which
// have no vendor neutral meaning and are therefore carried with their name.
#define MAX_EXTRA_CLOCK_DOMAINS 8
#define EXTRA_CLOCK_NAME_LEN 8

struct gpuinfo_extra_clock {
  char name[EXTRA_CLOCK_NAME_LEN]; // Domain name as the vendor calls it
  unsigned int speed;              // Domain clock speed in MHz
  bool secondary;                  // True for the domains only shown on request
};

struct gpuinfo_dynamic_info {
  unsigned int gpu_clock_speed;       // Device clock speed in MHz
  unsigned int gpu_clock_speed_max;   // Maximum clock speed in MHz
  unsigned int mem_clock_speed;       // Device clock speed in MHz
  unsigned int mem_clock_speed_max;   // Maximum clock speed in MHz
  unsigned int gpu_util_rate;         // GPU utilization rate in %
  unsigned int mem_util_rate;         // MEM utilization rate in %
  unsigned int hvx_util_rate;         // Qualcomm NPU HVX utilization rate in %
  unsigned int hmx_util_rate;         // Qualcomm NPU HMX utilization rate in %
  unsigned int effective_load_rate;   // Effective load rate in %
  // Busiest engine behind gpu_util_rate when it averages several engines, in %. Only set by backends that measure
  // each engine.
  unsigned int gpu_util_busiest_engine_rate;
  unsigned int encoder_rate;          // Encoder utilization rate in %
  unsigned int decoder_rate;          // Decoder utilization rate in %
  // Busiest engine behind encoder_rate and decoder_rate when these average
  // several engines, in %. Only set by backends that measure each engine; a
  // shared encode/decode meter reads the decoder one, like decoder_rate.
  unsigned int encoder_busiest_engine_rate;
  unsigned int decoder_busiest_engine_rate;
  unsigned long long total_memory;    // Total memory (bytes)
  unsigned long long free_memory;     // Unallocated memory (bytes)
  unsigned long long used_memory;     // Allocated memory (bytes)
  unsigned long long reserved_memory; // Memory kept by the driver or firmware (bytes), can be part of used_memory
  unsigned long long system_total_memory; // Total system memory (bytes)
  unsigned long long system_free_memory;  // System memory available for allocation (bytes)
  unsigned long long ecc_corrected;   // Total correctable ECC errors
  unsigned long long ecc_uncorrected; // Total uncorrected ECC errors
  unsigned int pcie_link_gen;         // PCIe link generation used
  unsigned int pcie_link_width;       // PCIe line width used
  unsigned int pcie_rx;               // PCIe throughput in KB/s, the memory throughput of AMD APUs
  unsigned int pcie_tx;               // PCIe throughput in KB/s, the memory throughput of AMD APUs
  unsigned int pcie_throughput;       // PCIe throughput of both directions in KB/s, when not reported apart
  unsigned long long nvlink_rx;       // NVLink throughput over all the links in KiB/s
  unsigned long long nvlink_tx;       // NVLink throughput over all the links in KiB/s
  unsigned long long nvlink_flit_errors; // NVLink flit CRC errors over all the links since nvtop started
  unsigned long long nvlink_crc_errors;  // NVLink data CRC errors over all the links since nvtop started
  unsigned long long nvlink_ecc_errors;  // NVLink ECC data errors since nvtop started
  unsigned int fan_speed;             // Fan speed percentage
  unsigned int fan_rpm;               // Fan speed RPM
  unsigned int gpu_temp;              // GPU temperature °Celsius (die/edge sensor)
  unsigned int gpu_hotspot_temp;      // Temperature of the hottest point of the GPU die °Celsius
  unsigned int mem_temp;              // Device memory temperature °Celsius
  unsigned int power_draw;            // Power usage in milliwatts
  unsigned int power_draw_max;        // Max power usage in milliwatts
  bool multi_instance_mode;           // True if the GPU is in multi-instance mode
  unsigned int extra_clock_count;     // Number of populated entries in extra_clocks
  struct gpuinfo_extra_clock extra_clocks[MAX_EXTRA_CLOCK_DOMAINS];
  unsigned char valid[(gpuinfo_dynamic_info_count + CHAR_BIT - 1) / CHAR_BIT];
};

struct gpuinfo_memory_display {
  unsigned long long total_memory; // bytes
  unsigned long long used_memory;  // bytes
  unsigned long long free_memory;  // bytes
  unsigned int mem_util_rate;      // percent
  bool total_memory_valid;
  bool used_memory_valid;
  bool free_memory_valid;
  bool mem_util_rate_valid;
  bool system_memory; // True for the system RAM fallback
};

// The work of a process: graphical, compute and video are bits that combine,
// any of them or several. Idle is not a bit: a process that did no work.
enum gpu_process_type {
  gpu_process_unknown = 0, // The driver does not tell what the process does
  gpu_process_graphical = 1,
  gpu_process_compute = 2,
  gpu_process_graphical_compute = gpu_process_graphical | gpu_process_compute,
  gpu_process_video = 4, // Encoding or decoding
  gpu_process_all_work = gpu_process_graphical | gpu_process_compute | gpu_process_video,
  gpu_process_idle = 8, // Has the device open but no recorded engine work
};

// The work bits of a process of this type, none for idle or unknown
static inline unsigned gpu_process_type_work(enum gpu_process_type type) {
  return type <= gpu_process_all_work ? (unsigned)type : 0u;
}

// Whether a process of this type does this work: graphical, compute or video
static inline bool gpu_process_type_includes(enum gpu_process_type type, enum gpu_process_type work) {
  return gpu_process_type_work(type) & (unsigned)work;
}

// The type of a process made of two clients (or samples) of these types: the
// work of both, else unknown over idle, as an unreadable client may have
// done work.
static inline enum gpu_process_type gpu_process_type_merge(enum gpu_process_type left, enum gpu_process_type right) {
  unsigned work = gpu_process_type_work(left) | gpu_process_type_work(right);
  if (work)
    return (enum gpu_process_type)work;
  if (left == gpu_process_unknown || right == gpu_process_unknown)
    return gpu_process_unknown;
  return gpu_process_idle;
}

#define SET_GPUINFO_PROCESS(structPtr, field, value) SET_VALUE(structPtr, field, value, gpuinfo_process_)
#define RESET_GPUINFO_PROCESS(structPtr, field) INVALIDATE_VALUE(structPtr, field, gpuinfo_process_)
#define GPUINFO_PROCESS_FIELD_VALID(structPtr, field) VALUE_IS_VALID(structPtr, field, gpuinfo_process_)
enum gpuinfo_process_info_valid {
  gpuinfo_process_cmdline_valid,
  gpuinfo_process_user_name_valid,
  gpuinfo_process_gfx_engine_used_valid,
  gpuinfo_process_compute_engine_used_valid,
  gpuinfo_process_enc_engine_used_valid,
  gpuinfo_process_dec_engine_used_valid,
  gpuinfo_process_gpu_usage_valid,
  gpuinfo_process_encode_usage_valid,
  gpuinfo_process_decode_usage_valid,
  gpuinfo_process_gpu_memory_usage_valid,
  gpuinfo_process_gpu_memory_percentage_valid,
  gpuinfo_process_gpu_memory_shared_valid,
  gpuinfo_process_cpu_usage_valid,
  gpuinfo_process_cpu_time_valid,
  gpuinfo_process_elapsed_time_valid,
  gpuinfo_process_cpu_memory_virt_valid,
  gpuinfo_process_cpu_memory_res_valid,
  gpuinfo_process_gpu_cycles_valid,
  gpuinfo_process_sample_delta_valid,
  gpuinfo_process_engine_usage_valid,
  gpuinfo_process_info_count
};

// Usage of each engine of a process, for the backends whose engines run at the
// same time: adding the engines up would count the overlap twice, so the
// processes are added engine by engine and the busiest engine gives the usage.
// Sized for the largest such backend (V3D); raise it if another one needs more.
enum { gpu_usage_engine_count = 4 };

struct gpu_engine_usage {
  double percent[gpu_usage_engine_count];
};

static inline void gpu_engine_usage_add(struct gpu_engine_usage *total, const struct gpu_engine_usage *sample) {
  for (unsigned engine = 0; engine < gpu_usage_engine_count; ++engine)
    total->percent[engine] += sample->percent[engine];
}

static inline unsigned gpu_engine_usage_busiest(const struct gpu_engine_usage *usage) {
  double busiest = 0.;
  for (unsigned engine = 0; engine < gpu_usage_engine_count; ++engine)
    if (usage->percent[engine] > busiest)
      busiest = usage->percent[engine];
  return busiest >= 100. ? 100 : (unsigned)(busiest + 0.5);
}

struct gpu_process {
  enum gpu_process_type type;
  pid_t pid;                           // Process ID
  char *cmdline;                       // Process User Name
  char *user_name;                     // Process User Name
  uint64_t sample_delta;               // Time spent between two successive samples
  uint64_t gfx_engine_used;            // Time in nanoseconds this process spent using the GPU gfx
  uint64_t compute_engine_used;        // Time in nanoseconds this process spent using the GPU compute
  uint64_t enc_engine_used;            // Time in nanoseconds this process spent using the GPU encoder
  uint64_t dec_engine_used;            // Time in nanoseconds this process spent using the GPU decoder
  uint64_t gpu_cycles;                 // Number of GPU cycles spent in the GPU gfx engine
  unsigned gpu_usage;                  // Percentage of GPU used by the process
  unsigned encode_usage;               // Percentage of GPU encoder used by the process
  unsigned decode_usage;               // Percentage of GPU decoder used by the process
  unsigned long long gpu_memory_usage; // Memory used by the process
  unsigned gpu_memory_percentage;      // Percentage of the total device memory
                                       // consumed by the process
  unsigned long long gpu_memory_shared; // Shared part of gpu_memory_usage, summed
                                        // over the DRM clients of the process
  // Largest shared part of one DRM client of this process. Used to count the
  // shared buffers once when deriving device-wide memory.
  unsigned long long gpu_memory_shared_max;
  unsigned cpu_usage;
  double cpu_time;     // CPU time consumed by the process, in seconds
  double elapsed_time; // Time since the process started, in seconds
  unsigned long cpu_memory_virt;
  unsigned long cpu_memory_res;
  // SR-IOV function the process runs on: 0 for the device itself (or its PF),
  // N for VF N (see gpu_info.sriov_functions)
  unsigned sriov_function;
  struct gpu_engine_usage engine_usage;
  unsigned char valid[(gpuinfo_process_info_count + CHAR_BIT - 1) / CHAR_BIT];
};

struct gpu_info;

// Compute unit a vendor's devices expose. gpu_processing_unit_gpu is 0 so that
// vendors not setting it (or zero-initialized structs) default to "GPU".
enum gpu_processing_unit {
  gpu_processing_unit_gpu = 0,
  gpu_processing_unit_npu,
  gpu_processing_unit_ppu,
  gpu_processing_unit_hpu,
  gpu_processing_unit_count,
};

struct gpu_vendor {
  struct list_head list;

  // The core attempts backend discovery once at startup through init() and
  // get_device_handles(). It does not retry initialization when a driver is
  // unavailable or no devices are reported; discovering devices absent then
  // requires an nvtop restart. Backends may recover access to devices already
  // returned by get_device_handles() during subsequent refreshes.
  bool (*init)(void);
  void (*shutdown)(void);

  const char *(*last_error_string)(void);

  bool (*get_device_handles)(struct list_head *devices, unsigned *count);

  void (*populate_static_info)(struct gpu_info *gpu_info);
  void (*refresh_dynamic_info)(struct gpu_info *gpu_info);
  void (*refresh_utilisation_rate)(struct gpu_info *gpu_info);

  void (*refresh_running_processes)(struct gpu_info *gpu_info);
  // Optional: called when the device starts or stops being monitored, so the
  // backend can release what it only needs while refreshing the device (e.g.
  // perf counters that keep the device awake).
  void (*set_monitored)(struct gpu_info *gpu_info, bool monitored);
  // Optional: called when nvtop is about to start refreshing the device: for
  // all the devices once they are set up, with the same time, then for a device
  // when it becomes monitored. Discovery may have woken the device: a backend
  // pacing its reads to let the device sleep reads it for the hold that follows.
  void (*start_pacing)(struct gpu_info *gpu_info, nvtop_time start);
  char *name;
  enum gpu_processing_unit processing_unit; // defaults to gpu_processing_unit_gpu
  // Optional: the metrics the charts of a device show by default, at most 4
  // shown, and their count in count. NULL, or no function, for those of
  // nvtop. Called before populate_static_info, so not to depend on the static
  // info.
  const enum plot_information *(*default_plots)(const struct gpu_info *gpu_info, unsigned *count);
};

// Zero-initialized devices default to running when the backend does not report runtime PM state.
enum gpu_runtime_state {
  gpu_runtime_state_running = 0,
  gpu_runtime_state_suspending,
  gpu_runtime_state_suspended,
};

#define PDEV_LEN 16

// One SR-IOV function of a PF (see gpu_info.sriov_functions). A value is only
// shown when its valid flag is set: the activity of a function needs counters
// the PF may not expose, and the memory of a VF is only known when its driver
// runs on the host. memory_valid means both the total and the used memory
// are known; total_memory_valid, the total alone.
struct gpu_sriov_function {
  char pdev[PDEV_LEN];
  char driver[16]; // Driver bound to the function (e.g. "xe", "vfio-pci"), empty if none
  bool gpu_util_valid, encoder_valid, decoder_valid, memory_valid, total_memory_valid;
  unsigned gpu_util_rate, encoder_rate, decoder_rate;
  unsigned long long total_memory, used_memory;
};

struct gpu_info {
  struct list_head list;
  struct gpu_vendor *vendor;
  struct gpuinfo_static_info static_info;
  struct gpuinfo_dynamic_info dynamic_info;
  unsigned processes_count;
  // A fresh process query succeeded, including an empty result. This does not
  // imply that each process exposes memory usage; check its validity flag.
  // Backends that cannot establish query success leave this false.
  bool processes_query_succeeded;
  struct gpu_process *processes;
  unsigned processes_array_size;
  char pdev[PDEV_LEN];
  // SR-IOV functions of a physical function (PF) with virtual functions (VFs)
  // enabled, filled in by the backend: entry 0 is the PF's own work, entry N is
  // VF N. The device itself reports the whole GPU. Its VFs are not devices of
  // their own; their processes are listed with the PF's (see
  // gpu_process.sriov_function). 0 and NULL for any other device.
  unsigned sriov_function_count;
  struct gpu_sriov_function *sriov_functions;
  // Set by the backend when this refresh measured gpu_util_rate for the whole
  // device (e.g. from hardware counters): the value is then kept as is rather
  // than raised to the sum of the processes, which can count the time of
  // overlapping engines twice.
  bool gpu_util_rate_measured;
  // Set by the backend when this refresh leaves the device alone, so that it can
  // fall or stay asleep (runtime suspend): reading its sensors, querying it or
  // reading the fdinfo of its clients would wake it up. The fdinfo sweep then
  // lists its clients without their usage. While the device is still running
  // (a grace period), the backend can fill in the values of its last read.
  bool device_reads_skipped;
  // Runtime PM state reported by the backend
  enum gpu_runtime_state runtime_state;
  // Set for the devices read back from a snapshot, which have no backend to
  // ask: what the backend would answer (see struct gpuinfo_imported). NULL for
  // the devices of a backend.
  struct gpuinfo_imported *imported;
};

// Short 3-character label for a processing unit (e.g. "GPU", "NPU")
static inline const char *processing_unit_name(enum gpu_processing_unit unit) {
  static const char *const names[gpu_processing_unit_count] = {"GPU", "NPU", "PPU", "HPU"};
  return (unsigned)unit < gpu_processing_unit_count ? names[unit] : names[gpu_processing_unit_gpu];
}

#define DEVICE_UNIT_NAME(dev) processing_unit_name((dev)->vendor->processing_unit)

void register_gpu_vendor(struct gpu_vendor *vendor);

bool extract_drm_fdinfo_key_value(char *buf, char **key, char **val);
// Parse a size printed by drm_fdinfo_print_size() or drm_print_memory_stats():
// a number of bytes (bare or B), KiB, kB, MiB, GiB or TiB, the unit optionally
// preceded by spaces. Rejects signs, unknown units and out-of-range values.
bool extract_drm_fdinfo_size(const char *val, unsigned long long *bytes);

void gpuinfo_refresh_utilisation_rate(struct gpu_info *gpu_info);

// Fill only system_total_memory and system_free_memory from /proc/meminfo.
// GPU counters remain independent of these system-wide measurements.
void gpuinfo_refresh_system_memory(struct gpuinfo_dynamic_info *dynamic_info);
// Derive shared GPU memory from the current process list and system availability.
void gpuinfo_fix_shared_memory_from_process_info(struct gpu_info *device);
bool gpuinfo_get_system_used_memory(const struct gpuinfo_dynamic_info *dynamic_info, unsigned long long *used);
// Return memory values for display. A device sharing its memory with the host
// shows the system RAM when its GPU accounting is unavailable, or when
// prefer_system_memory is set. Does not modify the device.
struct gpuinfo_memory_display gpuinfo_get_memory_display(const struct gpu_info *device, bool prefer_system_memory);

// Appends a vendor specific clock domain to the dynamic info, ignoring the call
// once MAX_EXTRA_CLOCK_DOMAINS of them have been reported. A secondary domain is
// one the user has to ask for, for domains that say little about how the GPU is
// performing.
void gpuinfo_add_extra_clock(struct gpuinfo_dynamic_info *dynamic_info, const char *name, unsigned int speed_mhz,
                             bool secondary);

// fdinfo DRM interface names common to multiple drivers
extern const char drm_pdev[];
extern const char drm_client_id[];

// Some drivers (e.g. i915) account the busy time in chunks, so it can advance by a bit more than the time between two
// measurements. Cap the result at 100% instead of reporting more than the engine can do.
inline unsigned busy_usage_from_time_usage_round(uint64_t current_use_ns, uint64_t previous_use_ns,
                                                 uint64_t time_between_measurement) {
  // Without an elapsed time no rate can be derived; avoid dividing by zero.
  if (time_between_measurement == 0)
    return 0;
  uint64_t busy_time = current_use_ns - previous_use_ns;
  if (busy_time > time_between_measurement)
    return 100;
  return (busy_time * UINT64_C(100) + time_between_measurement / UINT64_C(2)) / time_between_measurement;
}

unsigned nvtop_pcie_gen_from_link_speed(unsigned linkSpeed);

// What the vendor gives for a device read back from a snapshot
// (gpu_info.imported)
struct gpuinfo_imported {
  char vendor_name[64]; // The name of the vendor, empty if unknown
  enum gpu_processing_unit processing_unit;
  // The metrics its charts show by default, when the snapshot gives them
  // rather than leave those of nvtop
  bool has_default_plots;
  unsigned default_plots_count;
  enum plot_information default_plots[plot_information_count];
  // The device is not in the latest update: it has no readings, and its charts
  // wait rather than record a sample
  bool missing;
};

// The name of the vendor of a device, NULL if unknown
static inline const char *gpuinfo_vendor_name(const struct gpu_info *gpu_info) {
  if (gpu_info->imported)
    return gpu_info->imported->vendor_name[0] ? gpu_info->imported->vendor_name : NULL;
  return gpu_info->vendor ? gpu_info->vendor->name : NULL;
}

// The metrics the charts of a device show by default, as its backend gives
// them, and their count in count. NULL, with a count of 0, for those of nvtop.
static inline const enum plot_information *gpuinfo_default_plots(const struct gpu_info *gpu_info, unsigned *count) {
  const enum plot_information *plots = NULL;
  *count = 0;
  if (gpu_info->imported) {
    if (gpu_info->imported->has_default_plots) {
      plots = gpu_info->imported->default_plots;
      *count = gpu_info->imported->default_plots_count;
    }
  } else if (gpu_info->vendor && gpu_info->vendor->default_plots) {
    plots = gpu_info->vendor->default_plots(gpu_info, count);
    if (!plots)
      *count = 0;
  }
  return plots;
}

// NVLink probe, from the static NVLink fields of each device: call before
// initialize_curses so the layout only makes room for NVLink when a monitored
// GPU has it
bool nvtop_probe_nvlink_list(struct list_head *devices);

// ECC probe, from the static ecc_supported of each device: call before
// initialize_curses so the layout only reserves room for the ECC field when a
// monitored GPU actually supports ECC.
bool nvtop_probe_ecc_list(struct list_head *devices);

// Memory temperature probe, from the static mem_temp_sensor of each device: call
// before initialize_curses so the memory clock field only reserves room for the
// memory temperature when a monitored GPU reports one.
bool nvtop_probe_mem_temp_list(struct list_head *devices);

// Asks nvtop to exit once the current refresh is done, e.g. when the devices
// changed in a way nvtop does not follow. The message is printed once the
// terminal is restored. The first request wins.
void gpuinfo_request_exit(const char *message);
// The message of the exit request, or NULL if no exit was requested.
const char *gpuinfo_exit_request(void);

#endif // EXTRACT_GPUINFO_COMMON_H__
