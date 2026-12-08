/*
 *
 * Copyright (C) 2021-2024 Maxime Schmitt <maxime.schmitt91@gmail.com>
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

#include "nvtop/common.h"
#include "nvtop/extract_gpuinfo_common.h"
#include "nvtop/time.h"

#include <dlfcn.h>
#include <errno.h>
#include <limits.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#ifdef TEGRA_SUPPORT
#include <dirent.h>
#include <sys/stat.h>
#include <unistd.h>
#endif

// We do NOT include nvml.h — nvtop uses dlsym function pointers for all NVML
// functions, and including nvml.h would conflict with those declarations.
// Instead, we manually declare nvmlFieldValue_t and its dependencies here.
// This satisfies the maintainer's requirement to use the proper struct type
// instead of raw memcpy offsets, without breaking the dlsym architecture.

// Core NVML types needed throughout the file (from nvml.h — cannot include directly
// due to dlsym function pointer conflicts with nvtop's architecture).

// NVML return codes used by the backend and its injected-driver tests.
typedef enum nvmlReturn_enum {
  NVML_SUCCESS = 0,
  NVML_ERROR_UNINITIALIZED = 1,
  NVML_ERROR_INVALID_ARGUMENT = 2,
  NVML_ERROR_NOT_SUPPORTED = 3,
  NVML_ERROR_NO_PERMISSION = 4,
  NVML_ERROR_NOT_FOUND = 6,
  NVML_ERROR_INSUFFICIENT_SIZE = 7,
  NVML_ERROR_FUNCTION_NOT_FOUND = 13,
  NVML_ERROR_UNKNOWN = 999,
} nvmlReturn_t;

// Opaque device handle (nvml.h defines as struct nvmlDevice_st*)
typedef struct nvmlDevice_st *nvmlDevice_t;

// nvmlFieldValue_t and its dependencies (manually declared to avoid including nvml.h).
// These match nvml.h struct/enum definitions from CUDA 12.x.
typedef enum nvmlValueType_enum {
  NVML_VALUE_TYPE_DOUBLE = 0,
  NVML_VALUE_TYPE_UNSIGNED_INT = 1,
  NVML_VALUE_TYPE_UNSIGNED_LONG = 2,
  NVML_VALUE_TYPE_UNSIGNED_LONG_LONG = 3,
  NVML_VALUE_TYPE_SIGNED_LONG_LONG = 4,
  NVML_VALUE_TYPE_SIGNED_INT = 5,
  NVML_VALUE_TYPE_UNSIGNED_SHORT = 6,
  NVML_VALUE_TYPE_COUNT
} nvmlValueType_t;

typedef union nvmlValue_st {
  double dVal;
  int siVal;
  unsigned int uiVal;
  unsigned long ulVal;
  unsigned long long ullVal;
  signed long long sllVal;
  unsigned short usVal;
} nvmlValue_t;

typedef struct nvmlFieldValue_st {
  unsigned int fieldId;
  unsigned int scopeId;
  long long timestamp;
  long long latencyUsec;
  nvmlValueType_t valueType;
  nvmlReturn_t nvmlReturn;
  nvmlValue_t value;
} nvmlFieldValue_t;

// NVML field IDs for NVLink throughput and CRC corrections (from nvml.h)
#ifndef NVML_FI_DEV_NVLINK_THROUGHPUT_DATA_TX
#define NVML_FI_DEV_NVLINK_THROUGHPUT_DATA_TX 138
#endif
#ifndef NVML_FI_DEV_NVLINK_THROUGHPUT_DATA_RX
#define NVML_FI_DEV_NVLINK_THROUGHPUT_DATA_RX 139
#endif
#ifndef NVML_FI_DEV_NVLINK_CRC_FLIT_ERROR_COUNT_TOTAL
#define NVML_FI_DEV_NVLINK_CRC_FLIT_ERROR_COUNT_TOTAL 38
#endif
#ifndef NVML_FI_DEV_NVLINK_CRC_DATA_ERROR_COUNT_TOTAL
#define NVML_FI_DEV_NVLINK_CRC_DATA_ERROR_COUNT_TOTAL 45
#endif
#ifndef NVML_FI_DEV_MEMORY_TEMP
#define NVML_FI_DEV_MEMORY_TEMP 82
#endif
#ifndef NVML_FI_DEV_NVLINK_ECC_DATA_ERROR_COUNT_TOTAL
#define NVML_FI_DEV_NVLINK_ECC_DATA_ERROR_COUNT_TOTAL 160
#endif

// Init and shutdown

static nvmlReturn_t (*nvmlInit)(void);

static nvmlReturn_t (*nvmlShutdown)(void);

// Static information and helper functions

static nvmlReturn_t (*nvmlDeviceGetCount)(unsigned int *deviceCount);

static nvmlReturn_t (*nvmlDeviceGetHandleByIndex)(unsigned int index, nvmlDevice_t *device);

static const char *(*nvmlErrorString)(nvmlReturn_t);

static nvmlReturn_t (*nvmlDeviceGetName)(nvmlDevice_t device, char *name, unsigned int length);

static nvmlReturn_t (*nvmlDeviceGetArchitecture)(nvmlDevice_t device, unsigned int *arch);

typedef struct {
  char busIdLegacy[16];
  unsigned int domain;
  unsigned int bus;
  unsigned int device;
  unsigned int pciDeviceId;
  // Added in NVML 2.285 API
  unsigned int pciSubSystemId;
  char busId[32];
} nvmlPciInfo_t;

static nvmlReturn_t (*nvmlDeviceGetPciInfo)(nvmlDevice_t device, nvmlPciInfo_t *pciInfo);

static nvmlReturn_t (*nvmlDeviceGetMaxPcieLinkGeneration)(nvmlDevice_t device, unsigned int *maxLinkGen);

static nvmlReturn_t (*nvmlDeviceGetMaxPcieLinkWidth)(nvmlDevice_t device, unsigned int *maxLinkWidth);

typedef enum {
  NVML_TEMPERATURE_THRESHOLD_SHUTDOWN = 0,
  NVML_TEMPERATURE_THRESHOLD_SLOWDOWN = 1,
  NVML_TEMPERATURE_THRESHOLD_MEM_MAX = 2,
  NVML_TEMPERATURE_THRESHOLD_GPU_MAX = 3,
  NVML_TEMPERATURE_THRESHOLD_ACOUSTIC_MIN = 4,
  NVML_TEMPERATURE_THRESHOLD_ACOUSTIC_CURR = 5,
  NVML_TEMPERATURE_THRESHOLD_ACOUSTIC_MAX = 6,
} nvmlTemperatureThresholds_t;

static nvmlReturn_t (*nvmlDeviceGetTemperatureThreshold)(nvmlDevice_t device, nvmlTemperatureThresholds_t thresholdType,
                                                         unsigned int *temp);

// Dynamic information extraction

typedef enum {
  NVML_CLOCK_GRAPHICS = 0,
  NVML_CLOCK_SM = 1,
  NVML_CLOCK_MEM = 2,
  NVML_CLOCK_VIDEO = 3,
} nvmlClockType_t;

static nvmlReturn_t (*nvmlDeviceGetClockInfo)(nvmlDevice_t device, nvmlClockType_t type, unsigned int *clock);

static nvmlReturn_t (*nvmlDeviceGetMaxClockInfo)(nvmlDevice_t device, nvmlClockType_t type, unsigned int *clock);

typedef struct {
  unsigned int gpu;
  unsigned int memory;
} nvmlUtilization_t;

static nvmlReturn_t (*nvmlDeviceGetUtilizationRates)(nvmlDevice_t device, nvmlUtilization_t *utilization);

typedef struct {
  unsigned long long total;
  unsigned long long free;
  unsigned long long used;
} nvmlMemory_v1_t;

typedef struct {
  unsigned int version;
  unsigned long long total;
  unsigned long long reserved;
  unsigned long long free;
  unsigned long long used;
} nvmlMemory_v2_t;

static nvmlReturn_t (*nvmlDeviceGetMemoryInfo)(nvmlDevice_t device, nvmlMemory_v1_t *memory);
static nvmlReturn_t (*nvmlDeviceGetMemoryInfo_v2)(nvmlDevice_t device, nvmlMemory_v2_t *memory);

static nvmlReturn_t (*nvmlDeviceGetCurrPcieLinkGeneration)(nvmlDevice_t device, unsigned int *currLinkGen);

static nvmlReturn_t (*nvmlDeviceGetCurrPcieLinkWidth)(nvmlDevice_t device, unsigned int *currLinkWidth);

// Bus type of the device (nvmlBusType_t in nvml.h, which is not included here).
// SoCs may also expose a synthetic PCIe bus; check C2C mode as well.
// The function may be absent on older drivers.
#define NVML_BUS_TYPE_PCIE 2
static nvmlReturn_t (*nvmlDeviceGetBusType)(nvmlDevice_t device, unsigned int *type);

// nvmlC2cModeInfo_v1_t from nvml.h. The query is optional on older drivers.
typedef struct {
  unsigned int isC2cEnabled;
} nvmlC2cModeInfo_v1_t;

static nvmlReturn_t (*nvmlDeviceGetC2cModeInfoV)(nvmlDevice_t device, nvmlC2cModeInfo_v1_t *info);

// NVLink-C2C link count from nvml.h, queried through nvmlDeviceGetFieldValues.
// A C2C link replaces the PCIe link between the GPU and the CPU on SoCs such
// as GB10, where the PCIe link queries answer with placeholder values.
#define NVML_FI_DEV_C2C_LINK_COUNT 170

typedef enum {
  NVML_PCIE_UTIL_TX_BYTES = 0,
  NVML_PCIE_UTIL_RX_BYTES = 1,
} nvmlPcieUtilCounter_t;

static nvmlReturn_t (*nvmlDeviceGetPcieThroughput)(nvmlDevice_t device, nvmlPcieUtilCounter_t counter,
                                                   unsigned int *value);

static nvmlReturn_t (*nvmlDeviceGetFanSpeed)(nvmlDevice_t device, unsigned int *speed);

// Optional per-fan APIs. Used to report the maximum speed across all fans:
// some cards expose several fan sockets but only some of them are actually
// plugged, the unplugged ones reporting 0%.
static nvmlReturn_t (*nvmlDeviceGetNumFans)(nvmlDevice_t device, unsigned int *numFans);
static nvmlReturn_t (*nvmlDeviceGetFanSpeed_v2)(nvmlDevice_t device, unsigned int fan, unsigned int *speed);

typedef enum {
  NVML_TEMPERATURE_GPU = 0,
  NVML_TEMPERATURE_GPU_MAX = 1, // Hottest part of the GPU die (hotspot), since NVML 13.4
} nvmlTemperatureSensors_t;

typedef struct {
  unsigned int version;
  nvmlTemperatureSensors_t sensorType;
  int temperature;
} nvmlTemperature_v1_t;

// Optional, absent from older drivers
static nvmlReturn_t (*nvmlDeviceGetTemperatureV)(nvmlDevice_t device, nvmlTemperature_v1_t *temperature);

typedef enum {
  NVML_MEMORY_ERROR_TYPE_CORRECTED = 0,
  NVML_MEMORY_ERROR_TYPE_UNCORRECTED = 1,
} nvmlMemoryErrorType_t;

typedef enum {
  NVML_VOLATILE_ECC = 0,
  NVML_AGGREGATE_ECC = 1,
} nvmlEccCounterType_t;

static nvmlReturn_t (*nvmlDeviceGetTemperature)(nvmlDevice_t device, nvmlTemperatureSensors_t sensorType,
                                                unsigned int *temp);

static nvmlReturn_t (*nvmlDeviceGetPowerUsage)(nvmlDevice_t device, unsigned int *power);

static nvmlReturn_t (*nvmlDeviceGetEnforcedPowerLimit)(nvmlDevice_t device, unsigned int *limit);

static nvmlReturn_t (*nvmlDeviceGetTotalEccErrors)(nvmlDevice_t device, nvmlMemoryErrorType_t errorType,
                                                   nvmlEccCounterType_t counterType, unsigned long long *eccCounts);

static nvmlReturn_t (*nvmlDeviceGetEncoderUtilization)(nvmlDevice_t device, unsigned int *utilization,
                                                       unsigned int *samplingPeriodUs);

static nvmlReturn_t (*nvmlDeviceGetDecoderUtilization)(nvmlDevice_t device, unsigned int *utilization,
                                                       unsigned int *samplingPeriodUs);

// Processes running on GPU

typedef struct {
  unsigned int pid;
  unsigned long long usedGpuMemory;
} nvmlProcessInfo_v1_t;

typedef struct {
  unsigned int pid;
  unsigned long long usedGpuMemory;
  unsigned int gpuInstanceId;
  unsigned int computeInstanceId;
} nvmlProcessInfo_v2_t;

typedef struct {
  unsigned int pid;
  unsigned long long usedGpuMemory;
  unsigned int gpuInstanceId;
  unsigned int computeInstanceId;
  // This is present in https://github.com/NVIDIA/DCGM/blob/master/sdk/nvidia/nvml/nvml.h#L294 but not the latest driver nvml.h
  // unsigned long long usedGpuCcProtectedMemory;
} nvmlProcessInfo_v3_t;

static nvmlReturn_t (*nvmlDeviceGetGraphicsRunningProcesses_v1)(nvmlDevice_t device, unsigned int *infoCount,
                                                                nvmlProcessInfo_v1_t *infos);
static nvmlReturn_t (*nvmlDeviceGetGraphicsRunningProcesses_v2)(nvmlDevice_t device, unsigned int *infoCount,
                                                                nvmlProcessInfo_v2_t *infos);
static nvmlReturn_t (*nvmlDeviceGetGraphicsRunningProcesses_v3)(nvmlDevice_t device, unsigned int *infoCount,
                                                                nvmlProcessInfo_v3_t *infos);

static nvmlReturn_t (*nvmlDeviceGetComputeRunningProcesses_v1)(nvmlDevice_t device, unsigned int *infoCount,
                                                               nvmlProcessInfo_v1_t *infos);
static nvmlReturn_t (*nvmlDeviceGetComputeRunningProcesses_v2)(nvmlDevice_t device, unsigned int *infoCount,
                                                               nvmlProcessInfo_v2_t *infos);
static nvmlReturn_t (*nvmlDeviceGetComputeRunningProcesses_v3)(nvmlDevice_t device, unsigned int *infoCount,
                                                               nvmlProcessInfo_v3_t *infos);

static nvmlReturn_t (*nvmlDeviceGetMPSComputeRunningProcesses_v1)(nvmlDevice_t device, unsigned int *infoCount,
                                                                  nvmlProcessInfo_v1_t *infos);
static nvmlReturn_t (*nvmlDeviceGetMPSComputeRunningProcesses_v2)(nvmlDevice_t device, unsigned int *infoCount,
                                                                  nvmlProcessInfo_v2_t *infos);
static nvmlReturn_t (*nvmlDeviceGetMPSComputeRunningProcesses_v3)(nvmlDevice_t device, unsigned int *infoCount,
                                                                  nvmlProcessInfo_v3_t *infos);

// Common interface passing void*
static nvmlReturn_t (*nvmlDeviceGetGraphicsRunningProcesses[4])(nvmlDevice_t device, unsigned int *infoCount,
                                                                void *infos);
static nvmlReturn_t (*nvmlDeviceGetComputeRunningProcesses[4])(nvmlDevice_t device, unsigned int *infoCount,
                                                               void *infos);
static nvmlReturn_t (*nvmlDeviceGetMPSComputeRunningProcesses[4])(nvmlDevice_t device, unsigned int *infoCount,
                                                                  void *infos);

#define NVML_DEVICE_MIG_DISABLE 0x0
#define NVML_DEVICE_MIG_ENABLE 0x1
nvmlReturn_t (*nvmlDeviceGetMigMode)(nvmlDevice_t device, unsigned int *currentMode, unsigned int *pendingMode);

// NvAPI is NVIDIA's driver API. The generic entry points used here
// (Initialize, Unload, EnumPhysicalGPUs, GPU_GetBusId) are documented in the
// public NVAPI SDK, but the clock call NvAPI_GPU_GetAllClocks and its domain
// layout are not part of that SDK: the documented clock function,
// NvAPI_GPU_GetAllClockFrequencies, only reports the graphics/memory/video
// clocks NVML already exposes. Everything is resolved through
// nvapi_QueryInterface, so a driver without the library, or without this entry
// point, simply reports no extra clocks.

#define NVAPI_OK 0
#define NVAPI_MAX_PHYSICAL_GPUS 64
#define NVAPI_MAX_CLOCK_DOMAINS 32

#define NVAPI_QUERY_INITIALIZE 0x0150e828u
#define NVAPI_QUERY_UNLOAD 0xd22bdd7eu
#define NVAPI_QUERY_ENUM_PHYSICAL_GPUS 0xe5ac921fu
#define NVAPI_QUERY_GPU_GET_BUS_ID 0x1be0b8e5u
#define NVAPI_QUERY_GPU_GET_ALL_CLOCKS 0x1bd69f49u

typedef void *NvPhysicalGpuHandle;
typedef int NvAPI_Status;

// Private NvAPI_GPU_GetAllClocks. The call is undocumented and version
// dependent; two interpretations of the same 1156-byte buffer are seen in the
// wild:
//
//   - version 1: a flat u32 array with one {frequency, present} pair per domain;
//   - version 2: an explicit domain[] array plus the extended[] tail.
//
// Neither is trusted on its own: a layout is only used once its graphics and
// memory entries have matched what NVML read.
typedef struct {
  unsigned int frequency; // In kHz
  unsigned int bitfield;  // Bit 0 tells whether the domain is present
} nvapiClockDomain_t;

typedef struct {
  unsigned int effective_frequency;
  unsigned int ratio_domain;
  unsigned int ratio;
  unsigned int reserved[4];
} nvapiClockDomainExtended_t;

typedef struct {
  unsigned int version; // Structure size in the low half, version in the high one
  nvapiClockDomain_t domain[NVAPI_MAX_CLOCK_DOMAINS];
  nvapiClockDomainExtended_t extended[NVAPI_MAX_CLOCK_DOMAINS];
} nvapiAllClocksV2_t;

#define NVAPI_MAX_CLOCKS_PER_GPU 288
typedef struct {
  unsigned int version;
  unsigned int clocks[NVAPI_MAX_CLOCKS_PER_GPU];
} nvapiAllClocksV1_t;

// The clock domains reported next to the graphics and memory ones. Domain 0 is
// the graphics clock and domain 4 the memory clock, both of which NVML already
// reports, so they are deliberately left out. So is domain 31, which carries the
// PCIe link generation rather than a frequency.
//
// The first three are the ones that move with a workload and explain what the
// GPU is doing under a power limit; the rest are secondary, sitting at a fixed
// frequency most of the time.
//
// Domain 20 is named NVD after measurement rather than after any header: giving
// it a frequency offset raises NVENC throughput by the same proportion, which a
// power management clock would not do.
static const struct {
  unsigned int id;
  const char *name;
  bool secondary;
} nvapi_extra_clock_domains[] = {
    {1, "XBAR", false},  {2, "SYS", false},  {20, "NVD", false}, {3, "HUB", true},
    {5, "HOST", true},   {6, "DISP", true},  {21, "MSD", true},  {22, "UTILS", true},
};

static void *libnvidia_api_handle;

static void *(*nvapi_QueryInterface)(unsigned int id);
static NvAPI_Status (*nvapi_Initialize)(void);
static NvAPI_Status (*nvapi_Unload)(void);
static NvAPI_Status (*nvapi_EnumPhysicalGPUs)(NvPhysicalGpuHandle handles[NVAPI_MAX_PHYSICAL_GPUS],
                                              unsigned int *count);
static NvAPI_Status (*nvapi_GPU_GetBusId)(NvPhysicalGpuHandle handle, unsigned int *busId);
static NvAPI_Status (*nvapi_GPU_GetAllClocks)(NvPhysicalGpuHandle handle, void *clocks);

static NvPhysicalGpuHandle nvapi_handles[NVAPI_MAX_PHYSICAL_GPUS];
static unsigned int nvapi_bus_ids[NVAPI_MAX_PHYSICAL_GPUS];
static unsigned int nvapi_handle_count;
static bool nvapi_initialized;

static void gpuinfo_nvidia_nvapi_shutdown(void) {
  if (!libnvidia_api_handle)
    return;
  if (nvapi_initialized && nvapi_Unload)
    nvapi_Unload();
  dlclose(libnvidia_api_handle);
  libnvidia_api_handle = NULL;
  nvapi_initialized = false;
  nvapi_handle_count = 0;
}

// Optional: a failure here only costs the extra clock domains, so it never
// fails the NVIDIA extraction as a whole.
static void gpuinfo_nvidia_nvapi_init(void) {
  libnvidia_api_handle = dlopen("libnvidia-api.so.1", RTLD_LAZY);
  if (!libnvidia_api_handle)
    return;

  nvapi_QueryInterface = dlsym(libnvidia_api_handle, "nvapi_QueryInterface");
  if (!nvapi_QueryInterface)
    goto clean_exit;

  nvapi_Initialize = nvapi_QueryInterface(NVAPI_QUERY_INITIALIZE);
  nvapi_Unload = nvapi_QueryInterface(NVAPI_QUERY_UNLOAD);
  nvapi_EnumPhysicalGPUs = nvapi_QueryInterface(NVAPI_QUERY_ENUM_PHYSICAL_GPUS);
  nvapi_GPU_GetBusId = nvapi_QueryInterface(NVAPI_QUERY_GPU_GET_BUS_ID);
  nvapi_GPU_GetAllClocks = nvapi_QueryInterface(NVAPI_QUERY_GPU_GET_ALL_CLOCKS);
  if (!nvapi_Initialize || !nvapi_EnumPhysicalGPUs || !nvapi_GPU_GetBusId || !nvapi_GPU_GetAllClocks)
    goto clean_exit;

  if (nvapi_Initialize() != NVAPI_OK)
    goto clean_exit;
  nvapi_initialized = true;

  unsigned int count = 0;
  if (nvapi_EnumPhysicalGPUs(nvapi_handles, &count) != NVAPI_OK)
    goto clean_exit;

  for (unsigned int i = 0; i < count && i < NVAPI_MAX_PHYSICAL_GPUS; ++i) {
    if (nvapi_GPU_GetBusId(nvapi_handles[i], &nvapi_bus_ids[nvapi_handle_count]) != NVAPI_OK)
      continue;
    nvapi_handles[nvapi_handle_count] = nvapi_handles[i];
    nvapi_handle_count++;
  }
  return;

clean_exit:
  gpuinfo_nvidia_nvapi_shutdown();
}

// NvAPI identifies a GPU by its PCI bus number alone, so a machine with several
// PCI domains could in principle have two GPUs answer to the same number. Such
// a pair is left unmatched instead of guessing.
static NvPhysicalGpuHandle gpuinfo_nvidia_nvapi_handle(unsigned int bus) {
  NvPhysicalGpuHandle found = NULL;

  for (unsigned int i = 0; i < nvapi_handle_count; ++i) {
    if (nvapi_bus_ids[i] != bus)
      continue;
    if (found)
      return NULL;
    found = nvapi_handles[i];
  }
  return found;
}

// Compares a domain frequency (kHz) against the NVML value for the same clock
// (MHz). The two reads happen microseconds apart so the clock can drift a
// little; effective memory clocks are also sometimes reported at twice the NVML
// value, so accept that too.
static bool gpuinfo_nvidia_clock_matches(unsigned int reported_khz, unsigned int reference_mhz) {
  const unsigned int reported = reported_khz / 1000;
  const unsigned int tolerance = reference_mhz / 10 + 25;
  return (reported + tolerance >= reference_mhz && reported <= reference_mhz + tolerance) ||
         (reported + tolerance >= 2 * reference_mhz && reported <= 2 * reference_mhz + tolerance) ||
         (2 * reported + tolerance >= reference_mhz && 2 * reported <= reference_mhz + tolerance);
}

// Domain 0 is the graphics clock and domain 4 the memory clock, both of which
// NVML reports directly. A mismatched private layout can produce plausible but
// wrong numbers, so the extra domains are only trusted once these two agree.
static bool gpuinfo_nvidia_extra_clocks_valid(const unsigned int *frequency, const unsigned int *present,
                                              unsigned int graphics_mhz, unsigned int memory_mhz) {
  if (graphics_mhz == 0 && memory_mhz == 0)
    return false;
  if (graphics_mhz != 0 && (!present[0] || !gpuinfo_nvidia_clock_matches(frequency[0], graphics_mhz)))
    return false;
  if (memory_mhz != 0 && (!present[4] || !gpuinfo_nvidia_clock_matches(frequency[4], memory_mhz)))
    return false;
  return true;
}

static void gpuinfo_nvidia_add_extra_clocks(struct gpuinfo_dynamic_info *dynamic_info, const unsigned int *frequency,
                                            const unsigned int *present) {
  for (size_t i = 0; i < sizeof(nvapi_extra_clock_domains) / sizeof(*nvapi_extra_clock_domains); ++i) {
    const unsigned int id = nvapi_extra_clock_domains[i].id;
    if (!present[id] || !frequency[id])
      continue;
    gpuinfo_add_extra_clock(dynamic_info, nvapi_extra_clock_domains[i].name, frequency[id] / 1000,
                            nvapi_extra_clock_domains[i].secondary);
  }
}

static bool gpuinfo_nvidia_read_all_clocks(NvPhysicalGpuHandle handle, unsigned int version, unsigned int *frequency,
                                           unsigned int *present) {
  if (version == 2) {
    nvapiAllClocksV2_t clocks2;
    memset(&clocks2, 0, sizeof(clocks2));
    clocks2.version = (unsigned int)(sizeof(clocks2) | (2u << 16));
    if (nvapi_GPU_GetAllClocks(handle, &clocks2) != NVAPI_OK)
      return false;
    for (unsigned int i = 0; i < NVAPI_MAX_CLOCK_DOMAINS; ++i) {
      frequency[i] = clocks2.domain[i].frequency;
      present[i] = clocks2.domain[i].bitfield & 1u;
    }
    return true;
  }

  nvapiAllClocksV1_t clocks1;
  memset(&clocks1, 0, sizeof(clocks1));
  clocks1.version = (unsigned int)(sizeof(clocks1) | (1u << 16));
  if (nvapi_GPU_GetAllClocks(handle, &clocks1) != NVAPI_OK)
    return false;
  for (unsigned int i = 0; i < NVAPI_MAX_CLOCK_DOMAINS; ++i) {
    frequency[i] = clocks1.clocks[2 * i];
    present[i] = clocks1.clocks[2 * i + 1] & 1u;
  }
  return true;
}

// Tries the version 2 layout first, then falls back to version 1, until one of
// them matches the graphics/memory clocks NVML report. That layout is then kept
// without rechecking: at idle NVML and NvAPI often report different graphics
// clocks, so checking every refresh kept dropping the extra clocks.
static void gpuinfo_nvidia_refresh_extra_clocks(NvPhysicalGpuHandle handle, unsigned int *layout_version,
                                                struct gpuinfo_dynamic_info *dynamic_info, unsigned int graphics_mhz,
                                                unsigned int memory_mhz) {
  if (!handle)
    return;

  unsigned int frequency[NVAPI_MAX_CLOCK_DOMAINS];
  unsigned int present[NVAPI_MAX_CLOCK_DOMAINS];

  if (*layout_version) {
    if (gpuinfo_nvidia_read_all_clocks(handle, *layout_version, frequency, present))
      gpuinfo_nvidia_add_extra_clocks(dynamic_info, frequency, present);
    return;
  }

  for (unsigned int version = 2; version > 0; --version) {
    if (gpuinfo_nvidia_read_all_clocks(handle, version, frequency, present) &&
        gpuinfo_nvidia_extra_clocks_valid(frequency, present, graphics_mhz, memory_mhz)) {
      *layout_version = version;
      gpuinfo_nvidia_add_extra_clocks(dynamic_info, frequency, present);
      return;
    }
  }
}

// nvmlDeviceArchitecture_t values (from nvml.h). nvtop does not include nvml.h,
// so the NVML_DEVICE_ARCH_* constants are mirrored here.
#define NVML_DEVICE_ARCH_KEPLER 2
#define NVML_DEVICE_ARCH_MAXWELL 3
#define NVML_DEVICE_ARCH_PASCAL 4
#define NVML_DEVICE_ARCH_VOLTA 5
#define NVML_DEVICE_ARCH_TURING 6
#define NVML_DEVICE_ARCH_AMPERE 7
#define NVML_DEVICE_ARCH_ADA 8
#define NVML_DEVICE_ARCH_HOPPER 9
#define NVML_DEVICE_ARCH_BLACKWELL 10
#define NVML_DEVICE_ARCH_RUBIN 13
// Non-GPU accelerators, present on Tegra/NPU platforms
#define NVML_DEVICE_ARCH_DLA 11
#define NVML_DEVICE_ARCH_DLA2 12
#define NVML_DEVICE_ARCH_NPU3 15
#define NVML_DEVICE_ARCH_UNKNOWN 0xffffffff

// NVLink functions (not present in older NVML versions, gracefully handled)
static nvmlReturn_t (*nvmlDeviceGetNvLinkState)(nvmlDevice_t device, unsigned int link, unsigned int *isActive);
static nvmlReturn_t (*nvmlDeviceGetNvLinkVersion)(nvmlDevice_t device, unsigned int link, unsigned int *version);
static nvmlReturn_t (*nvmlDeviceGetFieldValues)(nvmlDevice_t, unsigned int, nvmlFieldValue_t *);

static void *libnvidia_ml_handle;

static nvmlReturn_t last_nvml_return_status = NVML_SUCCESS;
static char didnt_call_gpuinfo_init[] = "The NVIDIA extraction has not been initialized, please call "
                                        "gpuinfo_nvidia_init\n";
static const char *local_error_string = didnt_call_gpuinfo_init;

// Processes GPU Utilization

// Reads a single integer NVML field value, widening the member identified by
// valueType. NVML does not document the type of most fields, so every integer
// type is accepted; unsigned values beyond LLONG_MAX are capped to it. Missing
// entry points, failed queries and non-integer types leave the output untouched.
static bool gpuinfo_nvidia_get_field_value_ll(nvmlDevice_t device, unsigned int field_id, unsigned int scope_id,
                                              long long *value) {
  if (!nvmlDeviceGetFieldValues)
    return false;
  nvmlFieldValue_t field = {0};
  field.fieldId = field_id;
  field.scopeId = scope_id;
  if (nvmlDeviceGetFieldValues(device, 1, &field) != NVML_SUCCESS || field.nvmlReturn != NVML_SUCCESS)
    return false;
  switch (field.valueType) {
  case NVML_VALUE_TYPE_SIGNED_INT:
    *value = field.value.siVal;
    break;
  case NVML_VALUE_TYPE_SIGNED_LONG_LONG:
    *value = field.value.sllVal;
    break;
  case NVML_VALUE_TYPE_UNSIGNED_INT:
    *value = field.value.uiVal;
    break;
  case NVML_VALUE_TYPE_UNSIGNED_LONG:
    *value = field.value.ulVal > LLONG_MAX ? LLONG_MAX : (long long)field.value.ulVal;
    break;
  case NVML_VALUE_TYPE_UNSIGNED_LONG_LONG:
    *value = field.value.ullVal > LLONG_MAX ? LLONG_MAX : (long long)field.value.ullVal;
    break;
  case NVML_VALUE_TYPE_UNSIGNED_SHORT:
    *value = field.value.usVal;
    break;
  default:
    return false;
  }
  return true;
}

// Number of NVLink-C2C links the GPU is attached over. The C2C mode query only
// says whether the attachment is enabled; the link count is what the header can
// display in place of a PCIe link. Devices without a C2C attach report either a
// failed query or a count of zero (or below), and all mean "no links".
static unsigned gpuinfo_nvidia_c2c_link_count(nvmlDevice_t device) {
  long long count = 0;
  if (!gpuinfo_nvidia_get_field_value_ll(device, NVML_FI_DEV_C2C_LINK_COUNT, 0, &count) || count <= 0)
    return 0;
  return count > UINT_MAX ? UINT_MAX : (unsigned)count;
}

// True when the GPU is attached over NVLink-C2C rather than PCIe. The link
// count is the direct statement of the attachment, but some drivers expose the
// older boolean instead, so both are consulted. A failed query is never read as
// an attach, which keeps discrete GPUs on the PCIe path.
static bool gpuinfo_nvidia_uses_c2c(nvmlDevice_t device, unsigned link_count) {
  if (link_count > 0)
    return true;
  if (!nvmlDeviceGetC2cModeInfoV)
    return false;
  nvmlC2cModeInfo_v1_t c2c_mode = {0};
  return nvmlDeviceGetC2cModeInfoV(device, &c2c_mode) == NVML_SUCCESS && c2c_mode.isC2cEnabled != 0;
}

typedef struct {
  unsigned int pid;
  unsigned long long timeStamp;
  unsigned int smUtil;
  unsigned int memUtil;
  unsigned int encUtil;
  unsigned int decUtil;
} nvmlProcessUtilizationSample_t;

nvmlReturn_t (*nvmlDeviceGetProcessUtilization)(nvmlDevice_t device, nvmlProcessUtilizationSample_t *utilization,
                                                unsigned int *processSamplesCount,
                                                unsigned long long lastSeenTimeStamp);

struct gpu_info_nvidia {
  struct gpu_info base;
  struct list_head allocate_list;

  nvmlDevice_t gpuhandle;
  NvPhysicalGpuHandle nvapihandle; // NULL unless NvAPI resolved this same GPU
  unsigned int nvapi_clocks_version; // NvAPI clock layout that matched NVML, 0 until one does
  bool isInMigMode;
  bool has_hotspot_temp; // NVML reports the NVML_TEMPERATURE_GPU_MAX sensor
  unsigned long long last_utilization_timestamp;

  // NVLink throughput via NVML API (data counters, aggregate across all links)
  unsigned long long nvlink_last_tx; // Cumulative aggregate TX for delta computation
  unsigned long long nvlink_last_rx; // Cumulative aggregate RX for delta computation
  nvtop_time nvlink_last_poll_time;  // Timestamp for poll throttling

  // NVLink CRC/ECC error baselines (cumulative since boot, tracked per-device).
  // All values come from nvmlDeviceGetFieldValues: flit CRC (field 38) and
  // data CRC (field 45) are summed per link, ECC (field 160) is a device aggregate.
  unsigned long long baseline_errors;      // Cumulative flit CRC errors at last read
  unsigned long long baseline_corrections; // Cumulative CRC data errors at last read
  unsigned long long baseline_ecc_errors;  // Cumulative ECC data errors at last read
  bool baseline_errors_read;               // True after first read establishes the flit CRC baseline
  bool baseline_corrections_read;          // True after first read establishes the CRC data baseline
  bool baseline_ecc_errors_read;           // True after first read establishes the ECC baseline

  // Display-ready CRC/ECC counts (computed in refresh_dynamic_info)
  unsigned long long display_errors;      // Flit CRC errors since nvtop launch
  unsigned long long display_corrections; // CRC data errors since nvtop launch
  unsigned long long display_ecc_errors;  // ECC data errors since nvtop launch

  // Cached NVLink hardware properties (probe once, reuse forever)
  bool nvlink_probed;                   // true after first probe, regardless of result
  unsigned int nvlink_cached_linkcount; // 0 = no NVLink links
  unsigned int nvlink_cached_version;   // Marketing version, 0 = not yet probed

  // Cached nvlink_info struct: populated during refresh_dynamic_info,
  // returned by nvtop_get_nvlink_info in the draw path to avoid redundant
  // NVML calls and CLI forks on every draw cycle.
  struct nvlink_info cached_nvlink_info;
  bool cached_nvlink_info_populated;
};

static LIST_HEAD(allocations);

static bool gpuinfo_nvidia_init(void);
static void gpuinfo_nvidia_shutdown(void);
static const char *gpuinfo_nvidia_last_error_string(void);
static bool gpuinfo_nvidia_get_device_handles(struct list_head *devices, unsigned *count);
static void gpuinfo_nvidia_populate_static_info(struct gpu_info *_gpu_info);
static void gpuinfo_nvidia_refresh_dynamic_info(struct gpu_info *_gpu_info);
static void gpuinfo_nvidia_get_running_processes(struct gpu_info *_gpu_info);

// Forward declaration for nvlink_refresh_cached_info (defined later, called from refresh_dynamic_info)
// Populates gpu_info->cached_nvlink_info with throughput + error data.
static void nvlink_refresh_cached_info(struct gpu_info_nvidia *gpu_info, unsigned int linkCount);

// Remap raw NVML NVLink protocol version to the marketing version (forward declaration)
static unsigned int nvlink_marketing_version(unsigned int raw_version);

// Probe NVLink link count and version, caching results in gpu_info_nvidia to avoid
// repeated NVML API calls on every refresh cycle. Returns cached linkCount (0 if no NVLink).
unsigned nvlink_probe_and_cache(struct gpu_info_nvidia *gpu_info);

struct gpu_vendor gpu_vendor_nvidia = {
    .init = gpuinfo_nvidia_init,
    .shutdown = gpuinfo_nvidia_shutdown,
    .last_error_string = gpuinfo_nvidia_last_error_string,
    .get_device_handles = gpuinfo_nvidia_get_device_handles,
    .populate_static_info = gpuinfo_nvidia_populate_static_info,
    .refresh_dynamic_info = gpuinfo_nvidia_refresh_dynamic_info,
    .refresh_running_processes = gpuinfo_nvidia_get_running_processes,
    .name = "NVIDIA",
};

__attribute__((constructor)) static void init_extract_gpuinfo_nvidia(void) { register_gpu_vendor(&gpu_vendor_nvidia); }

/*
 *
 * This function loads the libnvidia-ml.so shared object, initializes the
 * required function pointers and calls the nvidia library initialization
 * function. Returns true if everything has been initialized successfully. If
 * false is returned, the cause of the error can be retrieved by calling the
 * function gpuinfo_nvidia_last_error_string.
 *
 */
static bool gpuinfo_nvidia_init_with_lib(const char *libname) {

  libnvidia_ml_handle = dlopen(libname, RTLD_LAZY);
  if (!libnvidia_ml_handle) {
    local_error_string = dlerror();
    return false;
  }

  // Default to last version
  nvmlInit = dlsym(libnvidia_ml_handle, "nvmlInit_v2");
  if (!nvmlInit)
    nvmlInit = dlsym(libnvidia_ml_handle, "nvmlInit");
  if (!nvmlInit)
    goto init_error_clean_exit;

  nvmlShutdown = dlsym(libnvidia_ml_handle, "nvmlShutdown");
  if (!nvmlShutdown)
    goto init_error_clean_exit;

  // Default to last version if available
  nvmlDeviceGetCount = dlsym(libnvidia_ml_handle, "nvmlDeviceGetCount_v2");
  if (!nvmlDeviceGetCount)
    nvmlDeviceGetCount = dlsym(libnvidia_ml_handle, "nvmlDeviceGetCount");
  if (!nvmlDeviceGetCount)
    goto init_error_clean_exit;

  nvmlDeviceGetHandleByIndex = dlsym(libnvidia_ml_handle, "nvmlDeviceGetHandleByIndex_v2");
  if (!nvmlDeviceGetHandleByIndex)
    nvmlDeviceGetHandleByIndex = dlsym(libnvidia_ml_handle, "nvmlDeviceGetHandleByIndex");
  if (!nvmlDeviceGetHandleByIndex)
    goto init_error_clean_exit;

  nvmlErrorString = dlsym(libnvidia_ml_handle, "nvmlErrorString");
  if (!nvmlErrorString)
    goto init_error_clean_exit;

  nvmlDeviceGetName = dlsym(libnvidia_ml_handle, "nvmlDeviceGetName");
  if (!nvmlDeviceGetName)
    goto init_error_clean_exit;

  // Optional; not present in older drivers, absence is not an error
  nvmlDeviceGetArchitecture = dlsym(libnvidia_ml_handle, "nvmlDeviceGetArchitecture");

  nvmlDeviceGetPciInfo = dlsym(libnvidia_ml_handle, "nvmlDeviceGetPciInfo_v3");
  if (!nvmlDeviceGetPciInfo)
    nvmlDeviceGetPciInfo = dlsym(libnvidia_ml_handle, "nvmlDeviceGetPciInfo_v2");
  if (!nvmlDeviceGetPciInfo)
    nvmlDeviceGetPciInfo = dlsym(libnvidia_ml_handle, "nvmlDeviceGetPciInfo");
  if (!nvmlDeviceGetPciInfo)
    goto init_error_clean_exit;

  nvmlDeviceGetMaxPcieLinkGeneration = dlsym(libnvidia_ml_handle, "nvmlDeviceGetMaxPcieLinkGeneration");
  if (!nvmlDeviceGetMaxPcieLinkGeneration)
    goto init_error_clean_exit;

  nvmlDeviceGetMaxPcieLinkWidth = dlsym(libnvidia_ml_handle, "nvmlDeviceGetMaxPcieLinkWidth");
  if (!nvmlDeviceGetMaxPcieLinkWidth)
    goto init_error_clean_exit;

  nvmlDeviceGetTemperatureThreshold = dlsym(libnvidia_ml_handle, "nvmlDeviceGetTemperatureThreshold");
  if (!nvmlDeviceGetTemperatureThreshold)
    goto init_error_clean_exit;

  nvmlDeviceGetClockInfo = dlsym(libnvidia_ml_handle, "nvmlDeviceGetClockInfo");
  if (!nvmlDeviceGetClockInfo)
    goto init_error_clean_exit;

  nvmlDeviceGetMaxClockInfo = dlsym(libnvidia_ml_handle, "nvmlDeviceGetMaxClockInfo");
  if (!nvmlDeviceGetMaxClockInfo)
    goto init_error_clean_exit;

  nvmlDeviceGetUtilizationRates = dlsym(libnvidia_ml_handle, "nvmlDeviceGetUtilizationRates");
  if (!nvmlDeviceGetUtilizationRates)
    goto init_error_clean_exit;

  // Get v2 and fallback to v1
  nvmlDeviceGetMemoryInfo_v2 = dlsym(libnvidia_ml_handle, "nvmlDeviceGetMemoryInfo_v2");
  nvmlDeviceGetMemoryInfo = dlsym(libnvidia_ml_handle, "nvmlDeviceGetMemoryInfo");
  if (!nvmlDeviceGetMemoryInfo_v2 && !nvmlDeviceGetMemoryInfo)
    goto init_error_clean_exit;

  nvmlDeviceGetCurrPcieLinkGeneration = dlsym(libnvidia_ml_handle, "nvmlDeviceGetCurrPcieLinkGeneration");
  if (!nvmlDeviceGetCurrPcieLinkGeneration)
    goto init_error_clean_exit;

  nvmlDeviceGetCurrPcieLinkWidth = dlsym(libnvidia_ml_handle, "nvmlDeviceGetCurrPcieLinkWidth");
  if (!nvmlDeviceGetCurrPcieLinkWidth)
    goto init_error_clean_exit;

  // Optional: lets us avoid reporting a PCIe link on devices that are not on a
  // PCIe bus (e.g. NVLink-C2C SoCs). Absent on older drivers -> keep the
  // previous behaviour of probing the PCIe link.
  nvmlDeviceGetBusType = dlsym(libnvidia_ml_handle, "nvmlDeviceGetBusType");

  // Optional: some SoCs report PCIe even when attached through NVLink-C2C.
  nvmlDeviceGetC2cModeInfoV = dlsym(libnvidia_ml_handle, "nvmlDeviceGetC2cModeInfoV");

  nvmlDeviceGetPcieThroughput = dlsym(libnvidia_ml_handle, "nvmlDeviceGetPcieThroughput");
  if (!nvmlDeviceGetPcieThroughput)
    goto init_error_clean_exit;

  nvmlDeviceGetFanSpeed = dlsym(libnvidia_ml_handle, "nvmlDeviceGetFanSpeed");
  if (!nvmlDeviceGetFanSpeed)
    goto init_error_clean_exit;

  // Optional: per-fan speed APIs. When present we report the max across fans
  // (some cards report 0% for unplugged fan sockets). When absent we fall
  // back to the single-fan nvmlDeviceGetFanSpeed above.
  nvmlDeviceGetNumFans = dlsym(libnvidia_ml_handle, "nvmlDeviceGetNumFans");
  nvmlDeviceGetFanSpeed_v2 = dlsym(libnvidia_ml_handle, "nvmlDeviceGetFanSpeed_v2");

  nvmlDeviceGetTemperature = dlsym(libnvidia_ml_handle, "nvmlDeviceGetTemperature");
  if (!nvmlDeviceGetTemperature)
    goto init_error_clean_exit;

  nvmlDeviceGetPowerUsage = dlsym(libnvidia_ml_handle, "nvmlDeviceGetPowerUsage");
  if (!nvmlDeviceGetPowerUsage)
    goto init_error_clean_exit;

  nvmlDeviceGetEnforcedPowerLimit = dlsym(libnvidia_ml_handle, "nvmlDeviceGetEnforcedPowerLimit");
  if (!nvmlDeviceGetEnforcedPowerLimit)
    goto init_error_clean_exit;

  nvmlDeviceGetEncoderUtilization = dlsym(libnvidia_ml_handle, "nvmlDeviceGetEncoderUtilization");
  if (!nvmlDeviceGetEncoderUtilization)
    goto init_error_clean_exit;

  nvmlDeviceGetDecoderUtilization = dlsym(libnvidia_ml_handle, "nvmlDeviceGetDecoderUtilization");
  if (!nvmlDeviceGetDecoderUtilization)
    goto init_error_clean_exit;

  nvmlDeviceGetGraphicsRunningProcesses_v3 = dlsym(libnvidia_ml_handle, "nvmlDeviceGetGraphicsRunningProcesses_v3");
  nvmlDeviceGetGraphicsRunningProcesses_v2 = dlsym(libnvidia_ml_handle, "nvmlDeviceGetGraphicsRunningProcesses_v2");
  nvmlDeviceGetGraphicsRunningProcesses_v1 = dlsym(libnvidia_ml_handle, "nvmlDeviceGetGraphicsRunningProcesses");
  if (!nvmlDeviceGetGraphicsRunningProcesses_v3 && !nvmlDeviceGetGraphicsRunningProcesses_v2 &&
      !nvmlDeviceGetGraphicsRunningProcesses_v1)
    goto init_error_clean_exit;

  nvmlDeviceGetGraphicsRunningProcesses[1] =
      (nvmlReturn_t(*)(nvmlDevice_t, unsigned int *, void *))nvmlDeviceGetGraphicsRunningProcesses_v1;
  nvmlDeviceGetGraphicsRunningProcesses[2] =
      (nvmlReturn_t(*)(nvmlDevice_t, unsigned int *, void *))nvmlDeviceGetGraphicsRunningProcesses_v2;
  nvmlDeviceGetGraphicsRunningProcesses[3] =
      (nvmlReturn_t(*)(nvmlDevice_t, unsigned int *, void *))nvmlDeviceGetGraphicsRunningProcesses_v3;

  nvmlDeviceGetComputeRunningProcesses_v3 = dlsym(libnvidia_ml_handle, "nvmlDeviceGetComputeRunningProcesses_v3");
  nvmlDeviceGetComputeRunningProcesses_v2 = dlsym(libnvidia_ml_handle, "nvmlDeviceGetComputeRunningProcesses_v2");
  nvmlDeviceGetComputeRunningProcesses_v1 = dlsym(libnvidia_ml_handle, "nvmlDeviceGetComputeRunningProcesses");
  if (!nvmlDeviceGetComputeRunningProcesses_v3 && !nvmlDeviceGetComputeRunningProcesses_v2 &&
      !nvmlDeviceGetComputeRunningProcesses_v1)
    goto init_error_clean_exit;

  nvmlDeviceGetComputeRunningProcesses[1] =
      (nvmlReturn_t(*)(nvmlDevice_t, unsigned int *, void *))nvmlDeviceGetComputeRunningProcesses_v1;
  nvmlDeviceGetComputeRunningProcesses[2] =
      (nvmlReturn_t(*)(nvmlDevice_t, unsigned int *, void *))nvmlDeviceGetComputeRunningProcesses_v2;
  nvmlDeviceGetComputeRunningProcesses[3] =
      (nvmlReturn_t(*)(nvmlDevice_t, unsigned int *, void *))nvmlDeviceGetComputeRunningProcesses_v3;

  // These functions were not available in older NVML libs; don't error if not present
  nvmlDeviceGetMPSComputeRunningProcesses_v3 = dlsym(libnvidia_ml_handle, "nvmlDeviceGetMPSComputeRunningProcesses_v3");
  nvmlDeviceGetMPSComputeRunningProcesses_v2 = dlsym(libnvidia_ml_handle, "nvmlDeviceGetMPSComputeRunningProcesses_v2");
  nvmlDeviceGetMPSComputeRunningProcesses_v1 = dlsym(libnvidia_ml_handle, "nvmlDeviceGetMPSComputeRunningProcesses");

  nvmlDeviceGetMPSComputeRunningProcesses[1] =
      (nvmlReturn_t(*)(nvmlDevice_t, unsigned int *, void *))nvmlDeviceGetMPSComputeRunningProcesses_v1;
  nvmlDeviceGetMPSComputeRunningProcesses[2] =
      (nvmlReturn_t(*)(nvmlDevice_t, unsigned int *, void *))nvmlDeviceGetMPSComputeRunningProcesses_v2;
  nvmlDeviceGetMPSComputeRunningProcesses[3] =
      (nvmlReturn_t(*)(nvmlDevice_t, unsigned int *, void *))nvmlDeviceGetMPSComputeRunningProcesses_v3;
  nvmlDeviceGetTotalEccErrors = dlsym(libnvidia_ml_handle, "nvmlDeviceGetTotalEccErrors");

  // These ones might not be available
  nvmlDeviceGetProcessUtilization = dlsym(libnvidia_ml_handle, "nvmlDeviceGetProcessUtilization");
  nvmlDeviceGetMigMode = dlsym(libnvidia_ml_handle, "nvmlDeviceGetMigMode");
  // Hotspot temperature, since NVML 13.4
  nvmlDeviceGetTemperatureV = dlsym(libnvidia_ml_handle, "nvmlDeviceGetTemperatureV");

  // NVLink functions (optional - not available on all drivers/hardware)
  nvmlDeviceGetNvLinkState = dlsym(libnvidia_ml_handle, "nvmlDeviceGetNvLinkState");
  nvmlDeviceGetNvLinkVersion = dlsym(libnvidia_ml_handle, "nvmlDeviceGetNvLinkVersion");
  nvmlDeviceGetFieldValues = dlsym(libnvidia_ml_handle, "nvmlDeviceGetFieldValues");

  last_nvml_return_status = nvmlInit();
  if (last_nvml_return_status != NVML_SUCCESS) {
    local_error_string = nvmlErrorString(last_nvml_return_status);
    goto init_error_clean_exit;
  }
  local_error_string = NULL;

  gpuinfo_nvidia_nvapi_init();

  return true;

init_error_clean_exit:
  dlclose(libnvidia_ml_handle);
  libnvidia_ml_handle = NULL;
  return false;
}

/*
 *
 * Try the NVML libraries in turn. The SONAME (libnvidia-ml.so.1) comes first
 * because it is the name the runtime driver always installs, while the
 * unversioned libnvidia-ml.so is a development symlink that may point at a
 * library unusable on this system (e.g. the native driver package installed
 * inside WSL, where only the WSL-provided libnvidia-ml.so.1 can talk to the
 * host GPU).
 *
 */
static bool gpuinfo_nvidia_init(void) {
  static const char *const nvml_libs[] = {"libnvidia-ml.so.1", "libnvidia-ml.so"};

  for (size_t i = 0; i < sizeof(nvml_libs) / sizeof(*nvml_libs); ++i) {
    if (gpuinfo_nvidia_init_with_lib(nvml_libs[i]))
      return true;
  }
  return false;
}

static void gpuinfo_nvidia_shutdown(void) {
  gpuinfo_nvidia_nvapi_shutdown();

  if (libnvidia_ml_handle) {
    nvmlShutdown();
    dlclose(libnvidia_ml_handle);
    libnvidia_ml_handle = NULL;
    local_error_string = didnt_call_gpuinfo_init;
  }

  struct gpu_info_nvidia *allocated, *tmp;

  list_for_each_entry_safe(allocated, tmp, &allocations, allocate_list) {
    list_del(&allocated->allocate_list);
    free(allocated);
  }
}

static const char *gpuinfo_nvidia_last_error_string(void) {
  if (local_error_string) {
    return local_error_string;
  } else if (libnvidia_ml_handle && nvmlErrorString) {
    return nvmlErrorString(last_nvml_return_status);
  } else {
    return "An unanticipated error occurred while accessing NVIDIA GPU "
           "information\n";
  }
}

#ifdef TEGRA_SUPPORT
// Linux for Tegra up to JetPack 6 drives the integrated GPU of Jetson modules
// with nvgpu, which the Tegra backend reports. The NVML of JetPack 6 lists that
// GPU too, answers almost none of the queries for it, and gives it a PCI
// address although it is not on PCI: it would be shown twice. So, where nvgpu
// has a GPU bound, an NVML device is only kept when an NVIDIA display
// controller is at its PCI address. Without nvgpu, as on Jetson Thor where
// OpenRM drives the GPU, every NVML device is kept: this backend is the only
// one to report it. The tests point these paths elsewhere.
static const char *nvidia_nvgpu_driver_dir = "/sys/bus/platform/drivers/gk20a";
static const char *nvidia_pci_devices_dir = "/sys/bus/pci/devices";

// Whether a device is bound to nvgpu: the devices bound to a driver are the
// links of its directory to a device of a bus.
static bool gpuinfo_nvidia_nvgpu_bound(void) {
  DIR *dir = opendir(nvidia_nvgpu_driver_dir);
  if (!dir)
    return false;
  bool bound = false;
  struct dirent *entry;
  while (!bound && (entry = readdir(dir))) {
    char link_path[PATH_MAX], subsystem_path[PATH_MAX];
    struct stat link_stat;
    if (entry->d_name[0] == '.' ||
        snprintf(link_path, sizeof(link_path), "%s/%s", nvidia_nvgpu_driver_dir, entry->d_name) >=
            (int)sizeof(link_path) ||
        snprintf(subsystem_path, sizeof(subsystem_path), "%s/subsystem", link_path) >= (int)sizeof(subsystem_path))
      continue;
    bound = lstat(link_path, &link_stat) == 0 && S_ISLNK(link_stat.st_mode) && access(subsystem_path, F_OK) == 0;
  }
  closedir(dir);
  return bound;
}

// A hexadecimal attribute of a PCI device, such as 0x10de in its vendor file.
static bool gpuinfo_nvidia_read_pci_hex(const char *pdev, const char *attribute, unsigned long *value) {
  char path[PATH_MAX], line[32];
  if (snprintf(path, sizeof(path), "%s/%s/%s", nvidia_pci_devices_dir, pdev, attribute) >= (int)sizeof(path))
    return false;
  FILE *file = fopen(path, "r");
  if (!file)
    return false;
  bool read = fgets(line, sizeof(line), file) != NULL;
  fclose(file);
  if (!read)
    return false;
  char *end;
  errno = 0;
  *value = strtoul(line, &end, 16);
  return !errno && end != line;
}

// Whether an NVIDIA display controller is at the PCI address NVML gives. The
// class matters: the PCIe root ports of Tegra are NVIDIA devices too.
static bool gpuinfo_nvidia_is_pci_gpu(const nvmlPciInfo_t *pci_info) {
  char bus_id[sizeof(pci_info->busIdLegacy) + 1], pdev[32];
  unsigned domain, bus, device, function;
  unsigned long vendor, class;
  memcpy(bus_id, pci_info->busIdLegacy, sizeof(pci_info->busIdLegacy));
  bus_id[sizeof(pci_info->busIdLegacy)] = '\0';
  // NVML writes the address in upper case, sysfs names it in lower case.
  if (sscanf(bus_id, "%x:%x:%x.%x", &domain, &bus, &device, &function) != 4)
    return false;
  snprintf(pdev, sizeof(pdev), "%04x:%02x:%02x.%x", domain, bus, device, function);
  return gpuinfo_nvidia_read_pci_hex(pdev, "vendor", &vendor) && vendor == 0x10de &&
         gpuinfo_nvidia_read_pci_hex(pdev, "class", &class) && (class >> 16) == 0x03;
}
#endif

static bool gpuinfo_nvidia_get_device_handles(struct list_head *devices, unsigned *count) {

  if (!libnvidia_ml_handle)
    return false;

#ifdef TEGRA_SUPPORT
  bool nvgpu_bound = gpuinfo_nvidia_nvgpu_bound();
#endif

  unsigned num_devices;
  last_nvml_return_status = nvmlDeviceGetCount(&num_devices);
  if (last_nvml_return_status != NVML_SUCCESS)
    return false;

  struct gpu_info_nvidia *gpu_infos = calloc(num_devices, sizeof(*gpu_infos));
  if (!gpu_infos) {
    local_error_string = strerror(errno);
    return false;
  }

  list_add(&gpu_infos[0].allocate_list, &allocations);

  *count = 0;
  for (unsigned int i = 0; i < num_devices; ++i) {
    last_nvml_return_status = nvmlDeviceGetHandleByIndex(i, &gpu_infos[*count].gpuhandle);
    if (last_nvml_return_status == NVML_SUCCESS) {
      gpu_infos[*count].base.vendor = &gpu_vendor_nvidia;
      nvmlPciInfo_t pciInfo;
      nvmlReturn_t pciInfoRet = nvmlDeviceGetPciInfo(gpu_infos[*count].gpuhandle, &pciInfo);
#ifdef TEGRA_SUPPORT
      // The GPU of nvgpu, which the Tegra backend reports
      if (pciInfoRet == NVML_SUCCESS && nvgpu_bound && !gpuinfo_nvidia_is_pci_gpu(&pciInfo))
        continue;
#endif
      if (pciInfoRet == NVML_SUCCESS) {
        strncpy(gpu_infos[*count].base.pdev, pciInfo.busIdLegacy, PDEV_LEN);
        gpu_infos[*count].nvapihandle = gpuinfo_nvidia_nvapi_handle(pciInfo.bus);
        list_add_tail(&gpu_infos[*count].base.list, devices);
        *count += 1;
      }
    }
  }

  return true;
}

// Reads the hotspot (hottest part of the die) temperature. Older drivers and GPUs without
// the sensor do not report it.
static bool nvidia_read_hotspot_temp(nvmlDevice_t device, unsigned int *hotspot_temp) {
  if (!nvmlDeviceGetTemperatureV)
    return false;
  nvmlTemperature_v1_t temperature = {
      .version = (unsigned int)(sizeof(temperature) | (1u << 24)),
      .sensorType = NVML_TEMPERATURE_GPU_MAX,
  };
  if (nvmlDeviceGetTemperatureV(device, &temperature) != NVML_SUCCESS || temperature.temperature <= 0 ||
      temperature.temperature >= 200)
    return false;
  *hotspot_temp = (unsigned int)temperature.temperature;
  return true;
}

// Reads NVML_FI_DEV_MEMORY_TEMP. Consumer GPUs return NVML_ERROR_NOT_SUPPORTED for this field.
static bool nvidia_read_mem_temp(nvmlDevice_t device, unsigned int *mem_temp) {
  long long value;
  if (!gpuinfo_nvidia_get_field_value_ll(device, NVML_FI_DEV_MEMORY_TEMP, 0, &value) || value <= 0 || value >= 200)
    return false;
  *mem_temp = (unsigned int)value;
  return true;
}

static void gpuinfo_nvidia_populate_static_info(struct gpu_info *_gpu_info) {
  struct gpu_info_nvidia *gpu_info = container_of(_gpu_info, struct gpu_info_nvidia, base);
  struct gpuinfo_static_info *static_info = &gpu_info->base.static_info;
  nvmlDevice_t device = gpu_info->gpuhandle;

  static_info->integrated_graphics = false;
  static_info->encode_decode_shared = false;
  // NVML reports no dedicated framebuffer (NVML_ERROR_NOT_SUPPORTED or a total
  // size of zero) on platforms where the GPU shares the system memory with the
  // host, such as UMA platforms (e.g. DGX Spark / GB10 and RTX Spark N1X).
  // Other errors do not establish the memory model: try the legacy query
  // before leaving it unknown instead of mistaking a discrete GPU for UMA.
  static_info->memory_shared_with_host = false;
  bool memory_info_probed = false;
  if (nvmlDeviceGetMemoryInfo_v2) {
    nvmlMemory_v2_t memory_info;
    memory_info.version = (unsigned int)sizeof(memory_info) | (2U << 24);
    nvmlReturn_t ret = nvmlDeviceGetMemoryInfo_v2(device, &memory_info);
    memory_info_probed = ret == NVML_SUCCESS || ret == NVML_ERROR_NOT_SUPPORTED;
    static_info->memory_shared_with_host =
        ret == NVML_ERROR_NOT_SUPPORTED || (ret == NVML_SUCCESS && memory_info.total == 0);
  }
  if (!memory_info_probed && nvmlDeviceGetMemoryInfo) {
    nvmlMemory_v1_t memory_info;
    nvmlReturn_t ret = nvmlDeviceGetMemoryInfo(device, &memory_info);
    static_info->memory_shared_with_host =
        ret == NVML_ERROR_NOT_SUPPORTED || (ret == NVML_SUCCESS && memory_info.total == 0);
  }
  // Treat shared-memory SoCs as integrated devices. If NVML reports no fan
  // measurement, the interface displays "SYS-FAN" to indicate system cooling.
  static_info->integrated_graphics = static_info->memory_shared_with_host;
  static_info->c2c_link_count = gpuinfo_nvidia_c2c_link_count(device);
  static_info->c2c_attachment = gpuinfo_nvidia_uses_c2c(device, static_info->c2c_link_count);
  RESET_ALL(static_info->valid);

  if (static_info->c2c_link_count > 0)
    SET_VALID(gpuinfo_c2c_link_count_valid, static_info->valid);

  last_nvml_return_status = nvmlDeviceGetName(device, static_info->device_name, MAX_DEVICE_NAME);
  if (last_nvml_return_status == NVML_SUCCESS)
    SET_VALID(gpuinfo_device_name_valid, static_info->valid);

  if (nvmlDeviceGetArchitecture) {
    unsigned int arch = 0;
    if (nvmlDeviceGetArchitecture(device, &arch) == NVML_SUCCESS) {
      const char *arch_name = NULL;
      switch (arch) {
      case NVML_DEVICE_ARCH_KEPLER:
        arch_name = "Kepler";
        break;
      case NVML_DEVICE_ARCH_MAXWELL:
        arch_name = "Maxwell";
        break;
      case NVML_DEVICE_ARCH_PASCAL:
        arch_name = "Pascal";
        break;
      case NVML_DEVICE_ARCH_VOLTA:
        arch_name = "Volta";
        break;
      case NVML_DEVICE_ARCH_TURING:
        arch_name = "Turing";
        break;
      case NVML_DEVICE_ARCH_AMPERE:
        arch_name = "Ampere";
        break;
      case NVML_DEVICE_ARCH_ADA:
        arch_name = "Ada";
        break;
      case NVML_DEVICE_ARCH_HOPPER:
        arch_name = "Hopper";
        break;
      case NVML_DEVICE_ARCH_BLACKWELL:
        arch_name = "Blackwell";
        break;
      case NVML_DEVICE_ARCH_RUBIN:
        arch_name = "Rubin";
        break;
      // Non-GPU accelerators, reported for completeness
      case NVML_DEVICE_ARCH_DLA:
        arch_name = "DLA";
        break;
      case NVML_DEVICE_ARCH_DLA2:
        arch_name = "DLA2";
        break;
      case NVML_DEVICE_ARCH_NPU3:
        arch_name = "NPU3";
        break;
      default:
        // NVML_DEVICE_ARCH_UNKNOWN, reserved values and future architectures
        break;
      }
      if (arch_name) {
        strncpy(static_info->device_architecture, arch_name, MAX_DEVICE_NAME - 1);
        static_info->device_architecture[MAX_DEVICE_NAME - 1] = '\0';
        SET_VALID(gpuinfo_device_architecture_valid, static_info->valid);
      }
    }
  }

  // In C2C mode the GPU's host link is NVLink-C2C, not PCIe, so the PCIe link
  // queries do not describe a link the device uses. NVML still succeeds but
  // returns placeholders (GB10 reports "Max Gen 1 / Max Width 16x"), so leave
  // the values unknown instead of exporting them.
  if (!static_info->c2c_attachment) {
    last_nvml_return_status = nvmlDeviceGetMaxPcieLinkGeneration(device, &static_info->max_pcie_gen);
    if (last_nvml_return_status == NVML_SUCCESS)
      SET_VALID(gpuinfo_max_pcie_gen_valid, static_info->valid);

    last_nvml_return_status = nvmlDeviceGetMaxPcieLinkWidth(device, &static_info->max_pcie_link_width);
    if (last_nvml_return_status == NVML_SUCCESS)
      SET_VALID(gpuinfo_max_pcie_link_width_valid, static_info->valid);
  }

  last_nvml_return_status = nvmlDeviceGetTemperatureThreshold(device, NVML_TEMPERATURE_THRESHOLD_SHUTDOWN,
                                                              &static_info->temperature_shutdown_threshold);
  if (last_nvml_return_status == NVML_SUCCESS)
    SET_VALID(gpuinfo_temperature_shutdown_threshold_valid, static_info->valid);

  last_nvml_return_status = nvmlDeviceGetTemperatureThreshold(device, NVML_TEMPERATURE_THRESHOLD_SLOWDOWN,
                                                              &static_info->temperature_slowdown_threshold);
  if (last_nvml_return_status == NVML_SUCCESS)
    SET_VALID(gpuinfo_temperature_slowdown_threshold_valid, static_info->valid);

  last_nvml_return_status = nvmlDeviceGetTemperatureThreshold(device, NVML_TEMPERATURE_THRESHOLD_MEM_MAX,
                                                              &static_info->temperature_mem_max_threshold);
  if (last_nvml_return_status == NVML_SUCCESS)
    SET_VALID(gpuinfo_temperature_mem_max_threshold_valid, static_info->valid);

  // Only datacenter GPUs report the memory temperature
  unsigned int mem_temp;
  static_info->mem_temp_sensor = nvidia_read_mem_temp(device, &mem_temp);

  // NVML has no hotspot slowdown threshold: the interface colors the hotspot from the GPU
  // temperature against its slowdown threshold instead
  unsigned int hotspot_temp;
  gpu_info->has_hotspot_temp = nvidia_read_hotspot_temp(device, &hotspot_temp);
}

static void gpuinfo_nvidia_refresh_dynamic_info(struct gpu_info *_gpu_info) {
  struct gpu_info_nvidia *gpu_info = container_of(_gpu_info, struct gpu_info_nvidia, base);
  struct gpuinfo_dynamic_info *dynamic_info = &gpu_info->base.dynamic_info;
  nvmlDevice_t device = gpu_info->gpuhandle;

  bool graphics_clock_valid = false;
  unsigned graphics_clock;
  bool sm_clock_valid = false;
  unsigned sm_clock;
  nvmlClockType_t getMaxClockFrom = NVML_CLOCK_GRAPHICS;

  RESET_ALL(dynamic_info->valid);

  // GPU current speed
  // Maximum between SM and Graphical
  last_nvml_return_status = nvmlDeviceGetClockInfo(device, NVML_CLOCK_GRAPHICS, &graphics_clock);
  graphics_clock_valid = last_nvml_return_status == NVML_SUCCESS;

  last_nvml_return_status = nvmlDeviceGetClockInfo(device, NVML_CLOCK_SM, &sm_clock);
  sm_clock_valid = last_nvml_return_status == NVML_SUCCESS;

  if (graphics_clock_valid && sm_clock_valid && graphics_clock < sm_clock) {
    getMaxClockFrom = NVML_CLOCK_SM;
  } else if (!graphics_clock_valid && sm_clock_valid) {
    getMaxClockFrom = NVML_CLOCK_SM;
  }

  if (getMaxClockFrom == NVML_CLOCK_GRAPHICS && graphics_clock_valid) {
    SET_GPUINFO_DYNAMIC(dynamic_info, gpu_clock_speed, graphics_clock);
  }
  if (getMaxClockFrom == NVML_CLOCK_SM && sm_clock_valid) {
    SET_GPUINFO_DYNAMIC(dynamic_info, gpu_clock_speed, sm_clock);
  }

  // GPU max speed
  last_nvml_return_status = nvmlDeviceGetMaxClockInfo(device, getMaxClockFrom, &dynamic_info->gpu_clock_speed_max);
  if (last_nvml_return_status == NVML_SUCCESS)
    SET_VALID(gpuinfo_gpu_clock_speed_max_valid, dynamic_info->valid);

  // Memory current speed
  last_nvml_return_status = nvmlDeviceGetClockInfo(device, NVML_CLOCK_MEM, &dynamic_info->mem_clock_speed);
  if (last_nvml_return_status == NVML_SUCCESS)
    SET_VALID(gpuinfo_mem_clock_speed_valid, dynamic_info->valid);

  // Memory max speed
  last_nvml_return_status = nvmlDeviceGetMaxClockInfo(device, NVML_CLOCK_MEM, &dynamic_info->mem_clock_speed_max);
  if (last_nvml_return_status == NVML_SUCCESS)
    SET_VALID(gpuinfo_mem_clock_speed_max_valid, dynamic_info->valid);

  // Clock domains NVML does not report, such as XBAR. Pass the clocks NVML just
  // read so the private API's layout can be cross-checked before it is trusted.
  gpuinfo_nvidia_refresh_extra_clocks(
      gpu_info->nvapihandle, &gpu_info->nvapi_clocks_version, dynamic_info, graphics_clock_valid ? graphics_clock : 0,
      GPUINFO_DYNAMIC_FIELD_VALID(dynamic_info, mem_clock_speed) ? dynamic_info->mem_clock_speed : 0);

  // CPU and Memory utilization rates
  nvmlUtilization_t utilization_percentages;
  last_nvml_return_status = nvmlDeviceGetUtilizationRates(device, &utilization_percentages);
  if (last_nvml_return_status == NVML_SUCCESS) {
    SET_GPUINFO_DYNAMIC(dynamic_info, gpu_util_rate, utilization_percentages.gpu);
  }

  // Encoder utilization rate
  unsigned ignored_period;
  last_nvml_return_status = nvmlDeviceGetEncoderUtilization(device, &dynamic_info->encoder_rate, &ignored_period);
  if (last_nvml_return_status == NVML_SUCCESS)
    SET_VALID(gpuinfo_encoder_rate_valid, dynamic_info->valid);

  // Decoder utilization rate
  last_nvml_return_status = nvmlDeviceGetDecoderUtilization(device, &dynamic_info->decoder_rate, &ignored_period);
  if (last_nvml_return_status == NVML_SUCCESS)
    SET_VALID(gpuinfo_decoder_rate_valid, dynamic_info->valid);

  // Device memory info (total,used,free). Devices sharing memory with the host
  // (a fixed property, recorded in the static info) have no dedicated
  // framebuffer. Keep Linux system counters separate; the generic pass derives
  // GPU capacity from its process allocations plus MemAvailable after querying
  // processes. Missing GPU accounting can still display system RAM separately.
  if (gpu_info->base.static_info.memory_shared_with_host) {
    gpuinfo_refresh_system_memory(dynamic_info);
  } else {
    bool got_meminfo = false;
    if (nvmlDeviceGetMemoryInfo_v2) {
      nvmlMemory_v2_t memory_info;
      memory_info.version = (unsigned int)sizeof(memory_info) | (2U << 24);
      last_nvml_return_status = nvmlDeviceGetMemoryInfo_v2(device, &memory_info);
      if (last_nvml_return_status == NVML_SUCCESS && memory_info.total != 0) {
        got_meminfo = true;
        SET_GPUINFO_DYNAMIC(dynamic_info, total_memory, memory_info.total);
        SET_GPUINFO_DYNAMIC(dynamic_info, used_memory, memory_info.used);
        SET_GPUINFO_DYNAMIC(dynamic_info, free_memory, memory_info.free);
        SET_GPUINFO_DYNAMIC(dynamic_info, mem_util_rate, memory_info.used * 100 / memory_info.total);
      }
    }
    if (!got_meminfo && nvmlDeviceGetMemoryInfo) {
      nvmlMemory_v1_t memory_info;
      last_nvml_return_status = nvmlDeviceGetMemoryInfo(device, &memory_info);
      if (last_nvml_return_status == NVML_SUCCESS && memory_info.total != 0) {
        SET_GPUINFO_DYNAMIC(dynamic_info, total_memory, memory_info.total);
        SET_GPUINFO_DYNAMIC(dynamic_info, used_memory, memory_info.used);
        SET_GPUINFO_DYNAMIC(dynamic_info, free_memory, memory_info.free);
        SET_GPUINFO_DYNAMIC(dynamic_info, mem_util_rate, memory_info.used * 100 / memory_info.total);
      }
    }
  }

  // PCIe generation and width used by the device. Only report these for PCIe
  // devices without an active NVLink-C2C attachment: in C2C mode the host link
  // is not PCIe and NVML returns placeholder values even though C2C is enabled.
  bool device_on_pcie_bus = nvmlDeviceGetBusType == NULL; // Older drivers: assume PCIe as before.
  if (nvmlDeviceGetBusType) {
    unsigned int bus_type;
    if (nvmlDeviceGetBusType(device, &bus_type) == NVML_SUCCESS)
      device_on_pcie_bus = bus_type == NVML_BUS_TYPE_PCIE;
  }
  if (device_on_pcie_bus && gpu_info->base.static_info.c2c_attachment)
    device_on_pcie_bus = false;

  if (device_on_pcie_bus) {
    last_nvml_return_status = nvmlDeviceGetCurrPcieLinkGeneration(device, &dynamic_info->pcie_link_gen);
    if (last_nvml_return_status == NVML_SUCCESS)
      SET_VALID(gpuinfo_pcie_link_gen_valid, dynamic_info->valid);

    // Pcie width used by the device
    last_nvml_return_status = nvmlDeviceGetCurrPcieLinkWidth(device, &dynamic_info->pcie_link_width);
    if (last_nvml_return_status == NVML_SUCCESS)
      SET_VALID(gpuinfo_pcie_link_width_valid, dynamic_info->valid);
  }

  // Pcie reception throughput
  last_nvml_return_status = nvmlDeviceGetPcieThroughput(device, NVML_PCIE_UTIL_RX_BYTES, &dynamic_info->pcie_rx);
  if (last_nvml_return_status == NVML_SUCCESS)
    SET_VALID(gpuinfo_pcie_rx_valid, dynamic_info->valid);

  // Pcie transmission throughput
  last_nvml_return_status = nvmlDeviceGetPcieThroughput(device, NVML_PCIE_UTIL_TX_BYTES, &dynamic_info->pcie_tx);
  if (last_nvml_return_status == NVML_SUCCESS)
    SET_VALID(gpuinfo_pcie_tx_valid, dynamic_info->valid);

  // Fan speed. Some GPUs expose multiple fan sockets but only some are
  // actually plugged; unplugged ones report 0% through the legacy single-fan
  // API. When the per-fan APIs are available, report the maximum speed over
  // all the fans instead, so a plugged secondary fan is still shown.
  bool fan_speed_reported = false;
  if (nvmlDeviceGetNumFans && nvmlDeviceGetFanSpeed_v2) {
    unsigned int num_fans = 0;
    last_nvml_return_status = nvmlDeviceGetNumFans(device, &num_fans);
    if (last_nvml_return_status == NVML_SUCCESS && num_fans > 0) {
      unsigned int max_fan_speed = 0;
      for (unsigned int fan = 0; fan < num_fans; ++fan) {
        unsigned int fan_speed = 0;
        if (nvmlDeviceGetFanSpeed_v2(device, fan, &fan_speed) == NVML_SUCCESS) {
          fan_speed_reported = true;
          if (fan_speed > max_fan_speed)
            max_fan_speed = fan_speed;
        }
      }
      if (fan_speed_reported) {
        dynamic_info->fan_speed = max_fan_speed;
        SET_VALID(gpuinfo_fan_speed_valid, dynamic_info->valid);
      }
    }
  }
  if (!fan_speed_reported) {
    // Fall back to the legacy single-fan API
    last_nvml_return_status = nvmlDeviceGetFanSpeed(device, &dynamic_info->fan_speed);
    if (last_nvml_return_status == NVML_SUCCESS)
      SET_VALID(gpuinfo_fan_speed_valid, dynamic_info->valid);
  }

  // GPU temperature
  last_nvml_return_status = nvmlDeviceGetTemperature(device, NVML_TEMPERATURE_GPU, &dynamic_info->gpu_temp);
  if (last_nvml_return_status == NVML_SUCCESS)
    SET_VALID(gpuinfo_gpu_temp_valid, dynamic_info->valid);

  // Hotspot temperature
  unsigned int hotspot_temp;
  if (gpu_info->has_hotspot_temp && nvidia_read_hotspot_temp(device, &hotspot_temp))
    SET_GPUINFO_DYNAMIC(dynamic_info, gpu_hotspot_temp, hotspot_temp);

  // Device memory temperature, only reported by datacenter GPUs
  unsigned int mem_temp;
  if (gpu_info->base.static_info.mem_temp_sensor && nvidia_read_mem_temp(device, &mem_temp))
    SET_GPUINFO_DYNAMIC(dynamic_info, mem_temp, mem_temp);

  // Device power usage
  last_nvml_return_status = nvmlDeviceGetPowerUsage(device, &dynamic_info->power_draw);
  if (last_nvml_return_status == NVML_SUCCESS)
    SET_VALID(gpuinfo_power_draw_valid, dynamic_info->valid);

  // Maximum enforced power usage
  last_nvml_return_status = nvmlDeviceGetEnforcedPowerLimit(device, &dynamic_info->power_draw_max);
  if (last_nvml_return_status == NVML_SUCCESS)
    SET_VALID(gpuinfo_power_draw_max_valid, dynamic_info->valid);

  if (nvmlDeviceGetTotalEccErrors) {
    unsigned long long ecc_count;
    last_nvml_return_status =
        nvmlDeviceGetTotalEccErrors(device, NVML_MEMORY_ERROR_TYPE_CORRECTED, NVML_VOLATILE_ECC, &ecc_count);
    if (last_nvml_return_status == NVML_SUCCESS)
      SET_GPUINFO_DYNAMIC(dynamic_info, ecc_corrected, ecc_count);
    last_nvml_return_status =
        nvmlDeviceGetTotalEccErrors(device, NVML_MEMORY_ERROR_TYPE_UNCORRECTED, NVML_VOLATILE_ECC, &ecc_count);
    if (last_nvml_return_status == NVML_SUCCESS)
      SET_GPUINFO_DYNAMIC(dynamic_info, ecc_uncorrected, ecc_count);
  }

  // MIG mode
  if (nvmlDeviceGetMigMode) {
    unsigned currentMode, pendingMode;
    last_nvml_return_status = nvmlDeviceGetMigMode(device, &currentMode, &pendingMode);
    if (last_nvml_return_status == NVML_SUCCESS) {
      SET_GPUINFO_DYNAMIC(dynamic_info, multi_instance_mode, currentMode == NVML_DEVICE_MIG_ENABLE);
    }
  }

  // NVLink: refresh error counters, throughput, and populate cached nvlink_info
  // GPUs are non-hot-swappable — all NVLink probing/computation happens here
  // (refresh path), and nvtop_get_nvlink_info() just returns the cached copy
  // in the draw path.
  // "supported but no bridge" case: version is probed before link state, so
  // cached_version > 0 means NVLink hardware exists even with linkCount == 0.
  if (nvmlDeviceGetNvLinkState) {
    unsigned int linkCount = nvlink_probe_and_cache(gpu_info);
    if (linkCount > 0 || gpu_info->nvlink_cached_version > 0) {
      // Throughput + cached info struct (handles 0-link case for display)
      nvlink_refresh_cached_info(gpu_info, linkCount);
    }
  }
}

static void gpuinfo_nvidia_get_process_utilization(struct gpu_info_nvidia *gpu_info, unsigned num_processes_recovered,
                                                   struct gpu_process processes[num_processes_recovered]) {
  nvmlDevice_t device = gpu_info->gpuhandle;

  if (num_processes_recovered && nvmlDeviceGetProcessUtilization) {
    unsigned samples_count = 0;
    nvmlReturn_t retval =
        nvmlDeviceGetProcessUtilization(device, NULL, &samples_count, gpu_info->last_utilization_timestamp);
    // No samples newer than the last timestamp means no process had non-zero
    // utilization during the last sample period. Some drivers report that from
    // the size probe, others from the buffered query: in both cases fall
    // through to the loop that marks processes without a sample as idle.
    // Other errors leave the utilization unknown.
    if (retval != NVML_ERROR_INSUFFICIENT_SIZE && retval != NVML_ERROR_NOT_FOUND)
      return;
    if (retval == NVML_ERROR_INSUFFICIENT_SIZE && samples_count > 0) {
      nvmlProcessUtilizationSample_t *samples = malloc(samples_count * sizeof(*samples));
      retval = nvmlDeviceGetProcessUtilization(device, samples, &samples_count, gpu_info->last_utilization_timestamp);
      if (retval == NVML_ERROR_NOT_FOUND) {
        samples_count = 0;
      } else if (retval != NVML_SUCCESS) {
        free(samples);
        return;
      }
      unsigned long long newest_timestamp_candidate = gpu_info->last_utilization_timestamp;
      for (unsigned i = 0; i < samples_count; ++i) {
        bool process_matched = false;
        for (unsigned j = 0; !process_matched && j < num_processes_recovered; ++j) {
          // Filter out samples due to inconsistency in the results returned by
          // the function nvmlDeviceGetProcessUtilization (see bug #110 on
          // Github). Check for a valid running process returned by
          // nvmlDeviceGetComputeRunningProcesses or
          // nvmlDeviceGetGraphicsRunningProcesses, filter out inconsistent
          // utilization value greater than 100% and filter out timestamp results
          // that are less recent than what we were asking for
          if ((pid_t)samples[i].pid == processes[j].pid && samples[i].smUtil <= 100 && samples[i].encUtil <= 100 &&
              samples[i].decUtil <= 100 && samples[i].timeStamp > gpu_info->last_utilization_timestamp) {
            // Collect the largest valid timestamp for this device to filter out
            // the samples during the next call to the function
            // nvmlDeviceGetProcessUtilization
            if (samples[i].timeStamp > newest_timestamp_candidate)
              newest_timestamp_candidate = samples[i].timeStamp;

            SET_GPUINFO_PROCESS(&processes[j], gpu_usage, samples[i].smUtil);
            SET_GPUINFO_PROCESS(&processes[j], encode_usage, samples[i].encUtil);
            SET_GPUINFO_PROCESS(&processes[j], decode_usage, samples[i].decUtil);
            process_matched = true;
          }
        }
      }
      gpu_info->last_utilization_timestamp = newest_timestamp_candidate;
      free(samples);
    }
  }
  // Mark the ones w/o update since last sample period to 0% usage
  for (unsigned j = 0; j < num_processes_recovered; ++j) {
    if (!IS_VALID(gpuinfo_process_gpu_usage_valid, processes[j].valid))
      SET_GPUINFO_PROCESS(&processes[j], gpu_usage, 0);
    if (!IS_VALID(gpuinfo_process_encode_usage_valid, processes[j].valid))
      SET_GPUINFO_PROCESS(&processes[j], encode_usage, 0);
    if (!IS_VALID(gpuinfo_process_decode_usage_valid, processes[j].valid))
      SET_GPUINFO_PROCESS(&processes[j], decode_usage, 0);
  }
}

static void gpuinfo_nvidia_get_running_processes(struct gpu_info *_gpu_info) {
  struct gpu_info_nvidia *gpu_info = container_of(_gpu_info, struct gpu_info_nvidia, base);
  nvmlDevice_t device = gpu_info->gpuhandle;
  bool validProcessGathering = false;
  _gpu_info->processes_query_succeeded = false;
  for (unsigned version = 3; !validProcessGathering && version > 0; version--) {
    bool process_query_failed = false;
    // Get the size of the actual function being used
    size_t sizeof_nvmlProcessInfo;
    switch (version) {
    case 3:
      sizeof_nvmlProcessInfo = sizeof(nvmlProcessInfo_v3_t);
      break;
    case 2:
      sizeof_nvmlProcessInfo = sizeof(nvmlProcessInfo_v2_t);
      break;
    default:
      sizeof_nvmlProcessInfo = sizeof(nvmlProcessInfo_v1_t);
      break;
    }

    _gpu_info->processes_count = 0;
    static size_t array_size = 0;
    static char *retrieved_infos = NULL;
    unsigned graphical_count = 0, compute_count = 0, recovered_count;
    if (nvmlDeviceGetGraphicsRunningProcesses[version]) {
    retry_query_graphical:
      recovered_count = array_size;
      last_nvml_return_status =
          nvmlDeviceGetGraphicsRunningProcesses[version](device, &recovered_count, retrieved_infos);
      if (last_nvml_return_status == NVML_ERROR_INSUFFICIENT_SIZE) {
        array_size += COMMON_PROCESS_LINEAR_REALLOC_INC;
        retrieved_infos = reallocarray(retrieved_infos, array_size, sizeof_nvmlProcessInfo);
        if (!retrieved_infos) {
          perror("Could not re-allocate memory: ");
          exit(EXIT_FAILURE);
        }
        goto retry_query_graphical;
      }
      if (last_nvml_return_status == NVML_SUCCESS) {
        validProcessGathering = true;
        graphical_count = recovered_count;
      } else if (last_nvml_return_status != NVML_ERROR_NOT_SUPPORTED &&
                 last_nvml_return_status != NVML_ERROR_FUNCTION_NOT_FOUND) {
        process_query_failed = true;
      }
    }

    if (nvmlDeviceGetComputeRunningProcesses[version]) {
    retry_query_compute:
      recovered_count = array_size - graphical_count;
      last_nvml_return_status = nvmlDeviceGetComputeRunningProcesses[version](
          device, &recovered_count, retrieved_infos + graphical_count * sizeof_nvmlProcessInfo);
      if (last_nvml_return_status == NVML_ERROR_INSUFFICIENT_SIZE) {
        array_size += COMMON_PROCESS_LINEAR_REALLOC_INC;
        retrieved_infos = reallocarray(retrieved_infos, array_size, sizeof_nvmlProcessInfo);
        if (!retrieved_infos) {
          perror("Could not re-allocate memory: ");
          exit(EXIT_FAILURE);
        }
        goto retry_query_compute;
      }
      if (last_nvml_return_status == NVML_SUCCESS) {
        validProcessGathering = true;
        compute_count = recovered_count;
      } else if (last_nvml_return_status != NVML_ERROR_NOT_SUPPORTED &&
                 last_nvml_return_status != NVML_ERROR_FUNCTION_NOT_FOUND) {
        process_query_failed = true;
      }
    }

    if (nvmlDeviceGetMPSComputeRunningProcesses[version]) {
    retry_query_compute_MPS:
      recovered_count = array_size - graphical_count - compute_count;
      last_nvml_return_status = nvmlDeviceGetMPSComputeRunningProcesses[version](
          device, &recovered_count, retrieved_infos + (graphical_count + compute_count) * sizeof_nvmlProcessInfo);
      if (last_nvml_return_status == NVML_ERROR_INSUFFICIENT_SIZE) {
        array_size += COMMON_PROCESS_LINEAR_REALLOC_INC;
        retrieved_infos = reallocarray(retrieved_infos, array_size, sizeof_nvmlProcessInfo);
        if (!retrieved_infos) {
          perror("Could not re-allocate memory: ");
          exit(EXIT_FAILURE);
        }
        goto retry_query_compute_MPS;
      }
      if (last_nvml_return_status == NVML_SUCCESS) {
        validProcessGathering = true;
        compute_count += recovered_count;
      } else if (last_nvml_return_status != NVML_ERROR_NOT_SUPPORTED &&
                 last_nvml_return_status != NVML_ERROR_FUNCTION_NOT_FOUND) {
        process_query_failed = true;
      }
    }

    if (!validProcessGathering)
      continue;

    // Unsupported query types are optional, but a failed supported query can
    // hide processes even if another query successfully returned an empty list.
    _gpu_info->processes_query_succeeded = !process_query_failed;
    _gpu_info->processes_count = graphical_count + compute_count;
    if (_gpu_info->processes_count > 0) {
      if (_gpu_info->processes_count > _gpu_info->processes_array_size) {
        _gpu_info->processes_array_size = _gpu_info->processes_count + COMMON_PROCESS_LINEAR_REALLOC_INC;
        _gpu_info->processes =
            reallocarray(_gpu_info->processes, _gpu_info->processes_array_size, sizeof(*_gpu_info->processes));
        if (!_gpu_info->processes) {
          perror("Could not allocate memory: ");
          exit(EXIT_FAILURE);
        }
      }
      memset(_gpu_info->processes, 0, _gpu_info->processes_count * sizeof(*_gpu_info->processes));
      for (unsigned i = 0; i < graphical_count + compute_count; ++i) {
        if (i < graphical_count)
          _gpu_info->processes[i].type = gpu_process_graphical;
        else
          _gpu_info->processes[i].type = gpu_process_compute;
        switch (version) {
        case 2: {
          nvmlProcessInfo_v2_t *pinfo = (nvmlProcessInfo_v2_t *)retrieved_infos;
          _gpu_info->processes[i].pid = pinfo[i].pid;
          _gpu_info->processes[i].gpu_memory_usage = pinfo[i].usedGpuMemory;
        } break;
        case 3: {
          nvmlProcessInfo_v3_t *pinfo = (nvmlProcessInfo_v3_t *)retrieved_infos;
          _gpu_info->processes[i].pid = pinfo[i].pid;
          _gpu_info->processes[i].gpu_memory_usage = pinfo[i].usedGpuMemory;
        } break;
        default: {
          nvmlProcessInfo_v1_t *pinfo = (nvmlProcessInfo_v1_t *)retrieved_infos;
          _gpu_info->processes[i].pid = pinfo[i].pid;
          _gpu_info->processes[i].gpu_memory_usage = pinfo[i].usedGpuMemory;
        } break;
        }
        // NVML_VALUE_NOT_AVAILABLE is the all-ones sentinel, not a byte count.
        if (_gpu_info->processes[i].gpu_memory_usage != ULLONG_MAX)
          SET_VALID(gpuinfo_process_gpu_memory_usage_valid, _gpu_info->processes[i].valid);
      }
    }
  }
  // NVML can return the same PID in the graphics, compute and MPS lists.
  // Its memory is a per-process total, not an allocation for each context:
  // counting it twice would overstate that process' memory in the list.
  unsigned unique_count = 0;
  for (unsigned i = 0; i < _gpu_info->processes_count; ++i) {
    struct gpu_process *process = &_gpu_info->processes[i];
    unsigned match = 0;
    while (match < unique_count && _gpu_info->processes[match].pid != process->pid)
      ++match;
    if (match == unique_count) {
      _gpu_info->processes[unique_count++] = *process;
    } else {
      struct gpu_process *existing = &_gpu_info->processes[match];
      existing->type |= process->type;
      // The queries are not atomic; keep the larger of the two samples.
      if (GPUINFO_PROCESS_FIELD_VALID(process, gpu_memory_usage) &&
          (!GPUINFO_PROCESS_FIELD_VALID(existing, gpu_memory_usage) ||
           process->gpu_memory_usage > existing->gpu_memory_usage))
        SET_GPUINFO_PROCESS(existing, gpu_memory_usage, process->gpu_memory_usage);
    }
  }
  _gpu_info->processes_count = unique_count;

  // If the GPU is in MIG mode; process utilization is not supported
  if (!(IS_VALID(gpuinfo_multi_instance_mode_valid, gpu_info->base.dynamic_info.valid) &&
        gpu_info->base.dynamic_info.multi_instance_mode))
    gpuinfo_nvidia_get_process_utilization(gpu_info, _gpu_info->processes_count, _gpu_info->processes);
}

// NVML NVLink enums (guarded — nvml.h defines these; local fallback for older drivers)
#ifndef NVML_NVLINK_MAX_LINKS_INTERNAL
#define NVML_NVLINK_MAX_LINKS_INTERNAL 36
#endif

// Probe NVLink link count and version, caching results in gpu_info_nvidia to avoid
// repeated NVML API calls on every refresh cycle. linkCount and version are static
// hardware properties — once discovered, they never change during the process lifetime.
// Returns the cached linkCount (0 if no NVLink).
unsigned nvlink_probe_and_cache(struct gpu_info_nvidia *gpu_info) {
  // Already probed — return cached result (even if linkcount is 0)
  if (gpu_info->nvlink_probed)
    return gpu_info->nvlink_cached_linkcount;

  if (!nvmlDeviceGetNvLinkState) {
    gpu_info->nvlink_probed = true;
    return 0;
  }

  nvmlDevice_t device = gpu_info->gpuhandle;
  unsigned int linkCount = 0;
  unsigned int version = 0;

  // Probe NVLink version BEFORE the link state loop. This succeeds on any GPU
  // with NVLink hardware, even when no bridge is connected (all links return
  // NVML_ERROR_NOT_SUPPORTED from GetNvLinkState). This lets us detect
  // "NVLink supported but no active links" vs "no NVLink hardware at all."
  if (nvmlDeviceGetNvLinkVersion) {
    nvmlReturn_t vret = nvmlDeviceGetNvLinkVersion(device, 0, &version);
    if (vret == NVML_SUCCESS)
      version = nvlink_marketing_version(version);
  }

  // Probe links. A link is counted only if nvmlDeviceGetNvLinkState succeeds
  // AND isActive == 1. Without a bridge, the API returns SUCCESS with isActive=0
  // for all physical link slots — those must NOT be counted.
  // Consume links must be contiguous from 0: we stop at the first inactive link
  // (either isActive=0 or API error) to avoid reporting phantom counts.
  for (unsigned int link = 0; link < NVML_NVLINK_MAX_LINKS_INTERNAL; link++) {
    unsigned int isActive = 0;
    nvmlReturn_t ret = nvmlDeviceGetNvLinkState(device, link, &isActive);
    if (ret == NVML_SUCCESS && isActive) {
      linkCount = link + 1;
    } else if (ret == NVML_ERROR_NOT_SUPPORTED) {
      // This link slot does not exist on this hardware — stop probing.
      break;
    } else {
      // ret != SUCCESS, or isActive == 0: no more active links.
      break;
    }
  }
  // Cache results
  gpu_info->nvlink_probed = true;
  gpu_info->nvlink_cached_linkcount = linkCount;
  gpu_info->nvlink_cached_version = version;
  return linkCount;
}

// Public getter for display-ready flit CRC / CRC data / ECC counts from a struct gpu_info.
// Returns true if baseline has been established at least once.
bool nvtop_get_nvlink_error_counts(struct gpu_info *_gpu_info, unsigned long long *out_errors,
                                   unsigned long long *out_corrections, unsigned long long *out_ecc) {
  // NVLink is an NVIDIA-only technology — skip non-NVIDIA GPUs immediately
  if (strcmp(_gpu_info->vendor->name, "NVIDIA"))
    return false;

  struct gpu_info_nvidia *gpu_info = container_of(_gpu_info, struct gpu_info_nvidia, base);
  if (!gpu_info->baseline_errors_read && !gpu_info->baseline_corrections_read && !gpu_info->baseline_ecc_errors_read) {
    return false;
  }
  *out_errors = gpu_info->display_errors;
  *out_corrections = gpu_info->display_corrections;
  *out_ecc = gpu_info->display_ecc_errors;
  return true;
}

// Remap raw NVML NVLink protocol version to the marketing version.
// NVML raw values do NOT equal marketing versions (raw 5 = 3.1 -> rounds to 3).
static unsigned int nvlink_marketing_version(unsigned int raw_version) {
  // Raw NVML value to rounded marketing major version.
  switch (raw_version) {
  case 1:
    return 1;
  case 2:
    return 2;
  case 3:
    return 2; // NVLink 2.2 -> 2
  case 4:
    return 3; // NVLink 3.0 -> 3
  case 5:
    return 3; // NVLink 3.1 -> 3
  case 6:
    return 4; // NVLink 4.0
  case 7:
    return 5; // NVLink 5.0
  case 8:
    return 6; // NVLink 6.0 (Rubin)
  default:
    return raw_version;
  }
}

// Get NVLink info (version, link count, aggregate throughput via NVML API).
// Populate cached_nvlink_info with link count, version, throughput, and
// flit CRC / CRC data / ECC counts.
// Called from refresh_dynamic_info on every refresh cycle (refresh path).
// GPUs are non-hot-swappable, so all NVLink data is computed here and cached —
// nvtop_get_nvlink_info() in the draw path just returns the cached copy.
static void nvlink_refresh_cached_info(struct gpu_info_nvidia *gpu_info, unsigned int linkCount) {
  struct nvlink_info *cache = &gpu_info->cached_nvlink_info;

  cache->supported = true;
  cache->num_links = linkCount;
  cache->version = gpu_info->nvlink_cached_version;

  // Throughput: skip entirely when there are 0 links (nothing to measure).
  if (linkCount == 0) {
    cache->has_throughput = false;
    cache->aggregate_tx = 0;
    cache->aggregate_rx = 0;
    cache->total_errors = 0;
    cache->total_corrections = 0;
    cache->total_ecc_errors = 0;
    gpu_info->cached_nvlink_info_populated = true;
    return;
  }

  // Throughput, CRC errors and ECC errors via NVML API in a single batched call.
  // DATA fields (138/139) report payload throughput (data only); RAW fields
  // (140/141) would include protocol overhead. scopeId=UINT_MAX aggregates
  // across all links, as documented for these throughput fields.
  // CRC error fields (38 = flit, 45 = data) are per-link (all lanes of one link,
  // selected by scopeId), so each is queried once per active link and summed for
  // the per-device total. Field 160 (ECC) is already a per-device all-links aggregate.
  // A single batched NVML call runs on every refresh; the delta to the previous
  // poll yields the per-second rate regardless of the refresh interval.
  nvtop_time current_time;
  nvtop_get_current_time(&current_time);
  double delta_s =
      (gpu_info->nvlink_last_poll_time.tv_sec > 0) ? nvtop_difftime(gpu_info->nvlink_last_poll_time, current_time) : 0;

  // Single batched nvmlDeviceGetFieldValues call for TX, RX, per-link flit/data
  // CRC errors, and ECC errors. Each entry's nvmlReturn field is checked
  // individually for validity.
  nvmlFieldValue_t batch[2 * linkCount + 3];
  memset(batch, 0, sizeof(batch));
  batch[0].fieldId = NVML_FI_DEV_NVLINK_THROUGHPUT_DATA_TX;
  batch[0].scopeId = UINT_MAX;
  batch[1].fieldId = NVML_FI_DEV_NVLINK_THROUGHPUT_DATA_RX;
  batch[1].scopeId = UINT_MAX;
  for (unsigned int link = 0; link < linkCount; link++) {
    batch[2 + 2 * link].fieldId = NVML_FI_DEV_NVLINK_CRC_FLIT_ERROR_COUNT_TOTAL;
    batch[2 + 2 * link].scopeId = link;
    batch[3 + 2 * link].fieldId = NVML_FI_DEV_NVLINK_CRC_DATA_ERROR_COUNT_TOTAL;
    batch[3 + 2 * link].scopeId = link;
  }
  batch[2 + 2 * linkCount].fieldId = NVML_FI_DEV_NVLINK_ECC_DATA_ERROR_COUNT_TOTAL;
  batch[2 + 2 * linkCount].scopeId = 0;

  unsigned long long new_tx = 0, new_rx = 0, new_flit_errors = 0, new_data_crc_errors = 0, new_ecc_errors = 0;
  bool got_tx = false, got_rx = false, got_flit_errors = false, got_data_crc_errors = false, got_ecc_errors = false;

  if (nvmlDeviceGetFieldValues) {
    nvmlReturn_t ret = nvmlDeviceGetFieldValues(gpu_info->gpuhandle, 2 * linkCount + 3, batch);
    if (ret == NVML_SUCCESS) {
      if (batch[0].nvmlReturn == NVML_SUCCESS) {
        new_tx = batch[0].value.ullVal;
        got_tx = true;
      }
      if (batch[1].nvmlReturn == NVML_SUCCESS) {
        new_rx = batch[1].value.ullVal;
        got_rx = true;
      }
      // Sum the per-link CRC error totals. Only report a per-device total when
      // every active link answered, to avoid presenting a partial count.
      unsigned int flit_read = 0, crc_data_read = 0;
      for (unsigned int link = 0; link < linkCount; link++) {
        if (batch[2 + 2 * link].nvmlReturn == NVML_SUCCESS) {
          new_flit_errors += batch[2 + 2 * link].value.ullVal;
          flit_read++;
        }
        if (batch[3 + 2 * link].nvmlReturn == NVML_SUCCESS) {
          new_data_crc_errors += batch[3 + 2 * link].value.ullVal;
          crc_data_read++;
        }
      }
      got_flit_errors = flit_read == linkCount;
      got_data_crc_errors = crc_data_read == linkCount;
      if (batch[2 + 2 * linkCount].nvmlReturn == NVML_SUCCESS) {
        new_ecc_errors = batch[2 + 2 * linkCount].value.ullVal;
        got_ecc_errors = true;
      }
    }
  }

  // Throughput delta computation (TX + RX)
  if (got_tx || got_rx) {
    if (gpu_info->nvlink_last_poll_time.tv_sec > 0 && delta_s > 0) {
      unsigned long long delta_tx = (new_tx >= gpu_info->nvlink_last_tx) ? new_tx - gpu_info->nvlink_last_tx : 0;
      unsigned long long delta_rx = (new_rx >= gpu_info->nvlink_last_rx) ? new_rx - gpu_info->nvlink_last_rx : 0;
      cache->aggregate_tx = (unsigned long long)((double)delta_tx / delta_s);
      cache->aggregate_rx = (unsigned long long)((double)delta_rx / delta_s);
      cache->has_throughput = true;
    } else {
      cache->has_throughput = false;
    }
    gpu_info->nvlink_last_tx = new_tx;
    gpu_info->nvlink_last_rx = new_rx;
  } else {
    cache->has_throughput = false;
    cache->aggregate_tx = 0;
    cache->aggregate_rx = 0;
  }
  gpu_info->nvlink_last_poll_time = current_time;

  // Flit CRC errors (field 38) -- baseline subtraction shows errors since launch
  if (got_flit_errors) {
    if (!gpu_info->baseline_errors_read) {
      gpu_info->baseline_errors = new_flit_errors;
      gpu_info->display_errors = 0;
      gpu_info->baseline_errors_read = true;
    } else {
      gpu_info->display_errors =
          new_flit_errors > gpu_info->baseline_errors ? new_flit_errors - gpu_info->baseline_errors : 0;
    }
  }

  // CRC data errors (field 45) -- same baseline subtraction pattern
  if (got_data_crc_errors) {
    if (!gpu_info->baseline_corrections_read) {
      gpu_info->baseline_corrections = new_data_crc_errors;
      gpu_info->display_corrections = 0;
      gpu_info->baseline_corrections_read = true;
    } else {
      gpu_info->display_corrections = new_data_crc_errors > gpu_info->baseline_corrections
                                          ? new_data_crc_errors - gpu_info->baseline_corrections
                                          : 0;
    }
  }

  // ECC data errors (field 160) -- same baseline subtraction pattern
  if (got_ecc_errors) {
    if (!gpu_info->baseline_ecc_errors_read) {
      gpu_info->baseline_ecc_errors = new_ecc_errors;
      gpu_info->display_ecc_errors = 0;
      gpu_info->baseline_ecc_errors_read = true;
    } else {
      gpu_info->display_ecc_errors =
          new_ecc_errors > gpu_info->baseline_ecc_errors ? new_ecc_errors - gpu_info->baseline_ecc_errors : 0;
    }
  }

  // Flit CRC / CRC data / ECC counts from display-ready fields
  cache->total_errors = gpu_info->display_errors;
  cache->total_corrections = gpu_info->display_corrections;
  cache->total_ecc_errors = gpu_info->display_ecc_errors;

  gpu_info->cached_nvlink_info_populated = true;
}

// Return cached nvlink_info struct. Called from the draw path (draw_gpu_info_ncurses)
// to avoid redundant NVML calls and CLI forks on every draw cycle.
// GPUs are non-hot-swappable, so the cached struct is authoritative.
// For the startup probe (nvtop_probe_nvlink_list) before refresh_dynamic_info has run,
// falls back to computing on-demand.
unsigned nvtop_get_nvlink_info(struct gpu_info *_gpu_info, struct nvlink_info *nvlink_info) {
  if (!_gpu_info || !nvlink_info)
    return 0;

  // NVLink is an NVIDIA-only technology — skip non-NVIDIA GPUs immediately
  if (strcmp(_gpu_info->vendor->name, "NVIDIA")) {
    memset(nvlink_info, 0, sizeof(*nvlink_info));
    return 0;
  }

  struct gpu_info_nvidia *gpu_info = container_of(_gpu_info, struct gpu_info_nvidia, base);

  // If cached info is available (after first refresh), just return it.
  // This is the fast path — eliminates all NVML calls and CLI forks in the draw path.
  if (gpu_info->cached_nvlink_info_populated) {
    memcpy(nvlink_info, &gpu_info->cached_nvlink_info, sizeof(*nvlink_info));
    return nvlink_info->num_links;
  }

  // Fallback for startup probe (nvtop_probe_nvlink_list) before refresh_dynamic_info ran:
  // Populate minimal info (link count + version, no throughput) to determine if NVLink exists.
  // "supported but no bridge" case: version probed before link state, so set supported=true
  // even when linkCount == 0 if we got a version reading.
  if (!nvmlDeviceGetNvLinkState)
    return 0;

  memset(nvlink_info, 0, sizeof(*nvlink_info));

  unsigned int linkCount = nvlink_probe_and_cache(gpu_info);

  if (gpu_info->nvlink_cached_version > 0) {
    // NVLink hardware detected (version read succeeded), even if no links active.
    nvlink_info->supported = true;
    nvlink_info->num_links = linkCount;
    nvlink_info->version = gpu_info->nvlink_cached_version;
  }

  return nvlink_info->num_links;
}

// Reset all NVLink caches for a single GPU. Called when monitored device set changes.
void nvtop_reset_nvlink_cache(struct gpu_info *_gpu_info) {
  // NVLink is an NVIDIA-only technology — skip non-NVIDIA GPUs immediately
  if (strcmp(_gpu_info->vendor->name, "NVIDIA"))
    return;

  struct gpu_info_nvidia *gpu_info = container_of(_gpu_info, struct gpu_info_nvidia, base);
  gpu_info->nvlink_probed = false;
  gpu_info->nvlink_cached_linkcount = 0;
  gpu_info->nvlink_cached_version = 0;
  gpu_info->cached_nvlink_info_populated = false;
  memset(&gpu_info->cached_nvlink_info, 0, sizeof(gpu_info->cached_nvlink_info));
  gpu_info->baseline_errors = 0;
  gpu_info->baseline_corrections = 0;
  gpu_info->baseline_ecc_errors = 0;
  gpu_info->display_errors = 0;
  gpu_info->display_corrections = 0;
  gpu_info->display_ecc_errors = 0;
  gpu_info->baseline_errors_read = false;
  gpu_info->baseline_corrections_read = false;
  gpu_info->baseline_ecc_errors_read = false;
  gpu_info->nvlink_last_tx = 0;
  gpu_info->nvlink_last_rx = 0;
  gpu_info->nvlink_last_poll_time = (struct timespec){0};
}

// Memory ECC support: probe the volatile corrected ECC counter once. Consumer GPUs
// return NVML_ERROR_NOT_SUPPORTED, so the layout can skip the ECC field entirely.
bool nvtop_get_ecc_support(struct gpu_info *_gpu_info) {
  // Memory ECC is an NVIDIA-specific NVML query
  if (strcmp(_gpu_info->vendor->name, "NVIDIA"))
    return false;

  if (!nvmlDeviceGetTotalEccErrors)
    return false;

  struct gpu_info_nvidia *gpu_info = container_of(_gpu_info, struct gpu_info_nvidia, base);
  unsigned long long ecc_count = 0;
  nvmlReturn_t ret =
      nvmlDeviceGetTotalEccErrors(gpu_info->gpuhandle, NVML_MEMORY_ERROR_TYPE_CORRECTED, NVML_VOLATILE_ECC, &ecc_count);
  return ret == NVML_SUCCESS;
}
