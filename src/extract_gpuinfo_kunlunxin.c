/*
 * Copyright (C) 2026 The nvtop4xpu contributors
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
 */

// Kunlunxin XPU backend for nvtop.
//
// Kunlunxin (Biren-based P800 OAM and other cards) ship an XPU runtime
// environment (XRE) whose management library, libxpunvidia-ml.so.1, mirrors
// the NVIDIA Management Library (NVML) ABI: same function names, argument
// layouts and error codes. Rather than including a vendor header, this
// backend declares the minimal NVML subset it uses and resolves everything at
// runtime through dlopen/dlsym, so nvtop compiles on machines without any
// Kunlunxin SDK and simply reports no device when the library is absent.
//
// Symbol versions differ across XRE releases (e.g. some export only
// nvmlInit where others export nvmlInit_v2, and the process queries come in
// v1/v2/v3 flavours), so every call site falls back from the newest symbol to
// the unversioned one. Optional metrics whose query fails are left invalid
// and render as N/A instead of failing the backend.

#include <dlfcn.h>
#include <errno.h>
#include <limits.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include "list.h"
#include "nvtop/common.h"
#include "nvtop/extract_gpuinfo_common.h"

/* ------------------------------------------------------------------ */
/* Minimal NVML ABI declarations (self-contained, no SDK headers)      */
/* ------------------------------------------------------------------ */

typedef enum {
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

typedef struct nvmlDevice_st *nvmlDevice_t;

// nvmlDeviceGetTemperature sensor selector; 0 is the GPU die sensor.
#define NVML_KX_TEMPERATURE_GPU 0
// nvmlDeviceGetClockInfo clock domains (NVML_CLOCK_*).
#define NVML_KX_CLOCK_GRAPHICS 0
#define NVML_KX_CLOCK_SM 1
#define NVML_KX_CLOCK_MEM 2

typedef struct {
  char busIdLegacy[16];
  unsigned int domain;
  unsigned int bus;
  unsigned int device;
  unsigned int pciDeviceId;
  unsigned int pciSubSystemId;
  char busId[32];
} nvmlPciInfo_t;

typedef struct {
  unsigned long long total;
  unsigned long long free;
  unsigned long long used;
} nvmlMemory_v1_t;

typedef struct {
  unsigned int gpu;
  unsigned int memory;
} nvmlUtilization_t;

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
  unsigned long long usedGpuCcProtectedMemory;
} nvmlProcessInfo_v3_t;

/* Function pointer prototypes ------------------------------------------------*/

typedef nvmlReturn_t (*nvmlInit_fn)(void);
typedef nvmlReturn_t (*nvmlShutdown_fn)(void);
typedef const char *(*nvmlErrorString_fn)(nvmlReturn_t);
typedef nvmlReturn_t (*nvmlDeviceGetCount_fn)(unsigned int *);
typedef nvmlReturn_t (*nvmlDeviceGetHandleByIndex_fn)(unsigned int, nvmlDevice_t *);
typedef nvmlReturn_t (*nvmlDeviceGetName_fn)(nvmlDevice_t, char *, unsigned int);
typedef nvmlReturn_t (*nvmlDeviceGetPciInfo_fn)(nvmlDevice_t, nvmlPciInfo_t *);
typedef nvmlReturn_t (*nvmlDeviceGetClockInfo_fn)(nvmlDevice_t, int, unsigned int *);
typedef nvmlReturn_t (*nvmlDeviceGetMaxClockInfo_fn)(nvmlDevice_t, int, unsigned int *);
typedef nvmlReturn_t (*nvmlDeviceGetUtilizationRates_fn)(nvmlDevice_t, nvmlUtilization_t *);
typedef nvmlReturn_t (*nvmlDeviceGetMemoryInfo_fn)(nvmlDevice_t, nvmlMemory_v1_t *);
typedef nvmlReturn_t (*nvmlDeviceGetTemperature_fn)(nvmlDevice_t, int, unsigned int *);
typedef nvmlReturn_t (*nvmlDeviceGetPowerUsage_fn)(nvmlDevice_t, unsigned int *);
typedef nvmlReturn_t (*nvmlDeviceGetEnforcedPowerLimit_fn)(nvmlDevice_t, unsigned int *);
typedef nvmlReturn_t (*nvmlDeviceGetFanSpeed_fn)(nvmlDevice_t, unsigned int *);
typedef nvmlReturn_t (*nvmlDeviceGetCurrPcieLinkGeneration_fn)(nvmlDevice_t, unsigned int *);
typedef nvmlReturn_t (*nvmlDeviceGetCurrPcieLinkWidth_fn)(nvmlDevice_t, unsigned int *);
typedef nvmlReturn_t (*nvmlDeviceGetRunningProcesses_fn)(nvmlDevice_t, unsigned int *, void *);

/* ------------------------------------------------------------------ */
/* Backend state                                                       */
/* ------------------------------------------------------------------ */

struct gpu_info_kunlunxin {
  struct gpu_info base;
  struct list_head allocate_list;
  nvmlDevice_t device;
  // Which process-info struct size the loaded library accepted (0 if none
  // succeeded yet); probed on the first refresh and reused afterwards.
  unsigned process_info_version;
};

static void *libxpuml_handle;
static int last_nvml_return_status = NVML_SUCCESS;
static const char *local_error_string = "";
static LIST_HEAD(allocations);

// Core symbols: without these the backend cannot run.
static nvmlInit_fn nvmlInit;
static nvmlShutdown_fn nvmlShutdown;
static nvmlErrorString_fn nvmlErrorString;
static nvmlDeviceGetCount_fn nvmlDeviceGetCount;
static nvmlDeviceGetHandleByIndex_fn nvmlDeviceGetHandleByIndex;
static nvmlDeviceGetName_fn nvmlDeviceGetName;
static nvmlDeviceGetPciInfo_fn nvmlDeviceGetPciInfo;
static nvmlDeviceGetUtilizationRates_fn nvmlDeviceGetUtilizationRates;
static nvmlDeviceGetMemoryInfo_fn nvmlDeviceGetMemoryInfo;
static nvmlDeviceGetTemperature_fn nvmlDeviceGetTemperature;

// Optional symbols: absence only costs the corresponding metric.
static nvmlDeviceGetClockInfo_fn nvmlDeviceGetClockInfo;
static nvmlDeviceGetMaxClockInfo_fn nvmlDeviceGetMaxClockInfo;
static nvmlDeviceGetPowerUsage_fn nvmlDeviceGetPowerUsage;
static nvmlDeviceGetEnforcedPowerLimit_fn nvmlDeviceGetEnforcedPowerLimit;
static nvmlDeviceGetFanSpeed_fn nvmlDeviceGetFanSpeed;
static nvmlDeviceGetCurrPcieLinkGeneration_fn nvmlDeviceGetCurrPcieLinkGeneration;
static nvmlDeviceGetCurrPcieLinkWidth_fn nvmlDeviceGetCurrPcieLinkWidth;

static nvmlDeviceGetRunningProcesses_fn nvmlDeviceGetGraphicsRunningProcesses[4];
static nvmlDeviceGetRunningProcesses_fn nvmlDeviceGetComputeRunningProcesses[4];

static bool gpuinfo_kunlunxin_init(void);
static void gpuinfo_kunlunxin_shutdown(void);
static const char *gpuinfo_kunlunxin_last_error_string(void);
static bool gpuinfo_kunlunxin_get_device_handles(struct list_head *devices, unsigned *count);
static void gpuinfo_kunlunxin_populate_static_info(struct gpu_info *_gpu_info);
static void gpuinfo_kunlunxin_refresh_dynamic_info(struct gpu_info *_gpu_info);
static void gpuinfo_kunlunxin_get_running_processes(struct gpu_info *_gpu_info);

struct gpu_vendor gpu_vendor_kunlunxin = {
    .init = gpuinfo_kunlunxin_init,
    .shutdown = gpuinfo_kunlunxin_shutdown,
    .last_error_string = gpuinfo_kunlunxin_last_error_string,
    .get_device_handles = gpuinfo_kunlunxin_get_device_handles,
    .populate_static_info = gpuinfo_kunlunxin_populate_static_info,
    .refresh_dynamic_info = gpuinfo_kunlunxin_refresh_dynamic_info,
    .refresh_running_processes = gpuinfo_kunlunxin_get_running_processes,
    .name = "Kunlunxin",
};

__attribute__((constructor)) static void init_extract_gpuinfo_kunlunxin(void) {
  register_gpu_vendor(&gpu_vendor_kunlunxin);
}

/* ------------------------------------------------------------------ */
/* Library loading and symbol resolution                               */
/* ------------------------------------------------------------------ */

// Try the SONAME first (covers LD_LIBRARY_PATH and ldconfig-registered
// directories), then well-known XRE install locations: some distributions
// do not search /usr/lib64 by default (Ubuntu's loader has no entry for it),
// and driver packages can leave the runtime library out of the system cache
// entirely. The ordering follows the NVIDIA backend's SONAME-first rule: an
// unversioned copy can be a stale SDK file that cannot talk to the local
// kernel driver.
static const char *const kunlunxin_ml_libs[] = {
    "libxpunvidia-ml.so.1",
    "libxpunvidia-ml.so",
    "/usr/lib64/libxpunvidia-ml.so.1",
    "/usr/lib/x86_64-linux-gnu/libxpunvidia-ml.so.1",
    "/usr/local/xpu/so/libxpunvidia-ml.so.1",
};

static void *dlsym_optional(void *handle, const char *symbol) { return dlsym(handle, symbol); }

static bool gpuinfo_kunlunxin_init_with_lib(const char *libname) {
  libxpuml_handle = dlopen(libname, RTLD_LAZY);
  if (!libxpuml_handle)
    return false;

  // Init, device count and device handles accept versioned and unversioned
  // symbols depending on the XRE release.
  nvmlInit = dlsym(libxpuml_handle, "nvmlInit_v2");
  if (!nvmlInit)
    nvmlInit = dlsym(libxpuml_handle, "nvmlInit");
  if (!nvmlInit)
    goto init_error_clean_exit;

  nvmlShutdown = dlsym(libxpuml_handle, "nvmlShutdown");
  if (!nvmlShutdown)
    goto init_error_clean_exit;

  nvmlErrorString = dlsym(libxpuml_handle, "nvmlErrorString");

  nvmlDeviceGetCount = dlsym(libxpuml_handle, "nvmlDeviceGetCount_v2");
  if (!nvmlDeviceGetCount)
    nvmlDeviceGetCount = dlsym(libxpuml_handle, "nvmlDeviceGetCount");
  if (!nvmlDeviceGetCount)
    goto init_error_clean_exit;

  nvmlDeviceGetHandleByIndex = dlsym(libxpuml_handle, "nvmlDeviceGetHandleByIndex_v2");
  if (!nvmlDeviceGetHandleByIndex)
    nvmlDeviceGetHandleByIndex = dlsym(libxpuml_handle, "nvmlDeviceGetHandleByIndex");
  if (!nvmlDeviceGetHandleByIndex)
    goto init_error_clean_exit;

  nvmlDeviceGetName = dlsym(libxpuml_handle, "nvmlDeviceGetName");
  if (!nvmlDeviceGetName)
    goto init_error_clean_exit;

  nvmlDeviceGetPciInfo = dlsym(libxpuml_handle, "nvmlDeviceGetPciInfo_v3");
  if (!nvmlDeviceGetPciInfo)
    nvmlDeviceGetPciInfo = dlsym(libxpuml_handle, "nvmlDeviceGetPciInfo_v2");
  if (!nvmlDeviceGetPciInfo)
    nvmlDeviceGetPciInfo = dlsym(libxpuml_handle, "nvmlDeviceGetPciInfo");
  if (!nvmlDeviceGetPciInfo)
    goto init_error_clean_exit;

  nvmlDeviceGetUtilizationRates = dlsym(libxpuml_handle, "nvmlDeviceGetUtilizationRates");
  if (!nvmlDeviceGetUtilizationRates)
    goto init_error_clean_exit;

  nvmlDeviceGetMemoryInfo = dlsym(libxpuml_handle, "nvmlDeviceGetMemoryInfo");
  if (!nvmlDeviceGetMemoryInfo)
    goto init_error_clean_exit;

  nvmlDeviceGetTemperature = dlsym(libxpuml_handle, "nvmlDeviceGetTemperature");
  if (!nvmlDeviceGetTemperature)
    goto init_error_clean_exit;

  // Optional symbols. The Kunlunxin library exports most of these on current
  // XRE releases, but older stacks may lack some; the metrics simply stay
  // invalid and render as N/A.
  nvmlDeviceGetClockInfo = dlsym_optional(libxpuml_handle, "nvmlDeviceGetClockInfo");
  nvmlDeviceGetMaxClockInfo = dlsym_optional(libxpuml_handle, "nvmlDeviceGetMaxClockInfo");
  nvmlDeviceGetPowerUsage = dlsym_optional(libxpuml_handle, "nvmlDeviceGetPowerUsage");
  nvmlDeviceGetEnforcedPowerLimit = dlsym_optional(libxpuml_handle, "nvmlDeviceGetEnforcedPowerLimit");
  nvmlDeviceGetFanSpeed = dlsym_optional(libxpuml_handle, "nvmlDeviceGetFanSpeed");
  nvmlDeviceGetCurrPcieLinkGeneration = dlsym_optional(libxpuml_handle, "nvmlDeviceGetCurrPcieLinkGeneration");
  nvmlDeviceGetCurrPcieLinkWidth = dlsym_optional(libxpuml_handle, "nvmlDeviceGetCurrPcieLinkWidth");

  // Process queries: index 1..3 hold the v1..v3 entry points, index 0 stays
  // unused so the version number doubles as the array index.
  nvmlDeviceGetGraphicsRunningProcesses[3] =
      dlsym_optional(libxpuml_handle, "nvmlDeviceGetGraphicsRunningProcesses_v3");
  nvmlDeviceGetGraphicsRunningProcesses[2] =
      dlsym_optional(libxpuml_handle, "nvmlDeviceGetGraphicsRunningProcesses_v2");
  nvmlDeviceGetGraphicsRunningProcesses[1] = dlsym_optional(libxpuml_handle, "nvmlDeviceGetGraphicsRunningProcesses");
  nvmlDeviceGetComputeRunningProcesses[3] = dlsym_optional(libxpuml_handle, "nvmlDeviceGetComputeRunningProcesses_v3");
  nvmlDeviceGetComputeRunningProcesses[2] = dlsym_optional(libxpuml_handle, "nvmlDeviceGetComputeRunningProcesses_v2");
  nvmlDeviceGetComputeRunningProcesses[1] = dlsym_optional(libxpuml_handle, "nvmlDeviceGetComputeRunningProcesses");

  // An XRE stack without any process entry point simply reports no processes.

  if (nvmlInit() != NVML_SUCCESS)
    goto init_error_clean_exit;

  return true;

init_error_clean_exit:
  dlclose(libxpuml_handle);
  libxpuml_handle = NULL;
  nvmlInit = NULL;
  nvmlShutdown = NULL;
  nvmlErrorString = NULL;
  nvmlDeviceGetCount = NULL;
  nvmlDeviceGetHandleByIndex = NULL;
  nvmlDeviceGetName = NULL;
  nvmlDeviceGetPciInfo = NULL;
  nvmlDeviceGetUtilizationRates = NULL;
  nvmlDeviceGetMemoryInfo = NULL;
  nvmlDeviceGetTemperature = NULL;
  return false;
}

static bool gpuinfo_kunlunxin_init(void) {
  for (size_t i = 0; i < sizeof(kunlunxin_ml_libs) / sizeof(*kunlunxin_ml_libs); ++i) {
    if (gpuinfo_kunlunxin_init_with_lib(kunlunxin_ml_libs[i]))
      return true;
  }
  local_error_string = "Kunlunxin: could not load libxpunvidia-ml.so.1";
  return false;
}

static void gpuinfo_kunlunxin_shutdown(void) {
  if (libxpuml_handle) {
    nvmlShutdown();
    dlclose(libxpuml_handle);
    libxpuml_handle = NULL;
    local_error_string = "Kunlunxin: library shut down";
  }

  struct gpu_info_kunlunxin *allocated, *tmp;
  list_for_each_entry_safe(allocated, tmp, &allocations, allocate_list) {
    list_del(&allocated->allocate_list);
    free(allocated);
  }
}

static const char *gpuinfo_kunlunxin_last_error_string(void) {
  if (local_error_string)
    return local_error_string;
  if (libxpuml_handle && nvmlErrorString)
    return nvmlErrorString(last_nvml_return_status);
  return "An unanticipated error occurred while accessing Kunlunxin XPU "
         "information\n";
}

/* ------------------------------------------------------------------ */
/* Device discovery and static information                             */
/* ------------------------------------------------------------------ */

static bool gpuinfo_kunlunxin_get_device_handles(struct list_head *devices, unsigned *count) {
  if (!libxpuml_handle)
    return false;

  unsigned num_devices = 0;
  last_nvml_return_status = nvmlDeviceGetCount(&num_devices);
  if (last_nvml_return_status != NVML_SUCCESS)
    return false;

  struct gpu_info_kunlunxin *gpu_infos = calloc(num_devices, sizeof(*gpu_infos));
  if (!gpu_infos) {
    local_error_string = strerror(errno);
    return false;
  }
  list_add(&gpu_infos[0].allocate_list, &allocations);

  *count = 0;
  for (unsigned i = 0; i < num_devices; ++i) {
    nvmlDevice_t device;
    last_nvml_return_status = nvmlDeviceGetHandleByIndex(i, &device);
    if (last_nvml_return_status != NVML_SUCCESS)
      continue;

    nvmlPciInfo_t pci_info;
    last_nvml_return_status = nvmlDeviceGetPciInfo(device, &pci_info);
    if (last_nvml_return_status != NVML_SUCCESS)
      continue;

    struct gpu_info_kunlunxin *gpu = &gpu_infos[*count];
    gpu->base.vendor = &gpu_vendor_kunlunxin;
    gpu->device = device;
    gpu->process_info_version = 0;
    strncpy(gpu->base.pdev, pci_info.busIdLegacy, PDEV_LEN - 1);
    gpu->base.pdev[PDEV_LEN - 1] = '\0';

    list_add_tail(&gpu->base.list, devices);
    (*count)++;
  }

  return true;
}

static void gpuinfo_kunlunxin_populate_static_info(struct gpu_info *_gpu_info) {
  struct gpu_info_kunlunxin *gpu_info = container_of(_gpu_info, struct gpu_info_kunlunxin, base);
  struct gpuinfo_static_info *static_info = &gpu_info->base.static_info;

  static_info->integrated_graphics = false;
  static_info->encode_decode_shared = false;
  static_info->memory_shared_with_host = false;

  // device_name is a char array, so copy through snprintf instead of the
  // SET_GPUINFO_STATIC macro (which assigns the field directly).
  const char *fallback_name = "Kunlunxin XPU"; // shown when the model query fails
  last_nvml_return_status = nvmlDeviceGetName(gpu_info->device, static_info->device_name, MAX_DEVICE_NAME);
  if (last_nvml_return_status == NVML_SUCCESS && static_info->device_name[0] != '\0') {
    SET_VALID(gpuinfo_device_name_valid, static_info->valid);
  } else {
    snprintf(static_info->device_name, sizeof(static_info->device_name), "%s", fallback_name);
    SET_VALID(gpuinfo_device_name_valid, static_info->valid);
  }
}

/* ------------------------------------------------------------------ */
/* Dynamic information                                                 */
/* ------------------------------------------------------------------ */

static void gpuinfo_kunlunxin_refresh_dynamic_info(struct gpu_info *_gpu_info) {
  struct gpu_info_kunlunxin *gpu_info = container_of(_gpu_info, struct gpu_info_kunlunxin, base);
  struct gpuinfo_dynamic_info *dynamic_info = &gpu_info->base.dynamic_info;
  nvmlDevice_t device = gpu_info->device;

  RESET_ALL(dynamic_info->valid);

  // Clock: take the maximum of the graphics and SM domains, as NVIDIA's
  // backend does. Some idle P800 stacks report a 0 MHz graphics domain; a
  // zero value on both domains means no usable clock reading, so leave it
  // invalid rather than pinning the graph to the floor.
  bool graphics_clock_valid = false;
  bool sm_clock_valid = false;
  unsigned graphics_clock = 0;
  unsigned sm_clock = 0;
  if (nvmlDeviceGetClockInfo) {
    last_nvml_return_status = nvmlDeviceGetClockInfo(device, NVML_KX_CLOCK_GRAPHICS, &graphics_clock);
    graphics_clock_valid = last_nvml_return_status == NVML_SUCCESS;
    last_nvml_return_status = nvmlDeviceGetClockInfo(device, NVML_KX_CLOCK_SM, &sm_clock);
    sm_clock_valid = last_nvml_return_status == NVML_SUCCESS;
  }

  unsigned gpu_clock = 0;
  if (graphics_clock_valid && sm_clock_valid)
    gpu_clock = graphics_clock > sm_clock ? graphics_clock : sm_clock;
  else if (graphics_clock_valid)
    gpu_clock = graphics_clock;
  else if (sm_clock_valid)
    gpu_clock = sm_clock;

  if (gpu_clock > 0)
    SET_GPUINFO_DYNAMIC(dynamic_info, gpu_clock_speed, gpu_clock);

  if (nvmlDeviceGetMaxClockInfo) {
    unsigned max_clock = 0;
    last_nvml_return_status = nvmlDeviceGetMaxClockInfo(device, NVML_KX_CLOCK_GRAPHICS, &max_clock);
    if (last_nvml_return_status == NVML_SUCCESS && max_clock > 0)
      SET_GPUINFO_DYNAMIC(dynamic_info, gpu_clock_speed_max, max_clock);
  }

  // Memory clock domain; unsupported or zero on some stacks.
  if (nvmlDeviceGetClockInfo) {
    unsigned mem_clock = 0;
    last_nvml_return_status = nvmlDeviceGetClockInfo(device, NVML_KX_CLOCK_MEM, &mem_clock);
    if (last_nvml_return_status == NVML_SUCCESS && mem_clock > 0)
      SET_GPUINFO_DYNAMIC(dynamic_info, mem_clock_speed, mem_clock);
  }

  // Compute and memory utilization rates (percent).
  nvmlUtilization_t utilization = {0, 0};
  last_nvml_return_status = nvmlDeviceGetUtilizationRates(device, &utilization);
  if (last_nvml_return_status == NVML_SUCCESS) {
    SET_GPUINFO_DYNAMIC(dynamic_info, gpu_util_rate, utilization.gpu);
    if (utilization.memory <= 100)
      SET_GPUINFO_DYNAMIC(dynamic_info, mem_util_rate, utilization.memory);
  }

  // Device memory (bytes). The Kunlunxin stack reports allocations the driver
  // has reserved for contexts as used memory, which can differ from the
  // per-process sum xpu-smi shows; the values are the device accounting.
  nvmlMemory_v1_t memory_info = {0, 0, 0};
  last_nvml_return_status = nvmlDeviceGetMemoryInfo(device, &memory_info);
  if (last_nvml_return_status == NVML_SUCCESS && memory_info.total != 0) {
    SET_GPUINFO_DYNAMIC(dynamic_info, total_memory, memory_info.total);
    SET_GPUINFO_DYNAMIC(dynamic_info, free_memory, memory_info.free);
    SET_GPUINFO_DYNAMIC(dynamic_info, used_memory, memory_info.used);
    if (memory_info.total != 0)
      SET_GPUINFO_DYNAMIC(dynamic_info, mem_util_rate, memory_info.used * 100 / memory_info.total);
  }

  // Temperature (degrees Celsius, GPU die sensor).
  unsigned temperature = 0;
  last_nvml_return_status = nvmlDeviceGetTemperature(device, NVML_KX_TEMPERATURE_GPU, &temperature);
  if (last_nvml_return_status == NVML_SUCCESS && temperature > 0 && temperature < 200)
    SET_GPUINFO_DYNAMIC(dynamic_info, gpu_temp, temperature);

  // Power draw and enforced limit (milliwatts).
  if (nvmlDeviceGetPowerUsage) {
    unsigned power_draw = 0;
    last_nvml_return_status = nvmlDeviceGetPowerUsage(device, &power_draw);
    if (last_nvml_return_status == NVML_SUCCESS)
      SET_GPUINFO_DYNAMIC(dynamic_info, power_draw, power_draw);
  }
  if (nvmlDeviceGetEnforcedPowerLimit) {
    unsigned power_limit = 0;
    last_nvml_return_status = nvmlDeviceGetEnforcedPowerLimit(device, &power_limit);
    if (last_nvml_return_status == NVML_SUCCESS && power_limit > 0)
      SET_GPUINFO_DYNAMIC(dynamic_info, power_draw_max, power_limit);
  }

  // Fan speed (percent); server cards often have no controllable fan sensor.
  if (nvmlDeviceGetFanSpeed) {
    unsigned fan_speed = 0;
    last_nvml_return_status = nvmlDeviceGetFanSpeed(device, &fan_speed);
    if (last_nvml_return_status == NVML_SUCCESS && fan_speed <= 100)
      SET_GPUINFO_DYNAMIC(dynamic_info, fan_speed, fan_speed);
  }

  // PCIe link properties as reported by the runtime.
  if (nvmlDeviceGetCurrPcieLinkGeneration) {
    unsigned link_gen = 0;
    last_nvml_return_status = nvmlDeviceGetCurrPcieLinkGeneration(device, &link_gen);
    if (last_nvml_return_status == NVML_SUCCESS && link_gen > 0)
      SET_GPUINFO_DYNAMIC(dynamic_info, pcie_link_gen, link_gen);
  }
  if (nvmlDeviceGetCurrPcieLinkWidth) {
    unsigned link_width = 0;
    last_nvml_return_status = nvmlDeviceGetCurrPcieLinkWidth(device, &link_width);
    if (last_nvml_return_status == NVML_SUCCESS && link_width > 0)
      SET_GPUINFO_DYNAMIC(dynamic_info, pcie_link_width, link_width);
  }
}

/* ------------------------------------------------------------------ */
/* Running processes                                                   */
/* ------------------------------------------------------------------ */

static size_t process_info_size(unsigned version) {
  switch (version) {
  case 3:
    return sizeof(nvmlProcessInfo_v3_t);
  case 2:
    return sizeof(nvmlProcessInfo_v2_t);
  default:
    return sizeof(nvmlProcessInfo_v1_t);
  }
}

// Query one process list at the given struct version. Returns true when the
// library answered successfully; *count receives the process number.
static bool kunlunxin_query_processes(nvmlDeviceGetRunningProcesses_fn fn, nvmlDevice_t device, void *buffer,
                                      unsigned *count) {
  *count = 0;
  if (!fn)
    return false;
  unsigned requested = *count;
  last_nvml_return_status = fn(device, &requested, buffer);
  if (last_nvml_return_status != NVML_ERROR_INSUFFICIENT_SIZE && last_nvml_return_status != NVML_SUCCESS)
    return false;
  *count = requested;
  return true;
}

static void append_process_infos(struct gpu_process *processes, unsigned *count, unsigned max_count,
                                 enum gpu_process_type type, void *raw_infos, unsigned info_count, size_t struct_size) {
  const unsigned char *base = raw_infos;
  for (unsigned i = 0; i < info_count && *count < max_count; ++i) {
    // pid is the first field and usedGpuMemory the second one in all process
    // info struct versions, so reading through a v1 view stays correct for
    // v2/v3 layouts and only the stride follows the real version.
    const nvmlProcessInfo_v1_t *info = (const nvmlProcessInfo_v1_t *)(base + i * struct_size);
    processes[*count].type = type;
    processes[*count].pid = info->pid;
    processes[*count].gpu_memory_usage = info->usedGpuMemory;
    SET_VALID(gpuinfo_process_gpu_memory_usage_valid, processes[*count].valid);
    *count += 1;
  }
}

static void gpuinfo_kunlunxin_get_running_processes(struct gpu_info *_gpu_info) {
  struct gpu_info_kunlunxin *gpu_info = container_of(_gpu_info, struct gpu_info_kunlunxin, base);
  nvmlDevice_t device = gpu_info->device;

  _gpu_info->processes_query_succeeded = false;
  _gpu_info->processes_count = 0;

  // Probe the newest process-info struct the library accepts once, then keep
  // using it. An XRE release exports the flavour matching its header, so a
  // successful version stays valid for the lifetime of the process.
  static const unsigned versions[] = {3, 2, 1};
  for (size_t v = 0; v < sizeof(versions) / sizeof(*versions); ++v) {
    unsigned version = versions[v];
    if (!nvmlDeviceGetGraphicsRunningProcesses[version] && !nvmlDeviceGetComputeRunningProcesses[version])
      continue;
    if (gpu_info->process_info_version != 0 && gpu_info->process_info_version != version)
      continue;

    size_t struct_size = process_info_size(version);

    // Size discovery pass: the buffer argument is NULL, the library answers
    // with the required count (or 0 on success when the list is empty).
    unsigned graphics_count = 0;
    unsigned compute_count = 0;
    bool graphics_ok =
        kunlunxin_query_processes(nvmlDeviceGetGraphicsRunningProcesses[version], device, NULL, &graphics_count);
    bool compute_ok =
        kunlunxin_query_processes(nvmlDeviceGetComputeRunningProcesses[version], device, NULL, &compute_count);
    if (!graphics_ok && !compute_ok)
      continue;

    unsigned total_count = graphics_count + compute_count;
    if (total_count == 0) {
      // The library answered with an empty list; remember the version and
      // report an empty, valid result so the UI clears stale entries.
      gpu_info->process_info_version = version;
      _gpu_info->processes_query_succeeded = true;
      return;
    }

    if (total_count > _gpu_info->processes_array_size) {
      _gpu_info->processes_array_size = total_count + COMMON_PROCESS_LINEAR_REALLOC_INC;
      _gpu_info->processes =
          reallocarray(_gpu_info->processes, _gpu_info->processes_array_size, sizeof(*_gpu_info->processes));
      if (!_gpu_info->processes) {
        perror("Could not allocate memory: ");
        exit(EXIT_FAILURE);
      }
    }
    memset(_gpu_info->processes, 0, total_count * sizeof(*_gpu_info->processes));

    // Data pass: fetch into per-list buffers laid out with the probed struct.
    unsigned process_count = 0;
    bool any_data = false;
    void *graphics_buffer = NULL;
    void *compute_buffer = NULL;

    if (graphics_ok && graphics_count > 0) {
      graphics_buffer = calloc(graphics_count, struct_size);
      if (graphics_buffer) {
        unsigned info_count = graphics_count;
        last_nvml_return_status = nvmlDeviceGetGraphicsRunningProcesses[version](device, &info_count, graphics_buffer);
        if (last_nvml_return_status == NVML_SUCCESS) {
          append_process_infos(_gpu_info->processes, &process_count, total_count, gpu_process_graphical,
                               graphics_buffer, info_count, struct_size);
          any_data = true;
        }
        free(graphics_buffer);
      }
    }

    if (compute_ok && compute_count > 0) {
      compute_buffer = calloc(compute_count, struct_size);
      if (compute_buffer) {
        unsigned info_count = compute_count;
        last_nvml_return_status = nvmlDeviceGetComputeRunningProcesses[version](device, &info_count, compute_buffer);
        if (last_nvml_return_status == NVML_SUCCESS) {
          append_process_infos(_gpu_info->processes, &process_count, total_count, gpu_process_compute, compute_buffer,
                               info_count, struct_size);
          any_data = true;
        }
        free(compute_buffer);
      }
    }

    if (!any_data)
      continue; // try the next lower struct version

    gpu_info->process_info_version = version;
    _gpu_info->processes_count = process_count;
    _gpu_info->processes_query_succeeded = true;
    return;
  }
}
