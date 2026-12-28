/*
 * Copyright (C) 2012 Lauri Kasanen
 * Copyright (C) 2018 Genesis Cloud Ltd.
 * Copyright (C) 2022 YiFei Zhu <zhuyifei1999@gmail.com>
 * Copyright (C) 2022 Maxime Schmitt <maxime.schmitt91@gmail.com>
 * Copyright (C) 2023 Advanced Micro Devices, Inc. All rights reserved.
 *
 * This file is part of Nvtop and adapted from radeontop.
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
#include "nvtop/device_discovery.h"
#include "nvtop/device_runtime_pm.h"
#include "nvtop/extract_gpuinfo.h"
#include "nvtop/extract_gpuinfo_amdgpu_metrics.h"
#include "nvtop/extract_gpuinfo_common.h"
#include "nvtop/extract_processinfo_fdinfo.h"
#include "nvtop/time.h"

#include <assert.h>
#include <dirent.h>
#include <dlfcn.h>
#include <errno.h>
#include <fcntl.h>
#include <inttypes.h>
#include <libdrm/amdgpu.h>
#include <libdrm/amdgpu_drm.h>
#include <limits.h>
#include <math.h>
#include <stdarg.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>
#include <sys/stat.h>
#include <sys/syscall.h>
#include <sys/sysmacros.h>
#include <sys/types.h>
#include <unistd.h>
#include <uthash.h>
#include <xf86drm.h>

// extern
const char *amdgpu_parse_marketing_name(struct amdgpu_gpu_info *info);

// Local function pointers to DRM interface
static typeof(drmGetDevices) *_drmGetDevices;
static typeof(drmGetDevices2) *_drmGetDevices2;
static typeof(drmFreeDevices) *_drmFreeDevices;
static typeof(drmGetVersion) *_drmGetVersion;
static typeof(drmFreeVersion) *_drmFreeVersion;
static typeof(drmGetMagic) *_drmGetMagic;
static typeof(drmAuthMagic) *_drmAuthMagic;
static typeof(drmDropMaster) *_drmDropMaster;

// Local function pointers to amdgpu DRM interface
static typeof(amdgpu_device_initialize) *_amdgpu_device_initialize;
static typeof(amdgpu_device_deinitialize) *_amdgpu_device_deinitialize;
static typeof(amdgpu_get_marketing_name) *_amdgpu_get_marketing_name;
static typeof(amdgpu_query_hw_ip_info) *_amdgpu_query_hw_ip_info;
static typeof(amdgpu_query_gpu_info) *_amdgpu_query_gpu_info;
static typeof(amdgpu_query_info) *_amdgpu_query_info;
static typeof(amdgpu_query_sensor_info) *_amdgpu_query_sensor_info;

static void *libdrm_handle;
static void *libdrm_amdgpu_handle;

static int last_libdrm_return_status = 0;
static char didnt_call_gpuinfo_init[] = "uninitialized";
static const char *local_error_string = didnt_call_gpuinfo_init;

#define HASH_FIND_CLIENT(head, key_ptr, out_ptr) HASH_FIND(hh, head, key_ptr, sizeof(struct unique_cache_id), out_ptr)

#define HASH_ADD_CLIENT(head, in_ptr) HASH_ADD(hh, head, client_id, sizeof(struct unique_cache_id), in_ptr)

#define SET_AMDGPU_CACHE(cachePtr, field, value) SET_VALUE(cachePtr, field, value, amdgpu_cache_)
#define RESET_AMDGPU_CACHE(cachePtr, field) INVALIDATE_VALUE(cachePtr, field, amdgpu_cache_)
#define AMDGPU_CACHE_FIELD_VALID(cachePtr, field) VALUE_IS_VALID(cachePtr, field, amdgpu_cache_)

enum amdgpu_process_info_cache_valid {
  amdgpu_cache_gfx_engine_used_valid = 0,
  amdgpu_cache_compute_engine_used_valid,
  amdgpu_cache_enc_engine_used_valid,
  amdgpu_cache_dec_engine_used_valid,
  amdgpu_cache_process_info_cache_valid_count
};

struct __attribute__((__packed__)) unique_cache_id {
  unsigned client_id;
  pid_t pid;
  char *pdev;
};

struct amdgpu_process_info_cache {
  struct unique_cache_id client_id;
  uint64_t gfx_engine_used;
  uint64_t compute_engine_used;
  uint64_t enc_engine_used;
  uint64_t dec_engine_used;
  nvtop_time last_measurement_tstamp;
  unsigned char valid[(amdgpu_cache_process_info_cache_valid_count + CHAR_BIT - 1) / CHAR_BIT];
  UT_hash_handle hh;
};

struct gpu_info_amdgpu {
  struct gpu_info base;

  drmVersionPtr drmVersion;
  int fd;
  // DRM render node minor. DRM allocates all card/render minors from one global namespace
  // (render minors occupy a range disjoint from card minors), so the render minor uniquely
  // identifies the GPU and matches the KFD node's drm_render_minor even with multiple GPUs.
  int render_minor;
  amdgpu_device_handle amdgpu_device;
  int sysfs_fd;
  bool have_max_clocks;
  unsigned max_gpu_clock;
  unsigned max_mem_clock;
  struct device_pm_pacing pacing;
  bool in_use; // Processes used the GPU at the previous refresh
  // The last hardware sample: the GPU, encoder and decoder rates also count the
  // work of the processes nvtop cannot see
  struct gpuinfo_dynamic_info hardware_sample;

  // We poll the fan frequently enough and want to avoid the open/close overhead of the sysfs file
  FILE *fanSpeedFILE;   // FILE* for this device current fan speed
  FILE *fanRPMFILE;     // FILE* for this device current fan speed in RPM, unless fanSpeedFILE reads it
  bool fanSpeedIsRPM;   // fanSpeedFILE reads the fan speed in RPM
  int fanHwmonFD;       // The hwmon directory, to choose the fan sensor again; -1 once chosen
  FILE *tempSensorFILE;    // FILE* for the hwmon edge temperature, fallback of the GPU_TEMP ioctl
  FILE *hotspotTempFILE;   // FILE* for the hwmon hotspot ("junction") temperature
  FILE *memTempFILE;       // FILE* for the hwmon device memory temperature
  unsigned edgeTempSensor; // N of the hwmon tempN_* edge sensor, 0 if there is none
  unsigned hotspotTempSensor; // N of the hwmon tempN_* "junction" sensor, 0 if there is none
  unsigned memTempSensor;  // N of the hwmon tempN_* "mem" sensor, 0 if there is none
  FILE *PCIeBW;         // FILE* for this device PCIe bandwidth over one second
  int gpuMetricsFD;     // The power management firmware metrics, -1 if unavailable
  FILE *vcnBusyFILE;    // The video engine utilization, in %
  FILE *powerCap;       // FILE* for this device power cap
  FILE *powerCapDefault;

  nvtop_device *amdgpuDevice; // The AMDGPU driver device
  nvtop_device *hwmonDevice;  // The AMDGPU driver hwmon device

  // KFD topology node belonging to this GPU. The GPU id is the key used by the
  // per-process /sys/class/kfd/kfd/proc/<pid>/stats_<gpu_id> directory; it is
  // not the topology node directory index.
  unsigned int kfd_gpu_id;
  unsigned int kfd_cu_count;

  struct amdgpu_process_info_cache *last_update_process_cache, *current_update_process_cache; // Cached processes info

  // Used to compute the actual fan speed
  unsigned maxFanValue;
};

unsigned amdgpu_count;
static struct gpu_info_amdgpu *gpu_infos;

static bool gpuinfo_amdgpu_init(void);
static void gpuinfo_amdgpu_shutdown(void);
static const char *gpuinfo_amdgpu_last_error_string(void);
static bool gpuinfo_amdgpu_get_device_handles(struct list_head *devices, unsigned *count);
static void gpuinfo_amdgpu_populate_static_info(struct gpu_info *_gpu_info);
static void gpuinfo_amdgpu_refresh_dynamic_info(struct gpu_info *_gpu_info);
static void gpuinfo_amdgpu_get_running_processes(struct gpu_info *_gpu_info);
static void gpuinfo_amdgpu_start_pacing(struct gpu_info *_gpu_info, nvtop_time start);

struct gpu_vendor gpu_vendor_amdgpu = {
    .init = gpuinfo_amdgpu_init,
    .shutdown = gpuinfo_amdgpu_shutdown,
    .last_error_string = gpuinfo_amdgpu_last_error_string,
    .get_device_handles = gpuinfo_amdgpu_get_device_handles,
    .populate_static_info = gpuinfo_amdgpu_populate_static_info,
    .refresh_dynamic_info = gpuinfo_amdgpu_refresh_dynamic_info,
    .refresh_running_processes = gpuinfo_amdgpu_get_running_processes,
    .start_pacing = gpuinfo_amdgpu_start_pacing,
    .name = "AMD",
};

static int readAttributeFromDevice(nvtop_device *dev, const char *sysAttr, const char *format, ...);

// SMU13.0.6 only implements AMDGPU_PP_SENSOR_HOTSPOT_TEMP and AMDGPU_PP_SENSOR_MEM_TEMP
// temperature queries. Its useful GPU temperature is exposed as hwmon "junction" instead.
// Resolve the hwmon input attribute to fall back to when the GPU_TEMP ioctl is unavailable.
// Only SOC15 dGPUs (Vega and later) and MI300A expose the hotspot ("junction") and memory
// ("mem") sensors; MI300A has no edge sensor
static unsigned findHwmonTempSensor(nvtop_device *hwmon_device, const char *label);
static FILE *openHwmonTempInput(int hwmonFD, unsigned sensor);

__attribute__((constructor)) static void init_extract_gpuinfo_amdgpu(void) { register_gpu_vendor(&gpu_vendor_amdgpu); }

static int wrap_drmGetDevices(drmDevicePtr devices[], int max_devices) {
  assert(_drmGetDevices2 || _drmGetDevices);

  if (_drmGetDevices2)
    return _drmGetDevices2(0, devices, max_devices);
  return _drmGetDevices(devices, max_devices);
}

static bool parse_drm_fdinfo_amd(struct gpu_info *info, FILE *fdinfo_file, struct gpu_process *process_info);

static bool gpuinfo_amdgpu_init(void) {
  libdrm_handle = dlopen("libdrm.so", RTLD_LAZY);
  if (!libdrm_handle)
    libdrm_handle = dlopen("libdrm.so.2", RTLD_LAZY);
  if (!libdrm_handle)
    libdrm_handle = dlopen("libdrm.so.1", RTLD_LAZY);
  if (!libdrm_handle) {
    local_error_string = dlerror();
    return false;
  }

  _drmGetDevices2 = dlsym(libdrm_handle, "drmGetDevices2");
  if (!_drmGetDevices2)
    _drmGetDevices = dlsym(libdrm_handle, "drmGetDevices");
  if (!_drmGetDevices2 && !_drmGetDevices)
    goto init_error_clean_exit;

  _drmFreeDevices = dlsym(libdrm_handle, "drmFreeDevices");
  if (!_drmFreeDevices)
    goto init_error_clean_exit;

  _drmGetVersion = dlsym(libdrm_handle, "drmGetVersion");
  if (!_drmGetVersion)
    goto init_error_clean_exit;

  _drmFreeVersion = dlsym(libdrm_handle, "drmFreeVersion");
  if (!_drmFreeVersion)
    goto init_error_clean_exit;

  _drmGetMagic = dlsym(libdrm_handle, "drmGetMagic");
  if (!_drmGetMagic)
    goto init_error_clean_exit;

  _drmAuthMagic = dlsym(libdrm_handle, "drmAuthMagic");
  if (!_drmAuthMagic)
    goto init_error_clean_exit;

  _drmDropMaster = dlsym(libdrm_handle, "drmDropMaster");
  if (!_drmDropMaster)
    goto init_error_clean_exit;

  libdrm_amdgpu_handle = dlopen("libdrm_amdgpu.so", RTLD_LAZY);
  if (!libdrm_amdgpu_handle)
    libdrm_amdgpu_handle = dlopen("libdrm_amdgpu.so.1", RTLD_LAZY);

  if (libdrm_amdgpu_handle) {
    _amdgpu_device_initialize = dlsym(libdrm_amdgpu_handle, "amdgpu_device_initialize");
    _amdgpu_device_deinitialize = dlsym(libdrm_amdgpu_handle, "amdgpu_device_deinitialize");
    _amdgpu_get_marketing_name = dlsym(libdrm_amdgpu_handle, "amdgpu_get_marketing_name");
    _amdgpu_query_hw_ip_info = dlsym(libdrm_amdgpu_handle, "amdgpu_query_hw_ip_info");
    _amdgpu_query_info = dlsym(libdrm_amdgpu_handle, "amdgpu_query_info");
    _amdgpu_query_gpu_info = dlsym(libdrm_amdgpu_handle, "amdgpu_query_gpu_info");
    _amdgpu_query_sensor_info = dlsym(libdrm_amdgpu_handle, "amdgpu_query_sensor_info");
  }

  local_error_string = NULL;
  return true;

init_error_clean_exit:
  dlclose(libdrm_handle);
  libdrm_handle = NULL;
  return false;
}

static void clear_amdgpu_process_cache(struct amdgpu_process_info_cache **cache) {
  struct amdgpu_process_info_cache *entry, *tmp;
  HASH_ITER(hh, *cache, entry, tmp) {
    HASH_DEL(*cache, entry);
    free(entry);
  }
}

static void gpuinfo_amdgpu_shutdown(void) {
  for (unsigned i = 0; i < amdgpu_count; ++i) {
    struct gpu_info_amdgpu *gpu_info = &gpu_infos[i];
    if (gpu_info->fanSpeedFILE)
      fclose(gpu_info->fanSpeedFILE);
    if (gpu_info->fanRPMFILE)
      fclose(gpu_info->fanRPMFILE);
    if (gpu_info->fanHwmonFD >= 0)
      close(gpu_info->fanHwmonFD);
    if (gpu_info->tempSensorFILE)
      fclose(gpu_info->tempSensorFILE);
    if (gpu_info->hotspotTempFILE)
      fclose(gpu_info->hotspotTempFILE);
    if (gpu_info->memTempFILE)
      fclose(gpu_info->memTempFILE);
    if (gpu_info->PCIeBW)
      fclose(gpu_info->PCIeBW);
    if (gpu_info->gpuMetricsFD >= 0)
      close(gpu_info->gpuMetricsFD);
    if (gpu_info->vcnBusyFILE)
      fclose(gpu_info->vcnBusyFILE);
    if (gpu_info->powerCap)
      fclose(gpu_info->powerCap);
    if (gpu_info->powerCapDefault)
      fclose(gpu_info->powerCapDefault);
    if (gpu_info->sysfs_fd >= 0)
      close(gpu_info->sysfs_fd);
    nvtop_device_unref(gpu_info->amdgpuDevice);
    nvtop_device_unref(gpu_info->hwmonDevice);
    _drmFreeVersion(gpu_info->drmVersion);
    _amdgpu_device_deinitialize(gpu_info->amdgpu_device);
    close(gpu_info->fd);
    clear_amdgpu_process_cache(&gpu_info->last_update_process_cache);
    clear_amdgpu_process_cache(&gpu_info->current_update_process_cache);
  }
  free(gpu_infos);
  gpu_infos = NULL;
  amdgpu_count = 0;

  if (libdrm_handle) {
    dlclose(libdrm_handle);
    libdrm_handle = NULL;
    local_error_string = didnt_call_gpuinfo_init;
  }

  if (libdrm_amdgpu_handle) {
    dlclose(libdrm_amdgpu_handle);
    libdrm_amdgpu_handle = NULL;
  }
}

static const char *gpuinfo_amdgpu_last_error_string(void) {
  if (local_error_string) {
    return local_error_string;
  } else if (last_libdrm_return_status < 0) {
    switch (last_libdrm_return_status) {
    case DRM_ERR_NO_DEVICE:
      return "no device\n";
    case DRM_ERR_NO_ACCESS:
      return "no access\n";
    case DRM_ERR_NOT_ROOT:
      return "not root\n";
    case DRM_ERR_INVALID:
      return "invalid args\n";
    case DRM_ERR_NO_FD:
      return "no fd\n";
    default:
      return "unknown error\n";
    }
  } else {
    return "An unanticipated error occurred while accessing AMDGPU "
           "information\n";
  }
}

static void authenticate_drm(int fd) {
  drm_magic_t magic;

  if (_drmGetMagic(fd, &magic) < 0) {
    return;
  }

  if (_drmAuthMagic(fd, magic) == 0) {
    if (_drmDropMaster(fd)) {
      perror("Failed to drop DRM master");
      fprintf(
          stderr,
          "\nWARNING: other DRM clients will crash on VT switch while nvtop is running!\npress ENTER to continue\n");
      fgetc(stdin);
    }
    return;
  }

  // XXX: Ideally I'd implement this too, but I'd need to pull in libxcb and yet
  // more functions and structs that may break ABI compatibility.
  // See radeontop auth_xcb.c for what is involved here
  fprintf(stderr, "Failed to authenticate to DRM; XCB authentication unimplemented\n");
}

// Reads an unsigned value from a sysfs file, 0 or the negated errno
static int readUnsignedAt(int dirFD, const char *name, unsigned *value) {
  int fd = openat(dirFD, name, O_RDONLY);
  if (fd < 0)
    return -errno;
  char buf[32];
  ssize_t nread = read(fd, buf, sizeof(buf) - 1);
  int err = nread < 0 ? -errno : 0;
  close(fd);
  if (err)
    return err;
  buf[nread] = '\0';
  return sscanf(buf, "%u", value) == 1 ? 0 : -EINVAL;
}

// Since Linux 6.13, the driver refuses to read the fan while the GPU is runtime suspended (EPERM) or resets (EBUSY):
// earlier kernels wake the GPU to read it
static bool isTemporaryReadError(int err) { return err == -EPERM || err == -EBUSY || err == -EAGAIN; }

// Chooses the source of the fan percentage: the speed the fan spins at, its RPM over the maximum one, when the driver
// reports it, else the PWM duty cycle the fan is driven with. Also opens the file of the RPM, which the interface
// shows when the percentage is unknown. pwm1_enable and fan1_enable give the fan control mode, not whether these are
// reported: the driver hides the attributes it cannot report. Returns false when a source could not be read for now,
// to choose again later rather than settle on the duty cycle.
static bool chooseFanSensor(struct gpu_info_amdgpu *gpu_info, int hwmonFD) {
  static const struct {
    const char *speed, *max;
  } fanSensors[] = {{"fan1_input", "fan1_max"}, {"pwm1", "pwm1_max"}};
  bool chosen = true;
  for (size_t i = 0; i < sizeof(fanSensors) / sizeof(*fanSensors) && !gpu_info->fanSpeedFILE; ++i) {
    unsigned maxSpeedVal, speed;
    int err = readUnsignedAt(hwmonFD, fanSensors[i].max, &maxSpeedVal);
    if (!err && maxSpeedVal == 0)
      continue;
    if (!err)
      err = readUnsignedAt(hwmonFD, fanSensors[i].speed, &speed);
    if (isTemporaryReadError(err)) {
      chosen = false;
      break;
    }
    if (err)
      continue;
    int fanSpeedFD = openat(hwmonFD, fanSensors[i].speed, O_RDONLY);
    gpu_info->fanSpeedFILE = fanSpeedFD >= 0 ? fdopen(fanSpeedFD, "r") : NULL;
    if (!gpu_info->fanSpeedFILE) {
      if (fanSpeedFD >= 0)
        close(fanSpeedFD);
      continue;
    }
    gpu_info->maxFanValue = maxSpeedVal;
    gpu_info->fanSpeedIsRPM = !strcmp(fanSensors[i].speed, "fan1_input");
  }
  if (gpu_info->fanSpeedIsRPM && gpu_info->fanRPMFILE) {
    fclose(gpu_info->fanRPMFILE); // Read once, through fanSpeedFILE
    gpu_info->fanRPMFILE = NULL;
  } else if (!gpu_info->fanSpeedIsRPM && !gpu_info->fanRPMFILE) {
    int fanRPMFD = openat(hwmonFD, "fan1_input", O_RDONLY);
    if (fanRPMFD >= 0) {
      gpu_info->fanRPMFILE = fdopen(fanRPMFD, "r");
      if (!gpu_info->fanRPMFILE)
        close(fanRPMFD);
    }
  }
  return chosen;
}

static void amdgpu_read_reserved_memory_regions(FILE *file, struct gpuinfo_static_info *info) {
  char line[128];
  unsigned count;
  int end = 0;
  info->reserved_memory_region_count = 0;
  if (!fgets(line, sizeof(line), file) || sscanf(line, "list_num=%2u%n", &count, &end) != 1 ||
      strcmp(line + end, "\n") != 0 || count > MAX_RESERVED_MEMORY_REGIONS)
    return;

  for (unsigned index = 0; index < count; ++index) {
    struct gpuinfo_reserved_memory_region *region = &info->reserved_memory_regions[index];
    unsigned entry_index;
    unsigned long long id;
    char size[17];
    end = 0;
    if (!fgets(line, sizeof(line), file) ||
        sscanf(line, "[%2u] id=%10llu (%31[^)]) size=0x%16[0-9a-fA-F] start=0x%*16[0-9a-fA-F]%n", &entry_index,
               &id, region->name, size, &end) != 4 ||
        !end || strcmp(line + end, "\n") != 0 || entry_index != index || id > UINT32_MAX)
      return;
    region->id = id;
    region->size = strtoull(size, NULL, 16);
  }
  if (fgetc(file) == EOF && !ferror(file))
    info->reserved_memory_region_count = count;
}

static void initDeviceSysfsPaths(struct gpu_info_amdgpu *gpu_info) {
  // Open the device sys folder to gather information not available through the DRM driver
  char devicePath[22 + PDEV_LEN];
  snprintf(devicePath, sizeof(devicePath), "/sys/bus/pci/devices/%s", gpu_info->base.pdev);
  nvtop_device_new_from_syspath(&gpu_info->amdgpuDevice, devicePath);
  assert(gpu_info->amdgpuDevice != NULL);

  gpu_info->fanHwmonFD = -1;
  gpu_info->hwmonDevice = nvtop_device_get_hwmon(gpu_info->amdgpuDevice);
  if (gpu_info->hwmonDevice) {
    // Open the device hwmon folder (Fan speed are available there)
    const char *hwmonPath;
    nvtop_device_get_syspath(gpu_info->hwmonDevice, &hwmonPath);
    int hwmonFD = open(hwmonPath, O_RDONLY);

    gpu_info->fanSpeedFILE = NULL;
    gpu_info->fanRPMFILE = NULL;
    gpu_info->fanSpeedIsRPM = false;
    gpu_info->fanHwmonFD = -1;
    if (!chooseFanSensor(gpu_info, hwmonFD))
      gpu_info->fanHwmonFD = dup(hwmonFD);
    // Open the power cap file for dynamic info gathering
    gpu_info->powerCap = NULL;
    int powerCapFD = openat(hwmonFD, "power1_cap", O_RDONLY);
    if (powerCapFD >= 0) {
      gpu_info->powerCap = fdopen(powerCapFD, "r");
      if (!gpu_info->powerCap)
        close(powerCapFD);
    }

    gpu_info->powerCapDefault = NULL;
    int powerCapDefaultFD = openat(hwmonFD, "power1_cap_default", O_RDONLY);
    if (powerCapDefaultFD >= 0) {
      gpu_info->powerCapDefault = fdopen(powerCapDefaultFD, "r");
      if (!gpu_info->powerCapDefault)
        close(powerCapDefaultFD);
    }

    // Open the hwmon edge temperature used when the GPU_TEMP ioctl (which reads the same
    // sensor) is unavailable, and the hotspot and memory temperatures, which have no ioctl.
    // Older hwmon implementations have no labels: their temp1 is the edge sensor.
    gpu_info->edgeTempSensor = findHwmonTempSensor(gpu_info->hwmonDevice, "edge");
    gpu_info->hotspotTempSensor = findHwmonTempSensor(gpu_info->hwmonDevice, "junction");
    if (!gpu_info->edgeTempSensor && !gpu_info->hotspotTempSensor)
      gpu_info->edgeTempSensor = 1;
    gpu_info->tempSensorFILE =
        gpu_info->edgeTempSensor ? openHwmonTempInput(hwmonFD, gpu_info->edgeTempSensor) : NULL;
    gpu_info->hotspotTempFILE =
        gpu_info->hotspotTempSensor ? openHwmonTempInput(hwmonFD, gpu_info->hotspotTempSensor) : NULL;
    gpu_info->memTempSensor = findHwmonTempSensor(gpu_info->hwmonDevice, "mem");
    gpu_info->memTempFILE = gpu_info->memTempSensor ? openHwmonTempInput(hwmonFD, gpu_info->memTempSensor) : NULL;
    close(hwmonFD);
  }

  int sysfsFD = open(devicePath, O_RDONLY | O_DIRECTORY | O_CLOEXEC);
  gpu_info->sysfs_fd = sysfsFD;
  // Reading pcie_bw blocks for about a second in the amdgpu driver on older
  // GCN, Polaris, Vega and CDNA GPUs, so only open it when requested.
  gpu_info->PCIeBW = NULL;
  if (gpuinfo_amdgpu_pcie_bw_enabled()) {
    int pcieBWFD = openat(sysfsFD, "pcie_bw", O_RDONLY);
    if (pcieBWFD >= 0) {
      gpu_info->PCIeBW = fdopen(pcieBWFD, "r");
      if (!gpu_info->PCIeBW)
        close(pcieBWFD);
    }
  }
  gpu_info->gpuMetricsFD = openat(sysfsFD, "gpu_metrics", O_RDONLY);
  gpu_info->vcnBusyFILE = NULL;
  int vcnBusyFD = openat(sysfsFD, "vcn_busy_percent", O_RDONLY);
  if (vcnBusyFD >= 0) {
    gpu_info->vcnBusyFILE = fdopen(vcnBusyFD, "r");
    if (!gpu_info->vcnBusyFILE)
      close(vcnBusyFD);
  }

  int reservedMemoryFD = openat(sysfsFD, "mem_reserved_info", O_RDONLY | O_CLOEXEC);
  if (reservedMemoryFD >= 0) {
    FILE *reservedMemory = fdopen(reservedMemoryFD, "r");
    if (reservedMemory) {
      amdgpu_read_reserved_memory_regions(reservedMemory, &gpu_info->base.static_info);
      fclose(reservedMemory);
    } else {
      close(reservedMemoryFD);
    }
  }
}

#define VENDOR_AMD 0x1002

static bool gpuinfo_amdgpu_get_device_handles(struct list_head *devices, unsigned *count) {
  if (!libdrm_handle)
    return false;

  last_libdrm_return_status = wrap_drmGetDevices(NULL, 0);
  if (last_libdrm_return_status <= 0)
    return false;

  drmDevicePtr devs[last_libdrm_return_status];
  last_libdrm_return_status = wrap_drmGetDevices(devs, last_libdrm_return_status);
  if (last_libdrm_return_status <= 0)
    return false;

  unsigned int libdrm_count = last_libdrm_return_status;
  gpu_infos = calloc(libdrm_count, sizeof(*gpu_infos));
  if (!gpu_infos) {
    local_error_string = strerror(errno);
    return false;
  }

  for (unsigned int i = 0; i < libdrm_count; i++) {
    if (devs[i]->bustype != DRM_BUS_PCI || devs[i]->deviceinfo.pci->vendor_id != VENDOR_AMD)
      continue;

    int fd = -1;
    bool is_render_node = false;

    // Try render node first
    if (1 << DRM_NODE_RENDER & devs[i]->available_nodes) {
      fd = open(devs[i]->nodes[DRM_NODE_RENDER], O_RDWR);
      is_render_node = fd >= 0;
    }
    if (fd < 0) {
      // Fallback to primary node (control nodes are unused according to the DRM documentation)
      if (1 << DRM_NODE_PRIMARY & devs[i]->available_nodes) {
        fd = open(devs[i]->nodes[DRM_NODE_PRIMARY], O_RDWR);
      }
    }

    if (fd < 0)
      continue;

    drmVersionPtr ver = _drmGetVersion(fd);

    if (!ver) {
      close(fd);
      continue;
    }

    bool is_amdgpu = !strcmp(ver->name, "amdgpu");

    if (!is_amdgpu) {
      _drmFreeVersion(ver);
      close(fd);
      continue;
    }

    authenticate_drm(fd);

    if (!libdrm_amdgpu_handle || !_amdgpu_device_initialize) {
      _drmFreeVersion(ver);
      close(fd);
      continue;
    }

    uint32_t drm_major, drm_minor;
    last_libdrm_return_status =
        _amdgpu_device_initialize(fd, &drm_major, &drm_minor, &gpu_infos[amdgpu_count].amdgpu_device);

    if (!last_libdrm_return_status) {
      gpu_infos[amdgpu_count].drmVersion = ver;
      gpu_infos[amdgpu_count].fd = fd;
      struct stat st;
      // KFD only exposes a render node minor, so only record ours if the render node was
      // the one opened (the primary fallback has a different minor namespace).
      gpu_infos[amdgpu_count].render_minor = is_render_node && fstat(fd, &st) == 0 ? (int)minor(st.st_rdev) : -1;
      gpu_infos[amdgpu_count].base.vendor = &gpu_vendor_amdgpu;

      snprintf(gpu_infos[amdgpu_count].base.pdev, PDEV_LEN - 1, "%04x:%02x:%02x.%d", devs[i]->businfo.pci->domain,
               devs[i]->businfo.pci->bus, devs[i]->businfo.pci->dev, devs[i]->businfo.pci->func);
      initDeviceSysfsPaths(&gpu_infos[amdgpu_count]);
      list_add_tail(&gpu_infos[amdgpu_count].base.list, devices);
      // Register a fdinfo callback for this GPU
      processinfo_register_fdinfo_callback(parse_drm_fdinfo_amd, &gpu_infos[amdgpu_count].base,
                                           devs[i]->nodes[is_render_node ? DRM_NODE_RENDER : DRM_NODE_PRIMARY]);
      amdgpu_count++;
    } else {
      _drmFreeVersion(ver);
      close(fd);
      continue;
    }
  }

  _drmFreeDevices(devs, libdrm_count);
  *count = amdgpu_count;

  return true;
}

static int rewindAndReadPattern(FILE *file, const char *format, ...) {
  if (!file)
    return 0;
  va_list args;
  va_start(args, format);
  rewind(file);
  fflush(file);
  int matches = vfscanf(file, format, args);
  va_end(args);
  return matches;
}

static int readAttributeFromDevice(nvtop_device *dev, const char *sysAttr, const char *format, ...) {
  va_list args;
  va_start(args, format);
  const char *val;
  int ret = nvtop_device_get_sysattr_value(dev, sysAttr, &val);
  if (ret < 0) {
    va_end(args);
    return ret;
  }
  // Read the pattern
  int nread = vsscanf(val, format, args);
  va_end(args);
  return nread;
}

// The kernel bounds the table to a page; v1.8 takes 3872 bytes
#define AMDGPU_GPU_METRICS_MAX_SIZE 4096

#ifndef AMDGPU_READ_METRICS
#define AMDGPU_READ_METRICS pread
#endif

// Reads the gpu_metrics table, returns its size, 0 if it is unavailable
static size_t amdgpuReadGpuMetrics(struct gpu_info_amdgpu *gpu_info,
                                   unsigned char metrics[AMDGPU_GPU_METRICS_MAX_SIZE]) {
  if (gpu_info->gpuMetricsFD < 0)
    return 0;
  ssize_t nread = AMDGPU_READ_METRICS(gpu_info->gpuMetricsFD, metrics, AMDGPU_GPU_METRICS_MAX_SIZE, 0);
  return nread > 0 ? (size_t)nread : 0;
}

// Returns the N of the hwmon tempN_* sensor labelled `label`, or 0 if there is none.
// The kernel currently numbers its sensors temp1 = edge, temp2 = junction, temp3 = mem
// and hides the ones a GPU does not have, so match the label rather than the number.
static unsigned findHwmonTempSensor(nvtop_device *hwmon_device, const char *label) {
  for (unsigned sensor = 1; sensor <= 8; ++sensor) {
    char label_attribute[16];
    const char *value;
    snprintf(label_attribute, sizeof(label_attribute), "temp%u_label", sensor);
    if (nvtop_device_get_sysattr_value(hwmon_device, label_attribute, &value) >= 0 && strcmp(value, label) == 0)
      return sensor;
  }
  return 0;
}

static FILE *openHwmonTempInput(int hwmonFD, unsigned sensor) {
  char attribute[32]; // Room for "temp<UINT_MAX>_input"
  snprintf(attribute, sizeof(attribute), "temp%u_input", sensor);
  int fd = openat(hwmonFD, attribute, O_RDONLY);
  if (fd < 0)
    return NULL;
  FILE *file = fdopen(fd, "r");
  if (!file)
    close(fd);
  return file;
}

// Locate the KFD topology node directory (e.g. /sys/class/kfd/kfd/topology/nodes/1) that
// belongs to the monitored GPU, matching it on the DRM render node minor which the KFD
// topology exposes as "drm_render_minor". The render minor is unique across all DRM devices
// (DRM hands out card and render minors from a single global pool), so this stays correct on
// multi-GPU systems. Returns false if KFD is unavailable or no node matches.
static bool gpuinfo_amdgpu_kfd_node_path(char *node_path, size_t node_path_size, int render_minor) {
  static const char kfd_nodes_path[] = "/sys/class/kfd/kfd/topology/nodes";

  if (render_minor <= 0)
    return false;

  DIR *nodes = opendir(kfd_nodes_path);
  if (!nodes)
    return false;

  bool found = false;
  struct dirent *entry;
  while (!found && (entry = readdir(nodes))) {
    if (entry->d_name[0] == '.')
      continue;

    char properties_path[PATH_MAX];
    snprintf(properties_path, sizeof(properties_path), "%s/%s/properties", kfd_nodes_path, entry->d_name);

    FILE *properties = fopen(properties_path, "r");
    if (!properties)
      continue;

    int node_render_minor = -1;
    char line[256];
    while (fgets(line, sizeof(line), properties)) {
      int value;
      if (sscanf(line, "drm_render_minor %d", &value) == 1) {
        node_render_minor = value;
        break;
      }
    }
    fclose(properties);

    if (node_render_minor == render_minor) {
      snprintf(node_path, node_path_size, "%s/%s", kfd_nodes_path, entry->d_name);
      found = true;
    }
  }

  closedir(nodes);
  return found;
}

// Translate a KFD gfx_target_version (encoded MMMNNRR, e.g. 100300 is gfx10.3.0) into an
// architecture name. The target values are the ones assigned by the kernel in
// drivers/gpu/drm/amd/amdkfd/kfd_device.c. Returns NULL for unknown targets.
static const char *amdgpu_architecture_from_gfx_target(unsigned int gfx_target) {
  unsigned int major = gfx_target / 10000;
  unsigned int minor = (gfx_target / 100) % 100;

  switch (major) {
  case 6:
    return "GCN 1";
  case 7:
    return "GCN 2";
  case 8:
    // gfx80003 is shared by Fiji (GCN 3) and Polaris (GCN 4), the target cannot split them
    return gfx_target == 80003 ? "GCN 3/4" : "GCN 3";
  case 9:
    switch (gfx_target) {
    case 90008: // gfx908 Arcturus (MI100)
      return "CDNA 1";
    case 90010: // gfx90a Aldebaran (MI200)
      return "CDNA 2";
    case 90402: // gfx942 (MI300)
      return "CDNA 3";
    case 90500: // gfx950 (MI350)
      return "CDNA 4";
    default:
      return "GCN 5 (Vega)";
    }
  case 10:
    if (minor == 1)
      return "RDNA";
    if (minor == 3)
      return "RDNA 2";
    return NULL;
  case 11:
    return minor == 5 ? "RDNA 3.5" : "RDNA 3";
  case 12:
    return "RDNA 4";
  default:
    return NULL;
  }
}

// Read gfx_target_version from a KFD topology node and translate it to an architecture name.
// Returns NULL if the node is unreadable, the property is absent, or the target is unknown.
static const char *gpuinfo_amdgpu_kfd_architecture(const char *node_path) {
  char properties_path[PATH_MAX];
  if (snprintf(properties_path, sizeof(properties_path), "%s/properties", node_path) >= (int)sizeof(properties_path))
    return NULL;

  FILE *properties = fopen(properties_path, "r");
  if (!properties)
    return NULL;

  unsigned int gfx_target = 0;
  char line[256];
  while (fgets(line, sizeof(line), properties)) {
    if (sscanf(line, "gfx_target_version %u", &gfx_target) == 1)
      break;
  }
  fclose(properties);

  return amdgpu_architecture_from_gfx_target(gfx_target);
}

static bool readUnsignedFromFile(const char *path, unsigned int *value) {
  FILE *file = fopen(path, "r");
  if (!file)
    return false;

  unsigned int file_value;
  bool success = fscanf(file, "%u", &file_value) == 1;
  fclose(file);

  if (success)
    *value = file_value;
  return success;
}

// Read the KFD gpu_id and compute unit count for a topology node. The per-process
// stats directory is named after the gpu_id (not the topology node directory
// index), and cu_occupancy is a number of compute units, so both are needed to
// convert the KFD value into a percentage.
static bool gpuinfo_amdgpu_kfd_usage_info(const char *node_path, unsigned int *gpu_id, unsigned int *cu_count) {
  char gpu_id_path[PATH_MAX];
  if (snprintf(gpu_id_path, sizeof(gpu_id_path), "%s/gpu_id", node_path) >= (int)sizeof(gpu_id_path) ||
      !readUnsignedFromFile(gpu_id_path, gpu_id))
    return false;

  char properties_path[PATH_MAX];
  if (snprintf(properties_path, sizeof(properties_path), "%s/properties", node_path) >= (int)sizeof(properties_path))
    return false;

  FILE *properties = fopen(properties_path, "r");
  if (!properties)
    return false;

  unsigned int simd_count = 0;
  unsigned int simd_per_cu = 0;
  char line[256];
  while (fgets(line, sizeof(line), properties)) {
    if (sscanf(line, "simd_count %u", &simd_count) == 1)
      continue;
    sscanf(line, "simd_per_cu %u", &simd_per_cu);
  }
  fclose(properties);

  if (simd_count == 0 || simd_per_cu == 0)
    return false;

  *cu_count = simd_count / simd_per_cu;
  return *cu_count > 0;
}

#ifndef AMDGPU_READ_KFD_OCCUPANCY
#define AMDGPU_READ_KFD_OCCUPANCY readUnsignedFromFile
#endif

static bool gpuinfo_amdgpu_kfd_cu_occupancy(unsigned int gpu_id, pid_t pid, unsigned int *cu_occupancy) {
  char path[PATH_MAX];
  snprintf(path, sizeof(path), "/sys/class/kfd/kfd/proc/%d/stats_%u/cu_occupancy", (int)pid, gpu_id);
  return AMDGPU_READ_KFD_OCCUPANCY(path, cu_occupancy);
}

#ifndef AMDGPU_KFD_PATH_EXISTS
#define AMDGPU_KFD_PATH_EXISTS(path) (access(path, F_OK) == 0)
#endif

static bool gpuinfo_amdgpu_kfd_knows_process(unsigned int gpu_id, pid_t pid) {
  char path[PATH_MAX];
  snprintf(path, sizeof(path), "/sys/class/kfd/kfd/proc/%d/stats_%u/cu_occupancy", (int)pid, gpu_id);
  return AMDGPU_KFD_PATH_EXISTS(path);
}

static void gpuinfo_amdgpu_populate_static_info(struct gpu_info *_gpu_info) {
  struct gpu_info_amdgpu *gpu_info = container_of(_gpu_info, struct gpu_info_amdgpu, base);
  struct gpuinfo_static_info *static_info = &gpu_info->base.static_info;
  bool info_query_success = false;
  struct amdgpu_gpu_info info;
  const char *name = NULL;

  static_info->integrated_graphics = false;
  static_info->encode_decode_shared = false;
  RESET_ALL(static_info->valid);

  if (libdrm_amdgpu_handle && _amdgpu_get_marketing_name)
    name = _amdgpu_get_marketing_name(gpu_info->amdgpu_device);

  if (libdrm_amdgpu_handle && _amdgpu_query_gpu_info)
    info_query_success = !_amdgpu_query_gpu_info(gpu_info->amdgpu_device, &info);

  if (info_query_success) {
    gpu_info->have_max_clocks = true;
    gpu_info->max_gpu_clock = info.max_engine_clk / 1000;
    gpu_info->max_mem_clock = info.max_memory_clk / 1000;
  }

  /* check name again.
   * the previous name is from libdrm, which may not be the latest version.
   * it may not contain latest AMD GPU types/names
   *
   * the libdrm is from vendor, Linux and a Linux distribution.
   * It may take long time for a Linux distribution to get latest GPU info.
   * here a GPU IDS is maintained, which allows to support GPU info faster. */
  if (!name) {
    name = amdgpu_parse_marketing_name(&info);
  }

  static_info->device_name[MAX_DEVICE_NAME - 1] = '\0';
  if (name && strlen(name)) {
    strncpy(static_info->device_name, name, MAX_DEVICE_NAME - 1);
    SET_VALID(gpuinfo_device_name_valid, static_info->valid);
  } else if (gpu_info->drmVersion->desc && strlen(gpu_info->drmVersion->desc)) {
    strncpy(static_info->device_name, gpu_info->drmVersion->desc, MAX_DEVICE_NAME - 1);
    SET_VALID(gpuinfo_device_name_valid, static_info->valid);

    if (info_query_success) {
      size_t len = strlen(static_info->device_name);
      assert(len < MAX_DEVICE_NAME);

      char *dst = static_info->device_name + len;
      size_t remaining_len = MAX_DEVICE_NAME - 1 - len;
      switch (info.family_id) {
#ifdef AMDGPU_FAMILY_SI
      case AMDGPU_FAMILY_SI:
        strncpy(dst, " (Hainan / Oland / Verde / Pitcairn / Tahiti)", remaining_len);
        break;
#endif
#ifdef AMDGPU_FAMILY_CI
      case AMDGPU_FAMILY_CI:
        strncpy(dst, " (Bonaire / Hawaii)", remaining_len);
        break;
#endif
#ifdef AMDGPU_FAMILY_KV
      case AMDGPU_FAMILY_KV:
        strncpy(dst, " (Kaveri / Kabini / Mullins)", remaining_len);
        break;
#endif
#ifdef AMDGPU_FAMILY_VI
      case AMDGPU_FAMILY_VI:
        strncpy(dst, " (Iceland / Tonga)", remaining_len);
        break;
#endif
#ifdef AMDGPU_FAMILY_CZ
      case AMDGPU_FAMILY_CZ:
        strncpy(dst, " (Carrizo / Stoney)", remaining_len);
        break;
#endif
#ifdef AMDGPU_FAMILY_AI
      case AMDGPU_FAMILY_AI:
        strncpy(dst, " (Vega10)", remaining_len);
        break;
#endif
#ifdef AMDGPU_FAMILY_RV
      case AMDGPU_FAMILY_RV:
        strncpy(dst, " (Raven)", remaining_len);
        break;
#endif
#ifdef AMDGPU_FAMILY_NV
      case AMDGPU_FAMILY_NV:
        strncpy(dst, " (Navi10)", remaining_len);
        break;
#endif
#ifdef AMDGPU_FAMILY_VGH
      case AMDGPU_FAMILY_VGH:
        strncpy(dst, " (Van Gogh)", remaining_len);
        break;
#endif
#ifdef AMDGPU_FAMILY_YC
      case AMDGPU_FAMILY_YC:
        strncpy(dst, " (Yellow Carp)", remaining_len);
        break;
#endif
      default:
        break;
      }
    }
  }

  // family_id cannot identify the architecture (it maps both RDNA 1 and RDNA 2 discrete
  // GPUs to AMDGPU_FAMILY_NV, for example). Use the ISA target reported by the KFD topology
  // instead, matching this GPU through its DRM render node minor.
  char kfd_node_path[PATH_MAX];
  if (gpuinfo_amdgpu_kfd_node_path(kfd_node_path, sizeof(kfd_node_path), gpu_info->render_minor)) {
    const char *arch_name = gpuinfo_amdgpu_kfd_architecture(kfd_node_path);
    if (arch_name) {
      strncpy(static_info->device_architecture, arch_name, MAX_DEVICE_NAME - 1);
      static_info->device_architecture[MAX_DEVICE_NAME - 1] = '\0';
      SET_VALID(gpuinfo_device_architecture_valid, static_info->valid);
    }

    unsigned int gpu_id, cu_count;
    if (gpuinfo_amdgpu_kfd_usage_info(kfd_node_path, &gpu_id, &cu_count)) {
      gpu_info->kfd_gpu_id = gpu_id;
      gpu_info->kfd_cu_count = cu_count;
    }
  }

  // Retrieve infos from sysfs.

  // 1) Fan
  // If multiple fans are present, use the first one. Some hardware do not wire
  // the sensor for the second fan, or use the same value as the first fan.

  // Critical temperatures of the edge and hotspot sensors, and the emergency (shutdown)
  // temperature of the edge sensor, or of the hotspot one without edge sensor, in
  // millidegrees Celsius
  static_info->mem_temp_sensor = false;
  if (gpu_info->hwmonDevice) {
    char attribute[24];
    unsigned criticalTemp;
    if (gpu_info->edgeTempSensor) {
      snprintf(attribute, sizeof(attribute), "temp%u_crit", gpu_info->edgeTempSensor);
      if (readAttributeFromDevice(gpu_info->hwmonDevice, attribute, "%u", &criticalTemp) == 1)
        SET_GPUINFO_STATIC(static_info, temperature_slowdown_threshold, criticalTemp / 1000);
    }
    if (gpu_info->hotspotTempSensor) {
      snprintf(attribute, sizeof(attribute), "temp%u_crit", gpu_info->hotspotTempSensor);
      if (readAttributeFromDevice(gpu_info->hwmonDevice, attribute, "%u", &criticalTemp) == 1)
        SET_GPUINFO_STATIC(static_info, temperature_hotspot_slowdown_threshold, criticalTemp / 1000);
    }

    unsigned emergencyTemp;
    snprintf(attribute, sizeof(attribute), "temp%u_emergency",
             gpu_info->edgeTempSensor ? gpu_info->edgeTempSensor : gpu_info->hotspotTempSensor);
    if (readAttributeFromDevice(gpu_info->hwmonDevice, attribute, "%u", &emergencyTemp) == 1)
      SET_GPUINFO_STATIC(static_info, temperature_shutdown_threshold, emergencyTemp / 1000);

    // The memory sensor is listed on every SOC15 dGPU but reading it fails when the
    // firmware does not report it, so only a successful read counts as support
    unsigned memTemp;
    static_info->mem_temp_sensor = rewindAndReadPattern(gpu_info->memTempFILE, "%u", &memTemp) == 1;
    if (static_info->mem_temp_sensor) {
      snprintf(attribute, sizeof(attribute), "temp%u_crit", gpu_info->memTempSensor);
      if (readAttributeFromDevice(gpu_info->hwmonDevice, attribute, "%u", &criticalTemp) == 1)
        SET_GPUINFO_STATIC(static_info, temperature_mem_max_threshold, criticalTemp / 1000);
    }
  }

  // An APU has no PCIe link of its own: the one of its internal bridge does not bound its RX and TX, the throughput of
  // its memory, which the interface would plot as a share of the link
  nvtop_pcie_link max_link_characteristics;
  bool is_apu = info_query_success && (info.ids_flags & AMDGPU_IDS_FLAGS_FUSION);
  int ret = is_apu ? -ENOENT : nvtop_device_maximum_pcie_link(gpu_info->amdgpuDevice, &max_link_characteristics);
  if (ret >= 0) {
    SET_GPUINFO_STATIC(static_info, max_pcie_link_width, max_link_characteristics.width);
    unsigned pcieGen = nvtop_pcie_gen_from_link_speed(max_link_characteristics.speed);
    SET_GPUINFO_STATIC(static_info, max_pcie_gen, pcieGen);
  }

  // Mark integrated graphics. APUs are deliberately not flagged as sharing
  // their memory with the host: their memory is the VRAM carve-out, which Linux
  // MemTotal excludes, plus the GTT, and the driver accounts for both itself
  // (see the memory usage in the dynamic info).
  if (info_query_success && (info.ids_flags & AMDGPU_IDS_FLAGS_FUSION)) {
    static_info->integrated_graphics = true;
  }

  // Checking if Encode and Decode are unified:AMDGPU_INFO_HW_IP_INFO
  if (_amdgpu_query_hw_ip_info) {
    struct drm_amdgpu_info_hw_ip vcn_ip_info;
    if (_amdgpu_query_hw_ip_info(gpu_info->amdgpu_device, AMDGPU_HW_IP_VCN_ENC, 0, &vcn_ip_info) == 0) {
      static_info->encode_decode_shared = vcn_ip_info.hw_ip_version_major >= 4;
    }
  }
}

struct amdgpu_memory {
  uint64_t total;
  uint64_t used;
};

static bool amdgpu_read_memory_counter(int directory, const char *attribute, uint64_t *number) {
  char value[32], *end;
  if (!device_sysfs_read_line(directory, attribute, value, sizeof(value)) || value[0] < '0' || value[0] > '9')
    return false;
  errno = 0;
  uintmax_t parsed = strtoumax(value, &end, 10);
  if (errno || *end || parsed > UINT64_MAX)
    return false;
  *number = parsed;
  return true;
}

static bool amdgpu_read_sysfs_memory(const struct gpu_info_amdgpu *gpu_info, struct amdgpu_memory *memory) {
  int directory = gpu_info->sysfs_fd;
  if (!amdgpu_read_memory_counter(directory, "mem_info_vram_total", &memory->total) ||
      !amdgpu_read_memory_counter(directory, "mem_info_vram_used", &memory->used))
    return false;
  if (gpu_info->base.static_info.integrated_graphics) {
    struct amdgpu_memory gtt;
    if (!amdgpu_read_memory_counter(directory, "mem_info_gtt_total", &gtt.total) ||
        !amdgpu_read_memory_counter(directory, "mem_info_gtt_used", &gtt.used) ||
        gtt.total > UINT64_MAX - memory->total || gtt.used > UINT64_MAX - memory->used)
      return false;
    memory->total += gtt.total;
    memory->used += gtt.used;
  }
  return true;
}

static void amdgpu_set_memory(struct gpuinfo_dynamic_info *dynamic_info, const struct amdgpu_memory *memory) {
  uint64_t used = memory->used < memory->total ? memory->used : memory->total;
  SET_GPUINFO_DYNAMIC(dynamic_info, total_memory, memory->total);
  SET_GPUINFO_DYNAMIC(dynamic_info, used_memory, used);
  SET_GPUINFO_DYNAMIC(dynamic_info, free_memory, memory->total - used);
  if (memory->total)
    SET_GPUINFO_DYNAMIC(dynamic_info, mem_util_rate, (unsigned)(100.L * used / memory->total));
  else
    RESET_GPUINFO_DYNAMIC(dynamic_info, mem_util_rate);
}

static void amdgpu_read_drm_memory(struct gpu_info_amdgpu *gpu_info, struct gpuinfo_dynamic_info *dynamic_info) {
  struct drm_amdgpu_memory_info info;
  if (!libdrm_amdgpu_handle || !_amdgpu_query_info ||
      _amdgpu_query_info(gpu_info->amdgpu_device, AMDGPU_INFO_MEMORY, sizeof(info), &info))
    return;
  struct amdgpu_memory memory = {info.vram.total_heap_size, info.vram.heap_usage};
  if (gpu_info->base.static_info.integrated_graphics) {
    memory.total += info.gtt.total_heap_size;
    memory.used += info.gtt.heap_usage;
  }
  amdgpu_set_memory(dynamic_info, &memory);
}

static bool amdgpu_read_sensor(struct gpu_info_amdgpu *gpu_info, unsigned sensor, uint32_t *value) {
  return libdrm_amdgpu_handle && _amdgpu_query_sensor_info &&
         !_amdgpu_query_sensor_info(gpu_info->amdgpu_device, sensor, sizeof(*value), value);
}

static void amdgpu_read_hardware(struct gpu_info_amdgpu *gpu_info, struct gpuinfo_dynamic_info *dynamic_info,
                                 bool have_sysfs_memory) {
  uint32_t out32;
  if (amdgpu_read_sensor(gpu_info, AMDGPU_INFO_SENSOR_GFX_SCLK, &out32))
    SET_GPUINFO_DYNAMIC(dynamic_info, gpu_clock_speed, out32);
  if (amdgpu_read_sensor(gpu_info, AMDGPU_INFO_SENSOR_GFX_MCLK, &out32))
    SET_GPUINFO_DYNAMIC(dynamic_info, mem_clock_speed, out32);
  if (amdgpu_read_sensor(gpu_info, AMDGPU_INFO_SENSOR_GPU_LOAD, &out32))
    SET_GPUINFO_DYNAMIC(dynamic_info, gpu_util_rate, out32);
  if (!have_sysfs_memory)
    amdgpu_read_drm_memory(gpu_info, dynamic_info);
  if (amdgpu_read_sensor(gpu_info, AMDGPU_INFO_SENSOR_GPU_TEMP, &out32) ||
      rewindAndReadPattern(gpu_info->tempSensorFILE, "%u", &out32) == 1)
    SET_GPUINFO_DYNAMIC(dynamic_info, gpu_temp, out32 / 1000);

  // Hotspot temperature, only available through hwmon
  if (rewindAndReadPattern(gpu_info->hotspotTempFILE, "%u", &out32) == 1)
    SET_GPUINFO_DYNAMIC(dynamic_info, gpu_hotspot_temp, out32 / 1000);

  // Device memory temperature, only available through hwmon
  if (gpu_info->base.static_info.mem_temp_sensor && rewindAndReadPattern(gpu_info->memTempFILE, "%u", &out32) == 1)
    SET_GPUINFO_DYNAMIC(dynamic_info, mem_temp, out32 / 1000);

  // Fan speed
  if (gpu_info->fanHwmonFD >= 0 && chooseFanSensor(gpu_info, gpu_info->fanHwmonFD)) {
    close(gpu_info->fanHwmonFD);
    gpu_info->fanHwmonFD = -1;
  }
  unsigned currentFanSpeed;
  int patternsMatched = rewindAndReadPattern(gpu_info->fanSpeedFILE, "%u", &currentFanSpeed);
  if (patternsMatched == 1) {
    // The maximum RPM of the fan table is not always the top speed of the fan
    unsigned fanSpeed = currentFanSpeed * 100 / gpu_info->maxFanValue;
    SET_GPUINFO_DYNAMIC(dynamic_info, fan_speed, fanSpeed > 100 ? 100 : fanSpeed);
    if (gpu_info->fanSpeedIsRPM)
      SET_GPUINFO_DYNAMIC(dynamic_info, fan_rpm, currentFanSpeed);
  }
  unsigned fanRPM;
  if (rewindAndReadPattern(gpu_info->fanRPMFILE, "%u", &fanRPM) == 1)
    SET_GPUINFO_DYNAMIC(dynamic_info, fan_rpm, fanRPM);

  // Device power usage
  if (amdgpu_read_sensor(gpu_info, AMDGPU_INFO_SENSOR_GPU_AVG_POWER, &out32))
    SET_GPUINFO_DYNAMIC(dynamic_info, power_draw, out32 * 1000);

  unsigned char gpu_metrics[AMDGPU_GPU_METRICS_MAX_SIZE];
  size_t gpu_metrics_size = amdgpuReadGpuMetrics(gpu_info, gpu_metrics);

  // The PCI tree of a virtual machine does not contain the link of the card to the host, only emulated ports, but the
  // firmware reports it: it bounds the link as well.
  nvtop_pcie_link curr_link_characteristics, firmware_link;
  bool link_valid =
      gpu_info->amdgpuDevice && nvtop_device_current_pcie_link(gpu_info->amdgpuDevice, &curr_link_characteristics) >= 0;
  if (amdgpu_gpu_metrics_pcie_link(gpu_metrics, gpu_metrics_size, &firmware_link)) {
    if (!link_valid || firmware_link.speed < curr_link_characteristics.speed)
      curr_link_characteristics.speed = firmware_link.speed;
    if (!link_valid || firmware_link.width < curr_link_characteristics.width)
      curr_link_characteristics.width = firmware_link.width;
    link_valid = true;
  }
  if (link_valid) {
    SET_GPUINFO_DYNAMIC(dynamic_info, pcie_link_width, curr_link_characteristics.width);
    unsigned pcieGen = nvtop_pcie_gen_from_link_speed(curr_link_characteristics.speed);
    SET_GPUINFO_DYNAMIC(dynamic_info, pcie_link_gen, pcieGen);
  }

  // The video engine usage of the whole device, which also counts the processes nvtop cannot see, replaces the
  // estimate from the processes. It is only used for the shared encode and decode meter, as the firmware does not tell
  // encoding from decoding: both rates get it, and the meter shows the decoder one. The driver reports it in
  // vcn_busy_percent, converting the value of the firmware: for some APUs since Linux 6.10, and for RDNA 3, RDNA 4 and
  // the other APUs since 6.15. Otherwise, as on MI300, read gpu_metrics, which some tables only fill for the whole
  // video block, RDNA 3 and 4 with their busier engine.
  if (gpu_info->base.static_info.encode_decode_shared) {
    unsigned vcn_busy;
    struct amdgpu_metrics_engine_activity video_activity;
    if (gpu_info->vcnBusyFILE && rewindAndReadPattern(gpu_info->vcnBusyFILE, "%u", &vcn_busy) == 1 && vcn_busy <= 100) {
      SET_GPUINFO_DYNAMIC(dynamic_info, encoder_rate, vcn_busy);
      SET_GPUINFO_DYNAMIC(dynamic_info, decoder_rate, vcn_busy);
    } else if (amdgpu_gpu_metrics_video_activity(gpu_metrics, gpu_metrics_size, &video_activity)) {
      SET_GPUINFO_DYNAMIC(dynamic_info, encoder_rate, video_activity.average);
      SET_GPUINFO_DYNAMIC(dynamic_info, decoder_rate, video_activity.average);
      // The average hides a single saturated engine, as a stream runs on one engine
      if (video_activity.engines > 1) {
        SET_GPUINFO_DYNAMIC(dynamic_info, encoder_busiest_engine_rate, video_activity.busiest);
        SET_GPUINFO_DYNAMIC(dynamic_info, decoder_busiest_engine_rate, video_activity.busiest);
      }
    }
  }

  // The power sensor of an APU measures the whole socket, the CPU included: the firmware of some reports the power of
  // the graphics block alone. A refresh whose table cannot be read keeps the socket power, as a value is better than
  // none. There is no power cap of the graphics block alone: the socket one is only shown with the socket power.
  unsigned gfx_power;
  bool gfx_power_shown = amdgpu_gpu_metrics_gfx_power(gpu_metrics, gpu_metrics_size, &gfx_power);
  if (gfx_power_shown)
    SET_GPUINFO_DYNAMIC(dynamic_info, power_draw, gfx_power);

  // The SoC, fabric and video clocks; those of the second video engine and of the video processing engine say less
  // about how the GPU performs
  static const struct {
    enum amdgpu_metrics_clock clock;
    const char *name;
    bool secondary;
  } extra_clocks[] = {
      {AMDGPU_METRICS_CLOCK_SOC, "SOCCLK", false},  {AMDGPU_METRICS_CLOCK_FABRIC, "FCLK", false},
      {AMDGPU_METRICS_CLOCK_VIDEO0, "VCLK", false}, {AMDGPU_METRICS_CLOCK_DECODE0, "DCLK", false},
      {AMDGPU_METRICS_CLOCK_VIDEO1, "VCLK1", true}, {AMDGPU_METRICS_CLOCK_DECODE1, "DCLK1", true},
      {AMDGPU_METRICS_CLOCK_VPE, "VPECLK", true},
  };
  unsigned clocks[AMDGPU_METRICS_CLOCK_COUNT];
  if (amdgpu_gpu_metrics_clocks(gpu_metrics, gpu_metrics_size, clocks)) {
    for (size_t i = 0; i < sizeof(extra_clocks) / sizeof(*extra_clocks); ++i)
      if (clocks[extra_clocks[i].clock])
        gpuinfo_add_extra_clock(dynamic_info, extra_clocks[i].name, clocks[extra_clocks[i].clock],
                                extra_clocks[i].secondary);
  }

  // PCIe bandwidth
  if (gpu_info->PCIeBW) {
    // According to https://github.com/torvalds/linux/blob/master/drivers/gpu/drm/amd/pm/amdgpu_pm.c, under the pcie_bw
    // section, we should be able to read the number of packets received and sent by the GPU and get the maximum payload
    // size during the last second. This is untested but should work when the file is populated by the driver.
    uint64_t received, transmitted;
    int maxPayloadSize;
    int NreadPatterns =
        rewindAndReadPattern(gpu_info->PCIeBW, "%" SCNu64 " %" SCNu64 " %i", &received, &transmitted, &maxPayloadSize);
    if (NreadPatterns == 3) {
      received *= maxPayloadSize;
      transmitted *= maxPayloadSize;
      // Set in KiB
      received /= 1024;
      transmitted /= 1024;
      SET_GPUINFO_DYNAMIC(dynamic_info, pcie_rx, received);
      SET_GPUINFO_DYNAMIC(dynamic_info, pcie_tx, transmitted);
    }
  } else {
    // Without pcie_bw, as on MI300 since Linux 6.9, the firmware reports a single PCIe bandwidth, in whole GB/s. Light
    // traffic reads 0, but a coarse value is better than none.
    uint64_t firmware_bandwidth;
    unsigned dram_reads, dram_writes;
    if (amdgpu_gpu_metrics_pcie_bandwidth(gpu_metrics, gpu_metrics_size, &firmware_bandwidth)) {
      SET_GPUINFO_DYNAMIC(dynamic_info, pcie_throughput, firmware_bandwidth * 1000000000 / 1024); // In KiB/s
    } else if (gpu_info->base.static_info.integrated_graphics &&
               amdgpu_gpu_metrics_dram_throughput(gpu_metrics, gpu_metrics_size, &dram_reads, &dram_writes)) {
      // An APU has no PCIe link of its own: its memory traffic is the DRAM one, of the whole SoC, in MB/s
      SET_GPUINFO_DYNAMIC(dynamic_info, pcie_rx, dram_reads * 1000000ull / 1024);
      SET_GPUINFO_DYNAMIC(dynamic_info, pcie_tx, dram_writes * 1000000ull / 1024);
    }
  }

  unsigned powerCap = 0;
  bool havePowerCap = false;

  /* First try the current enforced power cap */
  if (gpu_info->powerCap) {
    if (rewindAndReadPattern(gpu_info->powerCap, "%u", &powerCap) == 1 && powerCap > 0) {
      havePowerCap = true;
    }
  }

  /* If unavailable or reported as 0, fall back to the default cap */
  if (!havePowerCap && gpu_info->powerCapDefault) {
    if (rewindAndReadPattern(gpu_info->powerCapDefault, "%u", &powerCap) == 1 && powerCap > 0) {
      havePowerCap = true;
    }
  }

  if (havePowerCap && !gfx_power_shown) {
    SET_GPUINFO_DYNAMIC(dynamic_info, power_draw_max, powerCap / 1000);
  }
}

#ifndef AMDGPU_GET_TIME
#define AMDGPU_GET_TIME nvtop_get_current_time
#endif

// The last hardware sample saw work on the GPU, the encoder or the decoder
static bool amdgpu_sample_busy(const struct gpu_info_amdgpu *gpu_info) {
  const struct gpuinfo_dynamic_info *sample = &gpu_info->hardware_sample;
  return (GPUINFO_DYNAMIC_FIELD_VALID(sample, gpu_util_rate) && sample->gpu_util_rate > 0) ||
         (GPUINFO_DYNAMIC_FIELD_VALID(sample, encoder_rate) && sample->encoder_rate > 0) ||
         (GPUINFO_DYNAMIC_FIELD_VALID(sample, decoder_rate) && sample->decoder_rate > 0);
}

static void gpuinfo_amdgpu_refresh_dynamic_info(struct gpu_info *_gpu_info) {
  struct gpu_info_amdgpu *gpu_info = container_of(_gpu_info, struct gpu_info_amdgpu, base);
  struct gpuinfo_dynamic_info *dynamic_info = &_gpu_info->dynamic_info;
  struct amdgpu_memory memory;
  bool have_sysfs_memory = amdgpu_read_sysfs_memory(gpu_info, &memory);
  nvtop_time now;
  AMDGPU_GET_TIME(&now);
  enum device_pm_state state;
  unsigned hints = gpu_info->in_use || amdgpu_sample_busy(gpu_info) ? device_pm_busy : 0;
  bool sample_due = device_pm_pace(&gpu_info->pacing, gpu_info->sysfs_fd, now, hints, &state) == device_pm_read;

  _gpu_info->runtime_state = gpu_runtime_state_running;
  if (state == device_pm_suspended)
    _gpu_info->runtime_state = gpu_runtime_state_suspended;
  else if (state == device_pm_suspending)
    _gpu_info->runtime_state = gpu_runtime_state_suspending;
  // The amdgpu fdinfo only reports software counters, which do not wake the GPU
  _gpu_info->device_reads_skipped = false;
  _gpu_info->gpu_util_rate_measured = state == device_pm_suspended;
  *dynamic_info = (struct gpuinfo_dynamic_info){0};

  if (state != device_pm_active) {
    // Not work to hold the GPU for once it resumes
    gpu_info->hardware_sample = (struct gpuinfo_dynamic_info){0};
    if (state == device_pm_suspended)
      SET_GPUINFO_DYNAMIC(dynamic_info, gpu_util_rate, 0);
  } else if (sample_due) {
    amdgpu_read_hardware(gpu_info, dynamic_info, have_sysfs_memory);
    // The delay restarts when the reads end, a second later with pcie_bw
    AMDGPU_GET_TIME(&now);
    device_pm_record_access(&gpu_info->pacing, now);
    gpu_info->hardware_sample = *dynamic_info;
  } else {
    // The rates of the last sample are stale: the processes give the current ones
    *dynamic_info = gpu_info->hardware_sample;
    RESET_GPUINFO_DYNAMIC(dynamic_info, gpu_util_rate);
    RESET_GPUINFO_DYNAMIC(dynamic_info, encoder_rate);
    RESET_GPUINFO_DYNAMIC(dynamic_info, encoder_busiest_engine_rate);
    RESET_GPUINFO_DYNAMIC(dynamic_info, decoder_rate);
    RESET_GPUINFO_DYNAMIC(dynamic_info, decoder_busiest_engine_rate);
    RESET_GPUINFO_DYNAMIC(dynamic_info, pcie_rx);
    RESET_GPUINFO_DYNAMIC(dynamic_info, pcie_tx);
    RESET_GPUINFO_DYNAMIC(dynamic_info, pcie_throughput);
  }

  if (have_sysfs_memory)
    amdgpu_set_memory(dynamic_info, &memory);
  if (gpu_info->have_max_clocks) {
    SET_GPUINFO_DYNAMIC(dynamic_info, gpu_clock_speed_max, gpu_info->max_gpu_clock);
    SET_GPUINFO_DYNAMIC(dynamic_info, mem_clock_speed_max, gpu_info->max_mem_clock);
  }
}

static const char drm_amdgpu_pdev_old[] = "pdev";
static const char drm_amdgpu_vram_old[] = "vram mem";
static const char drm_amdgpu_vram[] = "drm-memory-vram";
static const char drm_amdgpu_gtt_old[] = "gtt mem";
static const char drm_amdgpu_gtt[] = "drm-memory-gtt";
static const char drm_amdgpu_gfx_old[] = "gfx";
static const char drm_amdgpu_gfx[] = "drm-engine-gfx";
static const char drm_amdgpu_compute_old[] = "compute";
static const char drm_amdgpu_compute[] = "drm-engine-compute";
static const char drm_amdgpu_dec_old[] = "dec";
static const char drm_amdgpu_dec[] = "drm-engine-dec";
static const char drm_amdgpu_enc_old[] = "enc";
static const char drm_amdgpu_enc[] = "drm-engine-enc";
// The other video engines: JPEG decoder and video processing (scaling, color conversion)
static const char drm_amdgpu_jpeg[] = "drm-engine-jpeg";
static const char drm_amdgpu_vpe[] = "drm-engine-vpe";

static bool parse_drm_fdinfo_amd(struct gpu_info *info, FILE *fdinfo_file, struct gpu_process *process_info) {
  struct gpu_info_amdgpu *gpu_info = container_of(info, struct gpu_info_amdgpu, base);
  struct gpuinfo_static_info *static_info = &gpu_info->base.static_info;
  static char *line = NULL;
  static size_t line_buf_size = 0;
  ssize_t count = 0;

  bool client_id_set = false, video_engine_used = false, other_engine_used = false, legacy_engine_reported = false;
  unsigned cid;
  nvtop_time current_time;
  nvtop_get_current_time(&current_time);
  process_info->type = gpu_process_unknown;

  while ((count = getline(&line, &line_buf_size, fdinfo_file)) != -1) {
    char *key, *val;
    // Get rid of the newline if present
    if (line[count - 1] == '\n') {
      line[--count] = '\0';
    }

    if (!extract_drm_fdinfo_key_value(line, &key, &val))
      continue;

    // see drivers/gpu/drm/amd/amdgpu/amdgpu_fdinfo.c amdgpu_show_fdinfo()
    if (!strcmp(key, drm_amdgpu_pdev_old) || !strcmp(key, drm_pdev)) {
      if (strcmp(val, gpu_info->base.pdev)) {
        return false;
      }
    } else if (!strcmp(key, drm_client_id)) {
      // Client id is a unique identifier. From the DRM documentation "Unique value relating to the open DRM
      // file descriptor used to distinguish duplicated and shared file descriptors. Conceptually the value should map
      // 1:1 to the in kernel representation of struct drm_file instances."
      char *endptr;
      cid = strtoul(val, &endptr, 10);
      if (*endptr)
        continue;
      client_id_set = true;
    } else if (!strcmp(key, drm_amdgpu_vram_old) || !strcmp(key, drm_amdgpu_vram) ||
               !strcmp(key, drm_amdgpu_gtt_old) || !strcmp(key, drm_amdgpu_gtt)) {
      // On integrated GPUs, GTT is the primary GPU memory and the device-level
      // accounting (amdgpu_query_info above) sums it with VRAM, so count both.
      // On discrete GPUs the device-level accounting is VRAM-only: counting GTT
      // here would desync the per-process numerator from the device total,
      // skew gpu_memory_percentage, and can push gpu_memory_usage above
      // total_memory, causing the value to be dropped entirely.
      if ((!strcmp(key, drm_amdgpu_gtt_old) || !strcmp(key, drm_amdgpu_gtt)) && !static_info->integrated_graphics)
        continue;

      unsigned long long mem_bytes;
      if (!extract_drm_fdinfo_size(val, &mem_bytes))
        continue;

      if (GPUINFO_PROCESS_FIELD_VALID(process_info, gpu_memory_usage))
        SET_GPUINFO_PROCESS(process_info, gpu_memory_usage, process_info->gpu_memory_usage + mem_bytes);
      else
        SET_GPUINFO_PROCESS(process_info, gpu_memory_usage, mem_bytes);
    } else {
      bool is_gfx_old = !strncmp(key, drm_amdgpu_gfx_old, sizeof(drm_amdgpu_gfx_old) - 1);
      bool is_compute_old = !strncmp(key, drm_amdgpu_compute_old, sizeof(drm_amdgpu_compute_old) - 1);
      bool is_dec_old = !strncmp(key, drm_amdgpu_dec_old, sizeof(drm_amdgpu_dec_old) - 1);
      bool is_enc_old = !strncmp(key, drm_amdgpu_enc_old, sizeof(drm_amdgpu_enc_old) - 1);

      bool is_gfx_new = !strncmp(key, drm_amdgpu_gfx, sizeof(drm_amdgpu_gfx) - 1);
      bool is_dec_new = !strncmp(key, drm_amdgpu_dec, sizeof(drm_amdgpu_dec) - 1);
      bool is_enc_new = !strncmp(key, drm_amdgpu_enc, sizeof(drm_amdgpu_enc) - 1);
      bool is_compute_new = !strncmp(key, drm_amdgpu_compute, sizeof(drm_amdgpu_compute) - 1);

      if (is_gfx_old || is_compute_old || is_dec_old || is_enc_old) {
        // The old interface exposes a usage percentage with an unknown update interval
        unsigned int usage_percent_int;
        char *key_off, *endptr;
        double usage_percent;

        if (is_gfx_old)
          key_off = key + sizeof(drm_amdgpu_gfx_old) - 1;
        else if (is_compute_old)
          key_off = key + sizeof(drm_amdgpu_compute_old) - 1;
        else if (is_dec_old)
          key_off = key + sizeof(drm_amdgpu_dec_old) - 1;
        else if (is_enc_old)
          key_off = key + sizeof(drm_amdgpu_enc_old) - 1;
        else
          continue;

        // The prefix should be followed by a number and only a number
        if (!*key_off)
          continue;
        strtoul(key_off, &endptr, 10);
        if (*endptr)
          continue;

        usage_percent_int = (unsigned int)(usage_percent = round(strtod(val, &endptr)));
        if (endptr == val || strcmp(endptr, "%"))
          continue;
        legacy_engine_reported = true;

        if (is_gfx_old) {
          process_info->type |= gpu_process_graphical;
          SET_GPUINFO_PROCESS(process_info, gpu_usage, process_info->gpu_usage + usage_percent_int);
        } else if (is_compute_old) {
          process_info->type |= gpu_process_compute;
          SET_GPUINFO_PROCESS(process_info, gpu_usage, process_info->gpu_usage + usage_percent_int);
        } else if (is_dec_old) {
          video_engine_used = true;
          SET_GPUINFO_PROCESS(process_info, decode_usage, process_info->decode_usage + usage_percent_int);
        } else if (is_enc_old) {
          video_engine_used = true;
          SET_GPUINFO_PROCESS(process_info, encode_usage, process_info->encode_usage + usage_percent_int);
        }
      } else if (!strncmp(key, "drm-engine-", sizeof("drm-engine-") - 1)) {
        char *endptr;
        uint64_t time_spent = strtoull(val, &endptr, 10);
        if (endptr == val || strcmp(endptr, " ns"))
          continue;

        if (is_gfx_new) {
          if (time_spent)
            process_info->type |= gpu_process_graphical;
          SET_GPUINFO_PROCESS(process_info, gfx_engine_used, time_spent);
        } else if (is_compute_new) {
          if (time_spent)
            process_info->type |= gpu_process_compute;
          SET_GPUINFO_PROCESS(process_info, compute_engine_used, time_spent);
        } else if (is_enc_new) {
          SET_GPUINFO_PROCESS(process_info, enc_engine_used, time_spent);
        } else if (is_dec_new) {
          SET_GPUINFO_PROCESS(process_info, dec_engine_used, time_spent);
        }
        bool is_video = is_enc_new || is_dec_new || !strncmp(key, drm_amdgpu_jpeg, sizeof(drm_amdgpu_jpeg) - 1) ||
                        !strncmp(key, drm_amdgpu_vpe, sizeof(drm_amdgpu_vpe) - 1);
        if (is_video && time_spent)
          video_engine_used = true;
        else if (!is_gfx_new && !is_compute_new && time_spent)
          other_engine_used = true; // The DMA engines copy for any kind of work
      }
    }
  }

  if (video_engine_used)
    process_info->type |= gpu_process_video;
  // Modern amdgpu omits zero engine counters, so a client without any is idle.
  // The work of the DMA engines is of no known kind. Legacy percentages cannot
  // establish whether the client ever used an engine: their lines, even at
  // 0%, give the work of the client, which is never idle.
  if (process_info->type == gpu_process_unknown && !other_engine_used && !legacy_engine_reported && client_id_set)
    process_info->type = gpu_process_idle;

  // The AMDGPU fdinfo interface in kernels >=5.19 is way nicer; it provides the
  // cumulative GPU engines (e.g., gfx, enc, dec) usage in nanoseconds.
  // Previously, we displayed the usage provided in fdinfo by the kernel/driver
  // which uses an internal update interval. Now, we can compute an accurate
  // busy percentage since the last measurement.
  if (client_id_set) {
    struct amdgpu_process_info_cache *cache_entry;
    struct unique_cache_id ucid = {.client_id = cid, .pid = process_info->pid, .pdev = gpu_info->base.pdev};
    HASH_FIND_CLIENT(gpu_info->last_update_process_cache, &ucid, cache_entry);
    if (cache_entry) {
      uint64_t time_elapsed = nvtop_difftime_u64(cache_entry->last_measurement_tstamp, current_time);
      HASH_DEL(gpu_info->last_update_process_cache, cache_entry);
      if (GPUINFO_PROCESS_FIELD_VALID(process_info, gfx_engine_used) &&
          AMDGPU_CACHE_FIELD_VALID(cache_entry, gfx_engine_used) &&
          // In some rare occasions, the gfx engine usage reported by the driver is lowering (might be a driver bug)
          process_info->gfx_engine_used >= cache_entry->gfx_engine_used) {
        SET_GPUINFO_PROCESS(process_info, gpu_usage,
                            busy_usage_from_time_usage_round(process_info->gfx_engine_used,
                                                             cache_entry->gfx_engine_used, time_elapsed));
      }
      if (GPUINFO_PROCESS_FIELD_VALID(process_info, compute_engine_used) &&
          AMDGPU_CACHE_FIELD_VALID(cache_entry, compute_engine_used) &&
          process_info->compute_engine_used >= cache_entry->compute_engine_used) {
        unsigned gfx_usage = GPUINFO_PROCESS_FIELD_VALID(process_info, gpu_usage) ? process_info->gpu_usage : 0;
        SET_GPUINFO_PROCESS(process_info, gpu_usage,
                            gfx_usage + busy_usage_from_time_usage_round(process_info->compute_engine_used,
                                                                         cache_entry->compute_engine_used,
                                                                         time_elapsed));
      }
      if (GPUINFO_PROCESS_FIELD_VALID(process_info, dec_engine_used) &&
          AMDGPU_CACHE_FIELD_VALID(cache_entry, dec_engine_used) &&
          process_info->dec_engine_used >= cache_entry->dec_engine_used) {
        SET_GPUINFO_PROCESS(process_info, decode_usage,
                            busy_usage_from_time_usage_round(process_info->dec_engine_used,
                                                             cache_entry->dec_engine_used, time_elapsed));
      }
      if (GPUINFO_PROCESS_FIELD_VALID(process_info, enc_engine_used) &&
          AMDGPU_CACHE_FIELD_VALID(cache_entry, enc_engine_used) &&
          process_info->enc_engine_used >= cache_entry->enc_engine_used) {
        SET_GPUINFO_PROCESS(process_info, encode_usage,
                            busy_usage_from_time_usage_round(process_info->enc_engine_used,
                                                             cache_entry->enc_engine_used, time_elapsed));
      }
    } else {
      cache_entry = calloc(1, sizeof(*cache_entry));
      if (!cache_entry)
        goto parse_fdinfo_exit;
      cache_entry->client_id.client_id = cid;
      cache_entry->client_id.pid = process_info->pid;
      cache_entry->client_id.pdev = gpu_info->base.pdev;
    }

    // The UI only shows the decode usage when `encode_decode_shared` is true
    // but amdgpu should only use the encode usage field when it is shared.
    // Lets add both together for good measure.
    if (static_info->encode_decode_shared)
      SET_GPUINFO_PROCESS(process_info, decode_usage, process_info->decode_usage + process_info->encode_usage);

    // Check if we already processed this client_id in the current update cycle.
    // This can happen when a process has multiple file descriptors referencing
    // the same DRM client (e.g., via DRM master operations).
    struct amdgpu_process_info_cache *cache_entry_check;
    HASH_FIND_CLIENT(gpu_info->current_update_process_cache, &cache_entry->client_id, cache_entry_check);
    if (cache_entry_check) {
      // Already processed this client_id, free the entry if we allocated it
      if (cache_entry != cache_entry_check)
        free(cache_entry);
      goto parse_fdinfo_exit;
    }

    // Store this measurement data
    RESET_ALL(cache_entry->valid);
    if (GPUINFO_PROCESS_FIELD_VALID(process_info, gfx_engine_used))
      SET_AMDGPU_CACHE(cache_entry, gfx_engine_used, process_info->gfx_engine_used);
    if (GPUINFO_PROCESS_FIELD_VALID(process_info, compute_engine_used))
      SET_AMDGPU_CACHE(cache_entry, compute_engine_used, process_info->compute_engine_used);
    if (GPUINFO_PROCESS_FIELD_VALID(process_info, dec_engine_used))
      SET_AMDGPU_CACHE(cache_entry, dec_engine_used, process_info->dec_engine_used);
    if (GPUINFO_PROCESS_FIELD_VALID(process_info, enc_engine_used))
      SET_AMDGPU_CACHE(cache_entry, enc_engine_used, process_info->enc_engine_used);

    cache_entry->last_measurement_tstamp = current_time;
    HASH_ADD_CLIENT(gpu_info->current_update_process_cache, cache_entry);
  }

parse_fdinfo_exit:
  return true;
}

static void swap_process_cache_for_next_update(struct gpu_info_amdgpu *gpu_info) {
  clear_amdgpu_process_cache(&gpu_info->last_update_process_cache);
  gpu_info->last_update_process_cache = gpu_info->current_update_process_cache;
  gpu_info->current_update_process_cache = NULL;
}

// KFD work is absent from the DRM engine counters. A process known to KFD is
// compute, and also does the graphics or video work of its DRM clients.
static enum gpu_process_type kfd_process_type(enum gpu_process_type drm_type) {
  unsigned drm_work = gpu_process_type_work(drm_type) & (gpu_process_graphical | gpu_process_video);
  return (enum gpu_process_type)(gpu_process_compute | drm_work);
}

static void gpuinfo_amdgpu_start_pacing(struct gpu_info *_gpu_info, nvtop_time start) {
  struct gpu_info_amdgpu *gpu_info = container_of(_gpu_info, struct gpu_info_amdgpu, base);
  device_pm_start_hold(&gpu_info->pacing, start);
}

static void gpuinfo_amdgpu_get_running_processes(struct gpu_info *_gpu_info) {
  // For AMDGPU, we register a fdinfo callback that will fill the gpu_process datastructure of the gpu_info structure
  // for us. This avoids going through /proc multiple times per update for multiple GPUs.
  struct gpu_info_amdgpu *gpu_info = container_of(_gpu_info, struct gpu_info_amdgpu, base);
  swap_process_cache_for_next_update(gpu_info);

  // DRM contexts (OpenGL, Vulkan, OpenCL) are already accounted for by the
  // fdinfo engine counters above. KFD (HSA/ROCm) queues are the AMD compute
  // queues and are not tracked by the amdgpu context manager, so their work
  // never shows up there; use the per-process KFD compute unit occupancy to
  // account for it. A process with KFD queues keeps the GPU from runtime
  // suspending, and without queues the occupancy is 0 without a hardware read:
  // reading it does not keep an idle GPU awake. While the GPU is not active,
  // only look for the processes known to KFD, without reading the occupancy.
  if (gpu_info->kfd_gpu_id && gpu_info->kfd_cu_count && _gpu_info->processes_count) {
    bool active = device_pm_read_state(gpu_info->sysfs_fd) == device_pm_active;
    for (unsigned i = 0; i < _gpu_info->processes_count; ++i) {
      struct gpu_process *process = &_gpu_info->processes[i];
      unsigned int cu_occupancy;

      if (!active) {
        if (gpuinfo_amdgpu_kfd_knows_process(gpu_info->kfd_gpu_id, process->pid))
          process->type = kfd_process_type(process->type);
        continue;
      }
      if (!gpuinfo_amdgpu_kfd_cu_occupancy(gpu_info->kfd_gpu_id, process->pid, &cu_occupancy))
        continue;

      bool had_drm_usage = GPUINFO_PROCESS_FIELD_VALID(process, gpu_usage);

      unsigned int usage = (cu_occupancy * 100 + gpu_info->kfd_cu_count / 2) / gpu_info->kfd_cu_count;
      if (usage > 100)
        usage = 100;

      unsigned int drm_usage = had_drm_usage ? process->gpu_usage : 0;
      unsigned int total_usage = drm_usage + usage;
      SET_GPUINFO_PROCESS(process, gpu_usage, total_usage > 100 ? 100 : total_usage);

      process->type = kfd_process_type(process->type);
    }
  }

  // Work submitted by the processes keeps the GPU awake: the next refresh reads its sensors
  gpu_info->in_use = false;
  for (unsigned i = 0; !gpu_info->in_use && i < _gpu_info->processes_count; ++i) {
    const struct gpu_process *process = &_gpu_info->processes[i];
    gpu_info->in_use = (GPUINFO_PROCESS_FIELD_VALID(process, gpu_usage) && process->gpu_usage) ||
                       (GPUINFO_PROCESS_FIELD_VALID(process, encode_usage) && process->encode_usage) ||
                       (GPUINFO_PROCESS_FIELD_VALID(process, decode_usage) && process->decode_usage);
  }
}
