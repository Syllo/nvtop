/*
 *
 * Copyright (C) 2023 Adrian Larumbe <adrian.larumbe@collabora.com>
 *
 * This file is part of Nvtop and adapted from the msm implementation.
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

#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <sys/stat.h>
#ifdef __linux__
// for major() and minor() on linux (available through sys/types.h on BSD)
#include <sys/sysmacros.h>
#endif
#include <sys/types.h>
#include <unistd.h>
#include <xf86drm.h>

#include "nvtop/device_discovery.h"
#include "nvtop/extract_gpuinfo_common.h"
#include "nvtop/extract_processinfo_fdinfo.h"
#include "nvtop/time.h"

#include "panfrost_drm.h"
#include "panfrost_utils.h"
#include "mali_common.h"

static bool gpuinfo_panfrost_init(void);
static void gpuinfo_panfrost_shutdown(void);
static const char *gpuinfo_panfrost_last_error_string(void);
static bool gpuinfo_panfrost_get_device_handles(struct list_head *devices, unsigned *count);
static void gpuinfo_panfrost_populate_static_info(struct gpu_info *_gpu_info);
static void gpuinfo_panfrost_refresh_dynamic_info(struct gpu_info *_gpu_info);
static void gpuinfo_panfrost_get_running_processes(struct gpu_info *_gpu_info);

static struct gpu_vendor gpu_vendor_panfrost = {
    .init = gpuinfo_panfrost_init,
    .shutdown = gpuinfo_panfrost_shutdown,
    .last_error_string = gpuinfo_panfrost_last_error_string,
    .get_device_handles = gpuinfo_panfrost_get_device_handles,
    .populate_static_info = gpuinfo_panfrost_populate_static_info,
    .refresh_dynamic_info = gpuinfo_panfrost_refresh_dynamic_info,
    .refresh_running_processes = gpuinfo_panfrost_get_running_processes,
    .refresh_utilisation_rate = gpuinfo_refresh_utilisation_rate,
    .name = "panfrost",
};

static struct drmFuncTable drmFuncs;
static struct mali_gpu_state mali_state;

__attribute__((constructor)) static void init_extract_gpuinfo_panfrost(void) { register_gpu_vendor(&gpu_vendor_panfrost); }

bool gpuinfo_panfrost_init(void) {
  return mali_init_drm_funcs(&drmFuncs, &mali_state);
}

static bool panfrost_write_profiling(int fd, char value) {
  ssize_t size;
  do {
    size = pwrite(fd, &value, 1, 0);
  } while (size < 0 && errno == EINTR);
  if (size == 1)
    return true;
  if (size >= 0)
    errno = EIO;
  return false;
}

void gpuinfo_panfrost_shutdown(void) {
  for (unsigned i = 0; i < mali_state.mali_gpu_count; ++i) {
    struct panfrost_driver_data *profile = &mali_state.gpu_infos[i].model.panfrost;
    if (!profile->sysfs_filename)
      continue;

    int fd = open(profile->sysfs_filename, O_WRONLY | O_CLOEXEC);
    if (fd < 0) {
      fprintf(stderr, "Panfrost: could not restore %s: %s\n", profile->sysfs_filename, strerror(errno));
    } else {
      if (!panfrost_write_profiling(fd, profile->original_profiling_state))
        fprintf(stderr, "Panfrost: could not restore %s: %s\n", profile->sysfs_filename, strerror(errno));
      close(fd);
    }
    free(profile->sysfs_filename);
    profile->sysfs_filename = NULL;
  }
  mali_shutdown_common(&mali_state, &drmFuncs);
}

static const char *gpuinfo_panfrost_last_error_string(void) {
  static char driver_msg[MAX_ERR_STRING_LEN] = {0};

  return mali_common_last_error_string(&mali_state,
                                       gpu_vendor_panfrost.name,
                                       driver_msg);
}

static void panfrost_check_fdinfo_keys (bool *is_engine, bool *is_cycles,
                                        bool *is_maxfreq, bool *is_curfreq,
                                        bool *is_resident, char *key)
{
  static const char drm_panfrost_engine_vtx[] = "drm-engine-vertex-tiler";
  static const char drm_panfrost_engine_frg[] = "drm-engine-fragment";
  static const char drm_panfrost_cycles_vtx[] = "drm-cycles-vertex-tiler";
  static const char drm_panfrost_cycles_frg[] = "drm-cycles-fragment";
  static const char drm_panfrost_maxfreq_vtx[] = "drm-maxfreq-vertex-tiler";
  static const char drm_panfrost_maxfreq_frg[] = "drm-maxfreq-fragment";
  static const char drm_panfrost_curfreq_vtx[] = "drm-curfreq-vertex-tiler";
  static const char drm_panfrost_curfreq_frg[] = "drm-curfreq-fragment";
  static const char drm_panfrost_resident_mem[] = "drm-resident-memory";

  *is_engine = !strcmp(key, drm_panfrost_engine_vtx) || !strcmp(key, drm_panfrost_engine_frg);
  *is_cycles = !strcmp(key, drm_panfrost_cycles_vtx) || !strcmp(key, drm_panfrost_cycles_frg);
  *is_maxfreq = !strcmp(key, drm_panfrost_maxfreq_vtx) || !strcmp(key, drm_panfrost_maxfreq_frg);
  *is_curfreq = !strcmp(key, drm_panfrost_curfreq_vtx) || !strcmp(key, drm_panfrost_curfreq_frg);
  *is_resident = !strcmp(key, drm_panfrost_resident_mem);
}

static bool parse_drm_fdinfo_panfrost(struct gpu_info *info, FILE *fdinfo_file, struct gpu_process *process_info) {

  struct gpu_info_mali *gpu_info = container_of(info, struct gpu_info_mali, base);
  struct gpuinfo_dynamic_info *dynamic_info = &gpu_info->base.dynamic_info;
  struct fdinfo_data res = {0};

  nvtop_time current_time;
  nvtop_get_current_time(&current_time);

  if (!mali_common_parse_drm_fdinfo(info, fdinfo_file, process_info, dynamic_info,
                                    panfrost_check_fdinfo_keys, &res))
    return false;

  mali_common_parse_fdinfo_handle_cache(gpu_info, process_info, current_time, res.total_cycles,
					res.cid, res.engine_count >= 1 ? true : false);

  return true;
}

static bool panfrost_read_profiling(int fd, char *value) {
  char buf[3];
  ssize_t size;
  do {
    size = pread(fd, buf, sizeof(buf), 0);
  } while (size < 0 && errno == EINTR);
  if (size == 2 && (buf[0] == '0' || buf[0] == '1') && buf[1] == '\n') {
    *value = buf[0];
    return true;
  }
  if (size >= 0)
    errno = EINVAL;
  return false;
}

static bool panfrost_enable_profiling(struct gpu_info_mali *gpu_info) {
  // Profiling is optional: failures must not remove the GPU from discovery.
  // A second nvtop started while this one runs finds profiling enabled and leaves it alone, so profiling stops for
  // both when the first instance exits and restores the original state.
  struct panfrost_driver_data *profile = &gpu_info->model.panfrost;

  struct stat statbuf;
  if (fstat(gpu_info->fd, &statbuf) < 0) {
    perror("Panfrost: could not locate GPU profiling");
    return true;
  }

  char path[PATH_MAX];
  snprintf(path, sizeof(path), "/sys/dev/char/%u:%u/device/profiling", major(statbuf.st_rdev), minor(statbuf.st_rdev));
  int fd = open(path, O_RDWR | O_CLOEXEC);
  int write_errno = errno;
  bool writable = fd >= 0;
  if (!writable && (write_errno == EACCES || write_errno == EPERM || write_errno == EROFS))
    fd = open(path, O_RDONLY | O_CLOEXEC);
  if (fd < 0) {
    // Kernels without the profiling attribute have nothing to configure.
    if (errno != ENOENT)
      fprintf(stderr, "Panfrost: could not read %s: %s\n", path, strerror(errno));
    return true;
  }

  char value;
  if (!panfrost_read_profiling(fd, &value)) {
    int saved_errno = errno;
    close(fd);
    fprintf(stderr, "Panfrost: could not read %s: %s\n", path, strerror(saved_errno));
    return true;
  }
  if (value == '1') {
    gpu_info->profiling_enabled = true;
    close(fd);
    return true;
  }
  if (!writable) {
    close(fd);
    fprintf(stderr, "Panfrost: could not enable profiling at %s: %s\n", path, strerror(write_errno));
    return true;
  }
  char *filename = strdup(path);
  if (!filename) {
    fprintf(stderr, "Panfrost: could not save profiling state: %s\n", strerror(errno));
    close(fd);
    return true;
  }
  if (!panfrost_write_profiling(fd, '1')) {
    fprintf(stderr, "Panfrost: could not enable profiling at %s: %s\n", path, strerror(errno));
    free(filename);
    close(fd);
    return true;
  }
  close(fd);

  gpu_info->profiling_enabled = true;
  profile->original_profiling_state = value;
  profile->sysfs_filename = filename;
  return true;
}

static bool gpuinfo_panfrost_get_device_handles(struct list_head *devices, unsigned *count) {
        return mali_common_get_device_handles(&mali_state, &drmFuncs, &gpu_vendor_panfrost,
                                              parse_drm_fdinfo_panfrost, devices, count,
                                              panfrost_enable_profiling, MALI_PANFROST);
}

static int gpuinfo_panfrost_query_param(int gpu, uint32_t param, uint64_t *value) {

  struct drm_panfrost_get_param req = {
    .param = param,
  };

  int ret = drmFuncs.drmCommandWriteRead(gpu, DRM_PANFROST_GET_PARAM, &req, sizeof(req));

  if (ret)
    return ret;

  *value = req.value;

  return 0;
}

void gpuinfo_panfrost_populate_static_info(struct gpu_info *_gpu_info) {
  struct gpu_info_mali *gpu_info = container_of(_gpu_info, struct gpu_info_mali, base);
  struct gpuinfo_static_info *static_info = &gpu_info->base.static_info;

  static_info->integrated_graphics = true;
  static_info->encode_decode_shared = true;
  static_info->memory_shared_with_host = true;
  RESET_ALL(static_info->valid);

  uint64_t gpuid;
  if (gpuinfo_panfrost_query_param(gpu_info->fd, DRM_PANFROST_PARAM_GPU_PROD_ID, &gpuid) == 0) {
    const char* name = panfrost_parse_marketing_name(gpuid);
    if (name) {
      strncpy(static_info->device_name, name, sizeof(static_info->device_name));
    }
    else {
      snprintf(static_info->device_name, sizeof(static_info->device_name), "Unknown Mali %lx", gpuid);
    }
    SET_VALID(gpuinfo_device_name_valid, static_info->valid);
  }

  uint64_t shader;
  if (gpuinfo_panfrost_query_param(gpu_info->fd, DRM_PANFROST_PARAM_SHADER_PRESENT, &shader) == 0)
    SET_GPUINFO_STATIC(static_info, n_shared_cores, util_last_bit(shader));

  // L2_FEATURES holds log2 values: of the line size in bits 7:0, the
  // associativity in 15:8, the cache size in bytes in 23:16 and the bus width
  // in 31:24 (decoded like ARM's kbase driver)
  uint64_t l2_cache_features;
  if (gpuinfo_panfrost_query_param(gpu_info->fd, DRM_PANFROST_PARAM_L2_FEATURES, &l2_cache_features) == 0) {
    unsigned log2_cache_size = (l2_cache_features >> 16) & 0xFF;
    if (log2_cache_size < sizeof(unsigned) * CHAR_BIT)
      SET_GPUINFO_STATIC(static_info, l2cache_size, 1u << log2_cache_size);
  }

  if (GPUINFO_STATIC_FIELD_VALID(static_info, n_shared_cores)) {
    uint64_t core_features, thread_features;
    if (gpuinfo_panfrost_query_param(gpu_info->fd, DRM_PANFROST_PARAM_CORE_FEATURES, &core_features) != 0)
      return;
    if (gpuinfo_panfrost_query_param(gpu_info->fd, DRM_PANFROST_PARAM_THREAD_FEATURES, &thread_features) != 0)
      return;

    SET_GPUINFO_STATIC(static_info, n_exec_engines,
		       get_number_engines(gpuid, static_info->n_shared_cores,
					  core_features, thread_features));
  }
}

void gpuinfo_panfrost_refresh_dynamic_info(struct gpu_info *_gpu_info) {
  struct gpu_info_mali *gpu_info = container_of(_gpu_info, struct gpu_info_mali, base);
  struct gpuinfo_dynamic_info *dynamic_info = &gpu_info->base.dynamic_info;

  if (gpu_info->version != MALI_PANFROST) {
    fprintf(stderr, "Wrong device version: %u\n", gpu_info->version);
    abort();
  }

  RESET_ALL(dynamic_info->valid);
  gpuinfo_refresh_system_memory(dynamic_info);
}

void gpuinfo_panfrost_get_running_processes(struct gpu_info *_gpu_info) {
  mali_common_get_running_processes(_gpu_info, MALI_PANFROST);
}
