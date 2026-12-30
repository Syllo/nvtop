/*
 *
 * Copyright (C) 2022 Maxime Schmitt <maxime.schmitt91@gmail.com>
 *
 * This file is part of Nvtop and adapted from igt-gpu-tools from Intel Corporation.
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

#include "nvtop/device_discovery.h"
#include "nvtop/extract_gpuinfo_common.h"
#include "nvtop/extract_processinfo_fdinfo.h"
#include "nvtop/time.h"

#include "extract_gpuinfo_intel.h"

#include <assert.h>
#include <errno.h>
#include <fcntl.h>
#include <libdrm/drm.h>
#include <libdrm/xe_drm.h>
#include <libgen.h>
#include <limits.h>
#include <linux/perf_event.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <unistd.h>
#include <uthash.h>

// Tests replace this indirection instead of the libc symbol: with fortify
// enabled, mocking readlink itself does not intercept its inline wrapper.
#ifdef nvtop_readlink
ssize_t nvtop_readlink(const char *path, char *buf, size_t size);
#else
#define nvtop_readlink readlink
#endif

#define ARRAY_SIZE(x) (sizeof(x) / sizeof((x)[0]))

// Copied from https://gitlab.freedesktop.org/mesa/mesa/-/blob/main/src/intel/common/intel_gem.h
static inline int intel_ioctl(int fd, unsigned long request, void *arg) {
  int ret;

  do {
    ret = ioctl(fd, request, arg);
  } while (ret == -1 && (errno == EINTR || errno == EAGAIN));
  return ret;
}
// End Copy

// Copied from https://gitlab.freedesktop.org/mesa/mesa/-/blob/main/src/intel/common/xe/intel_device_query.c
static void *xe_device_query_alloc_fetch(int fd, uint32_t query_id, uint32_t *len) {
  struct drm_xe_device_query query = {
      .query = query_id,
  };
  if (intel_ioctl(fd, DRM_IOCTL_XE_DEVICE_QUERY, &query))
    return NULL;

  void *data = calloc(1, query.size);
  if (!data)
    return NULL;

  query.data = (uintptr_t)data;
  if (intel_ioctl(fd, DRM_IOCTL_XE_DEVICE_QUERY, &query)) {
    free(data);
    return NULL;
  }

  if (len)
    *len = query.size;
  return data;
}
// End Copy

int gpuinfo_intel_xe_has_device_memory(struct gpu_info_intel *gpu_info) {
  uint32_t length = 0;
  struct drm_xe_query_mem_regions *regions =
      xe_device_query_alloc_fetch(gpu_info->card_fd, DRM_XE_DEVICE_QUERY_MEM_REGIONS, &length);
  if (!regions)
    return -1;
  // Every device has a system memory region; the driver reports none at all
  // when its queries are restricted (admin-only mode), leaving it unknown.
  int has_device_memory = -1;
  unsigned vram_regions = 0;
  for (unsigned i = 0; i < regions->num_mem_regions; i++) {
    if (regions->mem_regions[i].mem_class == DRM_XE_MEM_REGION_CLASS_VRAM) {
      has_device_memory = 1;
      vram_regions++;
    } else if (regions->mem_regions[i].mem_class == DRM_XE_MEM_REGION_CLASS_SYSMEM && has_device_memory < 0) {
      has_device_memory = 0;
    }
  }
  gpu_info->xe_vram_region_count = vram_regions;
  free(regions);
  return has_device_memory;
}

// ---- SR-IOV: per-function utilisation from the PF's xe PMU ----------------
// DRM clients on a VF do not export drm-cycles in fdinfo (the VF cannot read
// the timestamp register), so the utilisation of SR-IOV functions is read from
// the per-function engine counters of the PF's PMU instead.
// xe_pmu.c packs the event as: event[0:11] engine_instance[12:19]
// engine_class[20:27] function[44:59] gt[60:63]. Function 0 is the PF and
// function N is VF N; with VFs enabled, function 0 only counts the PF's own
// work, so the functions do not overlap. The total-ticks counter grows with
// wall time scaled by the function's scheduling share
// (xe_guc_engine_activity.c), so active/total is the load on the function's
// own share. Utilisation is instead active ticks over wall-clock ticks: the
// active ticks count at the GT reference clock, so each function reports its
// share of the whole GPU, and the PF device every function combined.
//
// The engine percentages are combined like gputop (igt-gpu-tools) does for
// fdinfo: the load of an engine class is the busy time of its engines divided
// by the number of engines of the class. The GPU load is the busier of the
// render and compute classes: they can be busy at the same time, so their sum
// would count that time twice. The fdinfo path takes the same per-class load
// for each process, but the device load then adds up the processes. The shared
// ENC/DEC meter shows the video decode (VCS) class.
//
// Each open engine counter holds GT forcewake (xe_pmu.c), so the PF's GTs do
// not enter RC6 while a PF with VFs is monitored. The counters are closed
// when the PF stops being monitored.
#define XE_PMU_EVENT_ACTIVE 0x02

// Reads an SR-IOV count of a PF: sriov_numvfs (VFs enabled) or sriov_totalvfs
// (VFs supported). Returns false if it cannot be read (the device is no PF, or
// e.g. no file descriptor is left).
static bool xe_sriov_read_count(const char *pdev, const char *attribute, unsigned *count) {
  char path[256];
  snprintf(path, sizeof(path), "/sys/bus/pci/devices/%s/%s", pdev, attribute);
  FILE *f = fopen(path, "r");
  if (!f)
    return false;
  bool ok = fscanf(f, "%u", count) == 1;
  fclose(f);
  return ok;
}

// The VRAM the PF set aside for VF n (its LMEM quota), which newer kernels
// expose in the SR-IOV admin tree of the PF, for the VFs passed to a VM too
static bool xe_sriov_read_vram_quota(const char *pf_pdev, unsigned vf, unsigned long long *quota) {
  char path[256];
  snprintf(path, sizeof(path), "/sys/bus/pci/devices/%s/sriov_admin/vf%u/profile/vram_quota", pf_pdev, vf);
  FILE *f = fopen(path, "r");
  if (!f)
    return false;
  bool ok = fscanf(f, "%llu", quota) == 1 && *quota > 0;
  fclose(f);
  return ok;
}

// The last component of the target of a sysfs link of a PCI device (e.g. the
// PCI address of virtfn0, or the name of the bound driver)
static bool xe_sriov_read_link(const char *pdev, const char *link, char *name, size_t size) {
  char path[256], target[256];
  snprintf(path, sizeof(path), "/sys/bus/pci/devices/%s/%s", pdev, link);
  ssize_t n = nvtop_readlink(path, target, sizeof(target) - 1);
  if (n < 0)
    return false;
  target[n] = '\0';
  snprintf(name, size, "%s", basename(target));
  return true;
}

void gpuinfo_intel_xe_detect_sriov(struct gpu_info_intel *intel_info) {
  struct gpu_info *gpu_info = &intel_info->base;
  char pf_pdev[PDEV_LEN];
  if (xe_sriov_read_link(gpu_info->pdev, "physfn", pf_pdev, sizeof(pf_pdev))) {
    // A VF: find its index among the virtfnN links of its PF (VF N is virtfnN-1)
    for (unsigned i = 0; i < 256; i++) {
      char vf_pdev[PDEV_LEN];
      char link[24];
      snprintf(link, sizeof(link), "virtfn%u", i);
      if (!xe_sriov_read_link(pf_pdev, link, vf_pdev, sizeof(vf_pdev)))
        break;
      if (!strcmp(vf_pdev, gpu_info->pdev)) {
        intel_info->sriov_vf_index = i + 1;
        snprintf(intel_info->sriov_pf_pdev, sizeof(intel_info->sriov_pf_pdev), "%s", pf_pdev);
        return;
      }
    }
    return;
  }
  // Not a VF: a PF if it has VFs enabled. One that supports VFs is still
  // watched, as nvtop exits if VFs are enabled later.
  // A count that cannot be read leaves the device unwatched: comparing later
  // reads against an unknown count would see a change that never happened.
  unsigned totalvfs;
  intel_info->sriov_capable = xe_sriov_read_count(gpu_info->pdev, "sriov_totalvfs", &totalvfs) && totalvfs > 0 &&
                              xe_sriov_read_count(gpu_info->pdev, "sriov_numvfs", &intel_info->sriov_numvfs);
  if (!intel_info->sriov_capable)
    intel_info->sriov_numvfs = 0;
  if (!intel_info->sriov_numvfs)
    return;
  unsigned num_functions = intel_info->sriov_numvfs + 1;
  gpu_info->sriov_functions = calloc(num_functions, sizeof(*gpu_info->sriov_functions));
  intel_info->sriov_host_vfs = calloc(intel_info->sriov_numvfs, sizeof(*intel_info->sriov_host_vfs));
  if (!gpu_info->sriov_functions || !intel_info->sriov_host_vfs) {
    perror("Cannot allocate memory: ");
    exit(EXIT_FAILURE);
  }
  gpu_info->sriov_function_count = num_functions;
  snprintf(gpu_info->sriov_functions[0].pdev, sizeof(gpu_info->sriov_functions[0].pdev), "%s", gpu_info->pdev);
  snprintf(gpu_info->sriov_functions[0].driver, sizeof(gpu_info->sriov_functions[0].driver), "xe");
  // A VF whose link cannot be read keeps an empty address
  for (unsigned fn = 1; fn < num_functions; fn++) {
    char link[24];
    snprintf(link, sizeof(link), "virtfn%u", fn - 1);
    xe_sriov_read_link(gpu_info->pdev, link, gpu_info->sriov_functions[fn].pdev,
                       sizeof(gpu_info->sriov_functions[fn].pdev));
  }
}

void gpuinfo_intel_xe_free_sriov(struct gpu_info_intel *gpu_info) {
  free(gpu_info->base.sriov_functions);
  gpu_info->base.sriov_functions = NULL;
  gpu_info->base.sriov_function_count = 0;
  free(gpu_info->sriov_host_vfs);
  gpu_info->sriov_host_vfs = NULL;
}

// Discovers the engines through the DRM engine query rather than assuming a
// topology, then opens the active-ticks counter of each engine for every
// function on the PF's PMU.
static void xe_fn_pmu_init(struct gpu_info_intel *gpu_info) {
  gpu_info->xe_fn_pmu.state = XE_FN_PMU_UNAVAILABLE;
  if (!gpu_info->card_fd)
    return;
  unsigned num_functions = gpu_info->base.sriov_function_count;

  char pmu_name[64];
  uint32_t type;
  gpuinfo_intel_pmu_name(true, gpu_info->base.pdev, pmu_name, sizeof(pmu_name));
  if (!gpuinfo_intel_pmu_type(pmu_name, &type))
    return;
  // Kernels before 6.16 have no function field and ignore its bits: every
  // function would then read the activity of the whole device
  char format_path[160];
  snprintf(format_path, sizeof(format_path), "/sys/bus/event_source/devices/%s/format/function", pmu_name);
  if (access(format_path, F_OK) != 0)
    return;

  uint32_t length = 0;
  struct drm_xe_query_engines *engines =
      xe_device_query_alloc_fetch(gpu_info->card_fd, DRM_XE_DEVICE_QUERY_ENGINES, &length);
  if (!engines)
    return;
  gpu_info->xe_fn_pmu.class_complete = calloc(num_functions, sizeof(*gpu_info->xe_fn_pmu.class_complete));
  if (!gpu_info->xe_fn_pmu.class_complete) {
    free(engines);
    return;
  }
  gpu_info->xe_fn_pmu.num_functions = num_functions;

  // Per-GT timestamp frequency, to turn wall time into ticks
  uint32_t ref_clock[8] = {0};
  uint32_t gt_length = 0;
  struct drm_xe_query_gt_list *gts =
      xe_device_query_alloc_fetch(gpu_info->card_fd, DRM_XE_DEVICE_QUERY_GT_LIST, &gt_length);
  if (gts) {
    for (unsigned i = 0; i < gts->num_gt; i++)
      if (gts->gt_list[i].gt_id < 8)
        ref_clock[gts->gt_list[i].gt_id] = gts->gt_list[i].reference_clock;
    free(gts);
  }

  for (unsigned i = 0; i < engines->num_engines; i++) {
    struct drm_xe_engine_class_instance inst = engines->engines[i].instance;
    // Only open the classes nvtop shows: render and compute for the GPU load,
    // video decode for ENC/DEC. Copy and video enhance are not used.
    if (inst.engine_class != DRM_XE_ENGINE_CLASS_RENDER && inst.engine_class != DRM_XE_ENGINE_CLASS_COMPUTE &&
        inst.engine_class != DRM_XE_ENGINE_CLASS_VIDEO_DECODE)
      continue;
    // Every engine of the class counts in its capacity, even if its counter
    // is not read below: it then counts as idle
    gpu_info->xe_fn_pmu.class_capacity[inst.engine_class]++;
    if (gpu_info->xe_fn_pmu.num_engines >= XE_FN_MAX_ENGINES)
      continue;
    // Without the reference clock the ticks cannot be turned into a percentage
    if (inst.gt_id >= 8 || !ref_clock[inst.gt_id])
      continue;
    unsigned slot = gpu_info->xe_fn_pmu.num_engines;
    int *fds = malloc(num_functions * sizeof(*fds));
    uint64_t *prev_active = calloc(num_functions, sizeof(*prev_active));
    if (!fds || !prev_active) {
      free(fds);
      free(prev_active);
      continue;
    }
    unsigned opened = 0;
    for (unsigned fn = 0; fn < num_functions; fn++) {
      uint64_t cfg = XE_PMU_EVENT_ACTIVE | ((uint64_t)inst.engine_instance << 12) |
                     ((uint64_t)inst.engine_class << 20) | ((uint64_t)fn << 44) | ((uint64_t)inst.gt_id << 60);
      // A function whose counter cannot be opened counts as idle on this engine
      if (!gpuinfo_intel_open_perf_event(type, cfg, &fds[fn])) {
        fds[fn] = -1;
        continue;
      }
      ioctl(fds[fn], PERF_EVENT_IOC_ENABLE, 0);
      gpu_info->xe_fn_pmu.class_complete[fn][inst.engine_class]++;
      opened++;
    }
    if (!opened) {
      free(fds);
      free(prev_active);
      continue;
    }
    gpu_info->xe_fn_pmu.engine[slot].fd = fds;
    gpu_info->xe_fn_pmu.engine[slot].prev_active = prev_active;
    gpu_info->xe_fn_pmu.engine[slot].engine_class = inst.engine_class;
    gpu_info->xe_fn_pmu.engine[slot].ref_clock = ref_clock[inst.gt_id];
    gpu_info->xe_fn_pmu.num_engines++;
  }
  free(engines);
  if (gpu_info->xe_fn_pmu.num_engines)
    gpu_info->xe_fn_pmu.state = XE_FN_PMU_READY;
}

void gpuinfo_intel_xe_close_fn_pmu(struct gpu_info_intel *gpu_info) {
  for (unsigned e = 0; e < gpu_info->xe_fn_pmu.num_engines; e++) {
    for (unsigned fn = 0; fn < gpu_info->xe_fn_pmu.num_functions; fn++)
      if (gpu_info->xe_fn_pmu.engine[e].fd[fn] >= 0)
        close(gpu_info->xe_fn_pmu.engine[e].fd[fn]);
    free(gpu_info->xe_fn_pmu.engine[e].fd);
    free(gpu_info->xe_fn_pmu.engine[e].prev_active);
  }
  free(gpu_info->xe_fn_pmu.class_complete);
  memset(&gpu_info->xe_fn_pmu, 0, sizeof(gpu_info->xe_fn_pmu));
  gpu_info->xe_fn_pmu.state = XE_FN_PMU_UNINIT;
}

// The load of the functions [first_fn, last_fn] over the last interval
struct xe_fn_load {
  double gpu, video, video_busiest;
  // Whether the counters of every render and compute engine, or of every video
  // engine, opened for each of the functions. Otherwise the load is a lower bound.
  bool gpu_complete, video_complete;
};

// cur holds the counters read this refresh, num_functions per engine
static struct xe_fn_load xe_fn_compute_load(const struct gpu_info_intel *gpu_info, const uint64_t *cur, double elapsed,
                                            unsigned first_fn, unsigned last_fn) {
  unsigned num_functions = gpu_info->xe_fn_pmu.num_functions;
  // Busy percentage of each engine, added up per class
  double class_busy[XE_FN_NUM_ENGINE_CLASSES] = {0};
  struct xe_fn_load load = {0};
  for (unsigned e = 0; e < gpu_info->xe_fn_pmu.num_engines; e++) {
    uint64_t active = 0;
    for (unsigned fn = first_fn; fn <= last_fn; fn++)
      active += cur[e * num_functions + fn] - gpu_info->xe_fn_pmu.engine[e].prev_active[fn];
    double wall_ticks = elapsed * gpu_info->xe_fn_pmu.engine[e].ref_clock;
    double pct = 100.0 * (double)active / wall_ticks;
    if (pct > 100.0)
      pct = 100.0;
    class_busy[gpu_info->xe_fn_pmu.engine[e].engine_class] += pct;
    if (gpu_info->xe_fn_pmu.engine[e].engine_class == DRM_XE_ENGINE_CLASS_VIDEO_DECODE && pct > load.video_busiest)
      load.video_busiest = pct;
  }
  const unsigned *capacity = gpu_info->xe_fn_pmu.class_capacity;
  double class_pct[XE_FN_NUM_ENGINE_CLASSES] = {0};
  for (unsigned c = 0; c < XE_FN_NUM_ENGINE_CLASSES; c++) {
    if (capacity[c])
      class_pct[c] = class_busy[c] / capacity[c];
  }
  load.gpu = class_pct[DRM_XE_ENGINE_CLASS_RENDER] > class_pct[DRM_XE_ENGINE_CLASS_COMPUTE]
                 ? class_pct[DRM_XE_ENGINE_CLASS_RENDER]
                 : class_pct[DRM_XE_ENGINE_CLASS_COMPUTE];
  load.video = class_pct[DRM_XE_ENGINE_CLASS_VIDEO_DECODE];
  load.gpu_complete = load.video_complete = true;
  for (unsigned fn = first_fn; fn <= last_fn; fn++) {
    const unsigned *complete = gpu_info->xe_fn_pmu.class_complete[fn];
    load.gpu_complete = load.gpu_complete &&
                        complete[DRM_XE_ENGINE_CLASS_RENDER] == capacity[DRM_XE_ENGINE_CLASS_RENDER] &&
                        complete[DRM_XE_ENGINE_CLASS_COMPUTE] == capacity[DRM_XE_ENGINE_CLASS_COMPUTE];
    load.video_complete =
        load.video_complete && complete[DRM_XE_ENGINE_CLASS_VIDEO_DECODE] == capacity[DRM_XE_ENGINE_CLASS_VIDEO_DECODE];
  }
  return load;
}

// The driver of each VF, and the memory of those xe drives on the host. The
// memory of a VF passed to a VM is not known on the host.
//
// Reading a VF does not keep a sleeping device awake: while VFs are enabled,
// xe holds a runtime PM reference that keeps the PF in D0, as its VFs have no
// PM capability, and the VFs then behave as in D0 too (pf_enable_vfs() in
// drivers/gpu/drm/xe/xe_pci_sriov.c). So unlike the devices without VFs, the
// VFs need no check of the runtime PM status before they are read.
static void xe_sriov_refresh_vfs(struct gpu_info_intel *gpu_info) {
  for (unsigned fn = 1; fn < gpu_info->base.sriov_function_count; fn++) {
    struct gpu_sriov_function *function = &gpu_info->base.sriov_functions[fn];
    function->memory_valid = function->total_memory_valid = false;
    if (!function->pdev[0] || !xe_sriov_read_link(function->pdev, "driver", function->driver, sizeof(function->driver)))
      function->driver[0] = '\0';
    // The device opened at startup is only queried while xe still drives the
    // VF. Otherwise, the quota of the VF gives the size of its memory alone.
    struct gpu_info_intel *vf = gpu_info->sriov_host_vfs[fn - 1];
    if (!vf || !vf->card_fd || strcmp(function->driver, "xe")) {
      function->total_memory_valid = xe_sriov_read_vram_quota(gpu_info->base.pdev, fn, &function->total_memory);
      continue;
    }
    struct gpuinfo_dynamic_info *vf_info = &vf->base.dynamic_info;
    RESET_ALL(vf_info->valid);
    gpuinfo_intel_xe_refresh_dynamic_info(&vf->base);
    // Without the used memory, the processes of the VF give it later (see
    // gpuinfo_fix_dynamic_info_from_process_info()). Without its size, the
    // quota of the VF gives it.
    if (!GPUINFO_DYNAMIC_FIELD_VALID(vf_info, total_memory)) {
      function->total_memory_valid = xe_sriov_read_vram_quota(gpu_info->base.pdev, fn, &function->total_memory);
      continue;
    }
    function->total_memory = vf_info->total_memory;
    function->total_memory_valid = true;
    if (GPUINFO_DYNAMIC_FIELD_VALID(vf_info, used_memory)) {
      function->used_memory = vf_info->used_memory;
      function->memory_valid = true;
    }
  }
}

void gpuinfo_intel_xe_invalidate_sriov_load(struct gpu_info_intel *gpu_info) {
  for (unsigned fn = 0; fn < gpu_info->base.sriov_function_count; fn++) {
    struct gpu_sriov_function *function = &gpu_info->base.sriov_functions[fn];
    function->gpu_util_valid = function->encoder_valid = function->decoder_valid = false;
  }
}

void gpuinfo_intel_xe_refresh_sriov(struct gpu_info_intel *gpu_info) {
  struct gpuinfo_dynamic_info *dynamic_info = &gpu_info->base.dynamic_info;
  gpu_info->base.gpu_util_rate_measured = false;
  if (!gpu_info->sriov_capable)
    return;

  // VFs are usually set up once, when the host starts. Changing their number
  // removes all of them first and creates new devices, which nvtop does not
  // follow: the counters would then read the activity of other functions.
  unsigned numvfs;
  // A failed read says nothing about the VFs: check again on the next refresh
  if (xe_sriov_read_count(gpu_info->base.pdev, "sriov_numvfs", &numvfs) && numvfs != gpu_info->sriov_numvfs) {
    char message[200];
    snprintf(message, sizeof(message),
             "The SR-IOV virtual functions of %s changed (%u enabled, %u when nvtop started). "
             "Restart nvtop to monitor them.",
             gpu_info->base.pdev, numvfs, gpu_info->sriov_numvfs);
    gpuinfo_request_exit(message);
    return;
  }
  // A PF without VFs keeps the utilisation computed from fdinfo
  if (!gpu_info->base.sriov_function_count)
    return;
  gpuinfo_intel_xe_invalidate_sriov_load(gpu_info);
  xe_sriov_refresh_vfs(gpu_info);
  if (gpu_info->xe_fn_pmu.state == XE_FN_PMU_UNINIT)
    xe_fn_pmu_init(gpu_info);
  if (gpu_info->xe_fn_pmu.state != XE_FN_PMU_READY)
    return;

  nvtop_time now;
  nvtop_get_current_time(&now);
  double elapsed = gpu_info->xe_fn_pmu.have_prev ? nvtop_difftime(gpu_info->xe_fn_pmu.prev_time, now) : 0;
  // A gap much longer than the previous interval (e.g. the device was not
  // monitored for a while) would report the average over the whole gap: start
  // a new capture instead.
  bool valid = gpu_info->xe_fn_pmu.have_prev && elapsed > 0 &&
               !(gpu_info->xe_fn_pmu.prev_interval > 0 && elapsed > 4 * gpu_info->xe_fn_pmu.prev_interval);

  unsigned num_functions = gpu_info->xe_fn_pmu.num_functions;
  uint64_t *cur = calloc((size_t)gpu_info->xe_fn_pmu.num_engines * num_functions, sizeof(*cur));
  if (!cur)
    return;
  for (unsigned e = 0; e < gpu_info->xe_fn_pmu.num_engines; e++) {
    for (unsigned fn = 0; fn < num_functions; fn++) {
      int fd = gpu_info->xe_fn_pmu.engine[e].fd[fn];
      uint64_t v = 0;
      if (fd >= 0 && read(fd, &v, sizeof(v)) != sizeof(v)) {
        // The ticks of this sample are incomplete: start a new capture
        gpu_info->xe_fn_pmu.have_prev = false;
        gpu_info->xe_fn_pmu.prev_interval = 0;
        free(cur);
        return;
      }
      cur[e * num_functions + fn] = v;
      // A counter going backwards was reset: start a new capture from here
      if (v < gpu_info->xe_fn_pmu.engine[e].prev_active[fn])
        valid = false;
    }
  }

  if (valid) {
    // The whole GPU: every function combined
    struct xe_fn_load load = xe_fn_compute_load(gpu_info, cur, elapsed, 0, num_functions - 1);
    SET_GPUINFO_DYNAMIC(dynamic_info, gpu_util_rate, (unsigned)(load.gpu + 0.5));
    // Keep the GPU load as is only when it covers every render and compute
    // engine; a partial one is still raised to the sum of the processes
    gpu_info->base.gpu_util_rate_measured = load.gpu_complete;
    // Intel shares one ENC/DEC meter (decoder_rate) for the video (VCS) engines,
    // which do both decode and encode. Video enhance (VECS) is not part of it.
    // A reported value replaces the estimate from the processes, so only
    // report a complete one.
    if (load.video_complete) {
      SET_GPUINFO_DYNAMIC(dynamic_info, encoder_rate, (unsigned)(load.video + 0.5));
      SET_GPUINFO_DYNAMIC(dynamic_info, decoder_rate, (unsigned)(load.video + 0.5));
      // The average hides a single saturated engine, as a stream runs on one
      // engine: also give the busiest one when there are several
      if (gpu_info->xe_fn_pmu.class_capacity[DRM_XE_ENGINE_CLASS_VIDEO_DECODE] > 1) {
        SET_GPUINFO_DYNAMIC(dynamic_info, encoder_busiest_engine_rate, (unsigned)(load.video_busiest + 0.5));
        SET_GPUINFO_DYNAMIC(dynamic_info, decoder_busiest_engine_rate, (unsigned)(load.video_busiest + 0.5));
      }
    }
    // Each function on its own. No process sum completes a partial load here,
    // so only report complete ones.
    for (unsigned fn = 0; fn < num_functions && fn < gpu_info->base.sriov_function_count; fn++) {
      struct gpu_sriov_function *function = &gpu_info->base.sriov_functions[fn];
      load = xe_fn_compute_load(gpu_info, cur, elapsed, fn, fn);
      if (load.gpu_complete) {
        function->gpu_util_rate = (unsigned)(load.gpu + 0.5);
        function->gpu_util_valid = true;
      }
      if (load.video_complete) {
        function->encoder_rate = function->decoder_rate = (unsigned)(load.video + 0.5);
        function->encoder_valid = function->decoder_valid = true;
      }
    }
  }
  for (unsigned e = 0; e < gpu_info->xe_fn_pmu.num_engines; e++)
    memcpy(gpu_info->xe_fn_pmu.engine[e].prev_active, &cur[e * num_functions], num_functions * sizeof(*cur));
  free(cur);
  gpu_info->xe_fn_pmu.prev_interval = valid ? elapsed : 0;
  gpu_info->xe_fn_pmu.prev_time = now;
  gpu_info->xe_fn_pmu.have_prev = true;
}

void gpuinfo_intel_xe_refresh_dynamic_info(struct gpu_info *_gpu_info) {
  struct gpu_info_intel *gpu_info = container_of(_gpu_info, struct gpu_info_intel, base);
  struct gpuinfo_dynamic_info *dynamic_info = &gpu_info->base.dynamic_info;

  if (gpu_info->card_fd) {
    uint32_t length = 0;
    struct drm_xe_query_mem_regions *regions =
        xe_device_query_alloc_fetch(gpu_info->card_fd, DRM_XE_DEVICE_QUERY_MEM_REGIONS, &length);
    if (regions) {
      bool has_vram = false, used_known = false;
      unsigned vram_regions = 0;
      unsigned long long total_vram = 0, used_vram = 0;
      for (unsigned i = 0; i < regions->num_mem_regions; i++) {
        struct drm_xe_mem_region mr = regions->mem_regions[i];
        // Only discrete GPUs get here: sum the VRAM region of every tile
        if (mr.mem_class != DRM_XE_MEM_REGION_CLASS_VRAM)
          continue;
        has_vram = true;
        vram_regions++;
        total_vram = mr.total_size > ULLONG_MAX - total_vram ? ULLONG_MAX : total_vram + mr.total_size;
        // Kernels before the CAP_PERFMON check was dropped report 0 kb used without it
        if (mr.used != 0)
          used_known = true;
        used_vram = mr.used > ULLONG_MAX - used_vram ? ULLONG_MAX : used_vram + mr.used;
      }
      gpu_info->xe_vram_region_count = vram_regions;
      if (has_vram) {
        SET_GPUINFO_DYNAMIC(dynamic_info, total_memory, total_vram);
        if (used_known) {
          unsigned int mem_util_rate = 0;
          if (total_vram != 0) {
            if (used_vram >= total_vram)
              mem_util_rate = 100;
            else if (total_vram <= ULLONG_MAX / 100)
              mem_util_rate = (unsigned int)(used_vram * 100 / total_vram);
            else
              mem_util_rate = (unsigned int)((double)used_vram * 100.0 / (double)total_vram);
          }
          SET_GPUINFO_DYNAMIC(dynamic_info, used_memory, used_vram);
          SET_GPUINFO_DYNAMIC(dynamic_info, free_memory, used_vram >= total_vram ? 0 : total_vram - used_vram);
          SET_GPUINFO_DYNAMIC(dynamic_info, mem_util_rate, mem_util_rate);
        }
      }
      free(regions);
    }
  }
}

// Resident memory of the client on devices sharing memory with the host: they
// only have the system memory regions (system and gtt). Stolen memory is
// reserved by the firmware outside of the system memory.
static const char *const xe_drm_intel_memory[] = {"drm-resident-system", "drm-resident-gtt", NULL};
// Part of the same memory in buffers shared with other DRM clients.
static const char *const xe_drm_intel_shared_memory[] = {"drm-shared-system", "drm-shared-gtt", NULL};
// Discrete GPUs only count the device memory their capacity describes, as the
// amdgpu backend does: the driver names one VRAM region per tile, vram0 to
// vram<N-1>.
static const char xe_drm_intel_memory_vram_prefix[] = "drm-resident-vram";
static const char xe_drm_intel_shared_memory_vram_prefix[] = "drm-shared-vram";

// Recognize a per-tile VRAM key. When the region count is unknown (0), accept
// any index, as the driver only prints keys of regions that exist.
static bool xe_drm_intel_vram_key(const char *key, const char *prefix, unsigned vram_region_count) {
  size_t prefix_len = strlen(prefix);
  if (strncmp(key, prefix, prefix_len) != 0)
    return false;
  const char *digits = key + prefix_len;
  if (*digits < '0' || *digits > '9')
    return false;
  errno = 0;
  char *endptr;
  unsigned long index = strtoul(digits, &endptr, 10);
  if (errno == ERANGE || *endptr || index > UINT_MAX)
    return false;
  return vram_region_count == 0 || index < vram_region_count;
}
// Render
static const char xe_drm_intel_cycles_rcs[] = "drm-cycles-rcs";
static const char xe_drm_intel_total_cycles_rcs[] = "drm-total-cycles-rcs";
// Video Decode
static const char xe_drm_intel_cycles_vcs[] = "drm-cycles-vcs";
static const char xe_drm_intel_total_cycles_vcs[] = "drm-total-cycles-vcs";
// Video Enhance
static const char xe_drm_intel_cycles_vecs[] = "drm-cycles-vecs";
static const char xe_drm_intel_total_cycles_vecs[] = "drm-total-cycles-vecs";
// Copy
static const char xe_drm_intel_cycles_bcs[] = "drm-cycles-bcs";
static const char xe_drm_intel_total_cycles_bcs[] = "drm-total-cycles-bcs";
// Compute
static const char xe_drm_intel_cycles_ccs[] = "drm-cycles-ccs";
static const char xe_drm_intel_total_cycles_ccs[] = "drm-total-cycles-ccs";

static const char *cycles_keys[] = {xe_drm_intel_cycles_rcs, xe_drm_intel_cycles_vcs, xe_drm_intel_cycles_vecs,
                                    xe_drm_intel_cycles_bcs, xe_drm_intel_cycles_ccs};

static const char *total_cycles_keys[] = {xe_drm_intel_total_cycles_rcs, xe_drm_intel_total_cycles_vcs,
                                          xe_drm_intel_total_cycles_vecs, xe_drm_intel_total_cycles_bcs,
                                          xe_drm_intel_total_cycles_ccs};

// Number of engines of a class, when there is more than one. drm-cycles adds
// up the busy cycles of all the engines of the class, so the load of the class
// is divided by its capacity, as gputop (igt-gpu-tools) does.
static const char *capacity_keys[] = {"drm-engine-capacity-rcs", "drm-engine-capacity-vcs", "drm-engine-capacity-vecs",
                                      "drm-engine-capacity-bcs", "drm-engine-capacity-ccs"};

bool parse_drm_fdinfo_intel_xe(struct gpu_info *info, FILE *fdinfo_file, struct gpu_process *process_info) {
  struct gpu_info_intel *gpu_info = container_of(info, struct gpu_info_intel, base);
  static char *line = NULL;
  static size_t line_buf_size = 0;
  ssize_t count = 0;

  bool client_id_set = false, engine_stats_reported = false;
  unsigned cid;
  nvtop_time current_time;
  nvtop_get_current_time(&current_time);

  union intel_cycles gpu_cycles = {.array = {0}};

  union intel_cycles total_cycles = {.array = {0}};

  // A class without a capacity key has a single engine
  union intel_cycles capacity = {.array = {1, 1, 1, 1, 1}};

  while ((count = getline(&line, &line_buf_size, fdinfo_file)) != -1) {
    char *key, *val;
    // Get rid of the newline if present
    if (line[count - 1] == '\n') {
      line[--count] = '\0';
    }

    if (!extract_drm_fdinfo_key_value(line, &key, &val))
      continue;

    if (!strcmp(key, drm_pdev)) {
      if (strcmp(val, gpu_info->base.pdev)) {
        return false;
      }
    } else if (!strcmp(key, drm_client_id)) {
      char *endptr;
      cid = strtoul(val, &endptr, 10);
      if (*endptr)
        continue;
      client_id_set = true;
    } else {
      bool shared_memory = info->static_info.memory_shared_with_host;
      bool is_memory = false, is_shared = false;
      if (shared_memory) {
        for (unsigned i = 0; !is_memory && !is_shared && xe_drm_intel_memory[i]; i++) {
          is_memory = !strcmp(key, xe_drm_intel_memory[i]);
          is_shared = !strcmp(key, xe_drm_intel_shared_memory[i]);
        }
      } else {
        is_memory = xe_drm_intel_vram_key(key, xe_drm_intel_memory_vram_prefix, gpu_info->xe_vram_region_count);
        is_shared = xe_drm_intel_vram_key(key, xe_drm_intel_shared_memory_vram_prefix, gpu_info->xe_vram_region_count);
      }
      if (is_memory || is_shared) {
        unsigned long long mem_bytes;
        if (!extract_drm_fdinfo_size(val, &mem_bytes))
          continue;
        if (is_shared)
          gpuinfo_intel_add_process_shared_memory(process_info, mem_bytes);
        else
          gpuinfo_intel_add_process_memory(process_info, mem_bytes);
      } else {
        unsigned long cycles;
        char *endptr;

        // Check for cycles
        for (unsigned i = 0; i < ARRAY_SIZE(gpu_cycles.array); i++) {
          if (!strcmp(key, cycles_keys[i])) {
            cycles = strtoull(val, &endptr, 10);
            if (endptr == val || *endptr)
              continue;
            gpu_cycles.array[i] = cycles;
            engine_stats_reported = true;
          }
        }

        // Check for total cycles
        for (unsigned i = 0; i < ARRAY_SIZE(total_cycles_keys); i++) {
          if (!strcmp(key, total_cycles_keys[i])) {
            cycles = strtoull(val, &endptr, 10);
            total_cycles.array[i] = cycles;
          }
        }

        // Check for the number of engines of a class (zero is not allowed)
        for (unsigned i = 0; i < ARRAY_SIZE(capacity_keys); i++) {
          if (!strcmp(key, capacity_keys[i])) {
            unsigned long long engines = strtoull(val, &endptr, 10);
            if (endptr != val && !*endptr && engines > 0)
              capacity.array[i] = engines;
          }
        }
      }
    }
  }

  // Sum cycles for overall usage
  {
    uint64_t cycles_sum = 0;
    for (unsigned i = 0; i < ARRAY_SIZE(gpu_cycles.array); i++) {
      cycles_sum += gpu_cycles.array[i];
    }
    if (engine_stats_reported)
      SET_GPUINFO_PROCESS(process_info, gpu_cycles, cycles_sum);
  }

  if (!client_id_set)
    return false;

  process_info->type = gpu_process_unknown;
  if (gpu_cycles.rcs != 0)
    process_info->type |= gpu_process_graphical;
  if (gpu_cycles.ccs != 0)
    process_info->type |= gpu_process_compute;
  if (gpu_cycles.vcs || gpu_cycles.vecs)
    process_info->type |= gpu_process_video;
  // The copy engine (bcs) copies for any kind of work: a client that only
  // used it did work of no known kind, as does one without cycle counters.
  if (process_info->type == gpu_process_unknown && engine_stats_reported && !gpu_cycles.bcs)
    process_info->type = gpu_process_idle;

  struct intel_process_info_cache *cache_entry;
  struct unique_cache_id ucid = {.client_id = cid, .pid = process_info->pid, .pdev = gpu_info->base.pdev};
  HASH_FIND_CLIENT(gpu_info->last_update_process_cache, &ucid, cache_entry);
  bool had_sample = cache_entry != NULL;
  if (cache_entry) {
    HASH_DEL(gpu_info->last_update_process_cache, cache_entry);

    // TODO: find how to extract global utilization
    // gpu util will be computed as the sum of all the processes utilization for now
    // A suspend/resume entirely between refreshes can reset the timestamp.
    // Reject decreasing counters even when no suspended state was observed.
    if (gpu_cycles.rcs >= cache_entry->gpu_cycles.rcs && total_cycles.rcs > cache_entry->total_cycles.rcs) {
      uint64_t cycles_delta = gpu_cycles.rcs - cache_entry->gpu_cycles.rcs;
      uint64_t total_cycles_delta = total_cycles.rcs - cache_entry->total_cycles.rcs;
      SET_GPUINFO_PROCESS(process_info, gpu_usage, cycles_delta * 100 / (total_cycles_delta * capacity.rcs));
    }
    if (gpu_cycles.ccs >= cache_entry->gpu_cycles.ccs && total_cycles.ccs > cache_entry->total_cycles.ccs) {
      uint64_t cycles_delta = gpu_cycles.ccs - cache_entry->gpu_cycles.ccs;
      uint64_t total_cycles_delta = total_cycles.ccs - cache_entry->total_cycles.ccs;
      // Render and compute engines feed the same render/compute unit and can be
      // busy at the same time, which their sum would count twice. The busier of
      // the two is the least time either had work, so it never overstates.
      uint64_t compute_usage = cycles_delta * 100 / (total_cycles_delta * capacity.ccs);
      if (!GPUINFO_PROCESS_FIELD_VALID(process_info, gpu_usage) || compute_usage > process_info->gpu_usage)
        SET_GPUINFO_PROCESS(process_info, gpu_usage, compute_usage);
    }
    if (gpu_cycles.vcs >= cache_entry->gpu_cycles.vcs && total_cycles.vcs > cache_entry->total_cycles.vcs) {
      uint64_t cycles_delta = gpu_cycles.vcs - cache_entry->gpu_cycles.vcs;
      uint64_t total_cycles_delta = total_cycles.vcs - cache_entry->total_cycles.vcs;
      SET_GPUINFO_PROCESS(process_info, decode_usage, cycles_delta * 100 / (total_cycles_delta * capacity.vcs));
    }

  } else {
    cache_entry = calloc(1, sizeof(*cache_entry));
    if (!cache_entry)
      goto parse_fdinfo_exit;
    cache_entry->client_id.client_id = cid;
    cache_entry->client_id.pid = process_info->pid;
    cache_entry->client_id.pdev = gpu_info->base.pdev;
  }

  // Check if we already processed this client_id in the current update cycle.
  // This can happen when a process has multiple file descriptors referencing
  // the same DRM client (e.g., via DRM master operations).
  struct intel_process_info_cache *cache_entry_check;
  HASH_FIND_CLIENT(gpu_info->current_update_process_cache, &cache_entry->client_id, cache_entry_check);
  if (cache_entry_check) {
    // Already processed this client_id, free the entry if we allocated it
    if (cache_entry != cache_entry_check)
      free(cache_entry);
    goto parse_fdinfo_exit;
  }

  // Compare the raw cycles of every engine class, not the rounded usage. A client
  // without an earlier sample may have been busy. Duplicates were skipped above.
  if (!had_sample || memcmp(&gpu_cycles, &cache_entry->gpu_cycles, sizeof(gpu_cycles)))
    gpu_info->runtime_pm.clients_active = true;

  RESET_ALL(cache_entry->valid);
  SET_INTEL_CACHE(cache_entry, gpu_cycles, gpu_cycles);
  SET_INTEL_CACHE(cache_entry, total_cycles, total_cycles);

  HASH_ADD_CLIENT(gpu_info->current_update_process_cache, cache_entry);

parse_fdinfo_exit:
  return true;
}
