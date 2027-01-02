/*
 *
 * Copyright (C) 2022 Hoream Xiao <horeamx@gmail.com>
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

#include "nvtop/device_discovery.h"
#include "nvtop/extract_gpuinfo_common.h"
#include "nvtop/extract_processinfo_fdinfo.h"
#include "nvtop/time.h"

#include <assert.h>
#include <inttypes.h>
#include <limits.h>
#include <stdio.h>
#include <string.h>
#include <uthash.h>

int mbox_open(void);
void mbox_close(int mb);
void set_debug_files(int card_id);
void set_gpuinfo_from_vcio(struct gpuinfo_dynamic_info *dynamic_info, int mb);
void set_memory_gpuinfo(struct gpuinfo_dynamic_info *dynamic_info);
void set_init_max_memory(int mb);

#define HASH_FIND_CLIENT(head, key_ptr, out_ptr) HASH_FIND(hh, head, key_ptr, sizeof(struct unique_cache_id), out_ptr)
#define HASH_ADD_CLIENT(head, in_ptr) HASH_ADD(hh, head, client_id, sizeof(struct unique_cache_id), in_ptr)

#define V3D_CACHE_FIELD_VALID(cachePtr, field) VALUE_IS_VALID(cachePtr, field, v3d_cache_)

// The hardware queues, named the same in fdinfo and in gpu_stats
enum v3d_queue { v3d_queue_bin, v3d_queue_render, v3d_queue_tfu, v3d_queue_csd, v3d_queue_count };
_Static_assert((unsigned)v3d_queue_count <= gpu_usage_engine_count, "Not enough GPU engine usage slots for V3D");
static const char *const v3d_queue_names[v3d_queue_count] = {"bin", "render", "tfu", "csd"};

enum v3d_process_info_cache_valid { v3d_cache_queue_busy_valid = 0, v3d_cache_process_info_cache_valid_count };

struct __attribute__((__packed__)) unique_cache_id {
  unsigned client_id;
  pid_t pid;
};

struct v3d_process_info_cache {
  struct unique_cache_id client_id;
  uint64_t queue_busy[v3d_queue_count];
  nvtop_time last_measurement_tstamp;
  unsigned char valid[(v3d_cache_process_info_cache_valid_count + CHAR_BIT - 1) / CHAR_BIT];
  UT_hash_handle hh;
};

// Time each queue was busy since boot, both in ns
struct v3d_gpu_stats {
  uint64_t timestamp;
  uint64_t queue_busy[v3d_queue_count];
};

struct gpu_info_v3d {
  struct gpu_info base;
  int mb;
  int card_id;

  struct nvtop_device *card_device;
  struct nvtop_device *driver_device;
  struct v3d_process_info_cache *last_update_process_cache, *current_update_process_cache; // Cached processes info
  struct v3d_gpu_stats last_gpu_stats; // A timestamp of 0 when there is none
};

static bool gpuinfo_v3d_init(void);
static void gpuinfo_v3d_shutdown(void);
static const char *gpuinfo_v3d_last_error_string(void);
static bool gpuinfo_v3d_get_device_handles(struct list_head *devices, unsigned *count);
static void gpuinfo_v3d_populate_static_info(struct gpu_info *_gpu_info);
static void gpuinfo_v3d_refresh_dynamic_info(struct gpu_info *_gpu_info);
static void gpuinfo_v3d_get_running_processes(struct gpu_info *_gpu_info);

struct gpu_vendor gpu_vendor_v3d = {
    .init = gpuinfo_v3d_init,
    .shutdown = gpuinfo_v3d_shutdown,
    .last_error_string = gpuinfo_v3d_last_error_string,
    .get_device_handles = gpuinfo_v3d_get_device_handles,
    .populate_static_info = gpuinfo_v3d_populate_static_info,
    .refresh_dynamic_info = gpuinfo_v3d_refresh_dynamic_info,
    .refresh_running_processes = gpuinfo_v3d_get_running_processes,
    .name = "v3d",
};

unsigned v3d_gpu_count;
static struct gpu_info_v3d *gpu_infos;

__attribute__((constructor)) static void init_extract_gpuinfo_v3d(void) { register_gpu_vendor(&gpu_vendor_v3d); }

bool gpuinfo_v3d_init(void) { return true; }
void gpuinfo_v3d_shutdown(void) {
  for (unsigned i = 0; i < v3d_gpu_count; ++i) {
    struct gpu_info_v3d *current = &gpu_infos[i];
    nvtop_device_unref(current->card_device);
    nvtop_device_unref(current->driver_device);
    if (current->mb >= 0)
      mbox_close(current->mb);
  }
}

const char *gpuinfo_v3d_last_error_string(void) { return "Err"; }
static const char v3d_drm_engine_prefix[] = "drm-engine-";
static const char v3d_drm_total_memory[] = "drm-total-memory";

static enum v3d_queue v3d_queue_from_name(const char *name) {
  enum v3d_queue queue = 0;
  while (queue < v3d_queue_count && strcmp(name, v3d_queue_names[queue]))
    ++queue;
  return queue;
}

// The kernel can count a job that starts during the read as slightly
// negative time, below 0 for the first job: the queue was idle until then.
static uint64_t v3d_queue_busy_time(uint64_t busy) { return busy <= INT64_MAX ? busy : 0; }

static struct gpu_engine_usage v3d_update_queue_usage(const uint64_t *current, uint64_t *high_water,
                                                      uint64_t time_elapsed) {
  struct gpu_engine_usage usage = {0};
  for (enum v3d_queue queue = 0; queue < v3d_queue_count; ++queue) {
    if (current[queue] <= high_water[queue])
      continue;
    uint64_t busy = current[queue] - high_water[queue];
    high_water[queue] = current[queue];
    if (time_elapsed)
      usage.percent[queue] = busy < time_elapsed ? 100. * busy / time_elapsed : 100.;
  }
  return usage;
}

static bool parse_drm_fdinfo_v3d(struct gpu_info *info, FILE *fdinfo_file, struct gpu_process *process_info) {
  struct gpu_info_v3d *gpu_info = container_of(info, struct gpu_info_v3d, base);

  static char *line = NULL;
  static size_t line_buf_size = 0;
  ssize_t count = 0;

  bool client_id_set = false, engine_stats_reported = false, other_engine_used = false;
  enum gpu_process_type type = gpu_process_unknown;
  unsigned cid;
  uint64_t queue_busy[v3d_queue_count] = {0};
  nvtop_time current_time;
  nvtop_get_current_time(&current_time);

  while ((count = getline(&line, &line_buf_size, fdinfo_file)) != -1) {
    char *key, *val;
    // Get rid of the newline if present
    if (line[count - 1] == '\n') {
      line[--count] = '\0';
    }

    if (!extract_drm_fdinfo_key_value(line, &key, &val))
      continue;

    if (!strcmp(key, drm_client_id)) {
      char *endptr;
      cid = strtoul(val, &endptr, 10);
      if (*endptr)
        continue;
      client_id_set = true;
    } else if (!strcmp(key, v3d_drm_total_memory)) {
      unsigned long long mem_bytes;
      if (!extract_drm_fdinfo_size(val, &mem_bytes))
        continue;
      SET_GPUINFO_PROCESS(process_info, gpu_memory_usage, mem_bytes);
    } else if (!strncmp(key, v3d_drm_engine_prefix, sizeof(v3d_drm_engine_prefix) - 1)) {
      char *endptr;
      uint64_t time_spent = strtoull(val, &endptr, 10);
      if (endptr == val || strcmp(endptr, " ns"))
        continue;
      time_spent = v3d_queue_busy_time(time_spent);
      engine_stats_reported = true;
      enum v3d_queue queue = v3d_queue_from_name(key + sizeof(v3d_drm_engine_prefix) - 1);
      if (queue < v3d_queue_count)
        queue_busy[queue] = time_spent;
      // The other engines, such as cache_clean (the cache flushes of the
      // compute jobs) and cpu (the queries and indirect dispatches run by the
      // CPU), do work of no kind of their own
      if (!time_spent)
        ;
      else if (queue == v3d_queue_csd)
        type |= gpu_process_compute;
      else if (queue < v3d_queue_count)
        type |= gpu_process_graphical;
      else
        other_engine_used = true;
    }
  }

  if (!client_id_set)
    return false;

  // Without engine counters, the work of the client is unknown
  if (engine_stats_reported && !other_engine_used && type == gpu_process_unknown)
    type = gpu_process_idle;
  process_info->type = type;

  struct unique_cache_id ucid = {.client_id = cid, .pid = process_info->pid};
  struct v3d_process_info_cache *cache_entry;
  HASH_FIND_CLIENT(gpu_info->last_update_process_cache, &ucid, cache_entry);
  if (cache_entry) {
    HASH_DEL(gpu_info->last_update_process_cache, cache_entry);
  } else {
    cache_entry = calloc(1, sizeof(*cache_entry));
    if (!cache_entry)
      goto parse_fdinfo_exit;
    cache_entry->client_id.client_id = cid;
    cache_entry->client_id.pid = process_info->pid;
  }

  if (engine_stats_reported) {
    if (V3D_CACHE_FIELD_VALID(cache_entry, queue_busy)) {
      uint64_t time_elapsed = nvtop_difftime_u64(cache_entry->last_measurement_tstamp, current_time);
      SET_GPUINFO_PROCESS(process_info, engine_usage,
                          v3d_update_queue_usage(queue_busy, cache_entry->queue_busy, time_elapsed));
      SET_GPUINFO_PROCESS(process_info, gpu_usage, gpu_engine_usage_busiest(&process_info->engine_usage));
    } else {
      memcpy(cache_entry->queue_busy, queue_busy, sizeof(queue_busy));
    }
    SET_VALID(v3d_cache_queue_busy_valid, cache_entry->valid);
  } else {
    RESET_VALID(v3d_cache_queue_busy_valid, cache_entry->valid);
  }

  cache_entry->last_measurement_tstamp = current_time;
  HASH_ADD_CLIENT(gpu_info->current_update_process_cache, cache_entry);

parse_fdinfo_exit:
  return true;
}

static void add_v3d_cards(struct nvtop_device *dev, const char *devname, struct list_head *devices, unsigned *count) {
  struct nvtop_device *parent;
  if (nvtop_device_get_parent(dev, &parent) < 0)
    return;

  const char *driver;
  if (nvtop_device_get_driver(parent, &driver) < 0 || strcmp(driver, "v3d"))
    return;

  struct gpu_info_v3d *thisGPU = &gpu_infos[v3d_gpu_count++];
  thisGPU->base.vendor = &gpu_vendor_v3d;
  thisGPU->card_device = nvtop_device_ref(dev);
  thisGPU->driver_device = nvtop_device_ref(parent);
  list_add_tail(&thisGPU->base.list, devices);
  // Register a fdinfo callback for this GPU
  processinfo_register_fdinfo_callback(parse_drm_fdinfo_v3d, &thisGPU->base, devname);
  thisGPU->mb = mbox_open();
  if (sscanf(devname, "/dev/dri/card%d", &thisGPU->card_id) != 1)
    thisGPU->card_id = 0;
  set_debug_files(thisGPU->card_id);

  (*count)++;
}

bool gpuinfo_v3d_get_device_handles(struct list_head *devices_list, unsigned *count) {
  *count = 0;
  nvtop_device_enumerator *enumerator;
  if (nvtop_enumerator_new(&enumerator) < 0)
    return false;

  if (nvtop_device_enumerator_add_match_subsystem(enumerator, "drm", true) < 0)
    return false;

  if (nvtop_device_enumerator_add_match_property(enumerator, "DEVNAME", "/dev/dri/*") < 0)
    return false;

  unsigned num_devices = 0;
  for (nvtop_device *device = nvtop_enumerator_get_device_first(enumerator); device;
       device = nvtop_enumerator_get_device_next(enumerator)) {
    num_devices++;
  }

  gpu_infos = calloc(num_devices, sizeof(*gpu_infos));
  if (!gpu_infos)
    return false;

  for (nvtop_device *device = nvtop_enumerator_get_device_first(enumerator); device;
       device = nvtop_enumerator_get_device_next(enumerator)) {
    num_devices++;
    const char *devname;
    if (nvtop_device_get_devname(device, &devname) < 0)
      continue;
    if (strstr(devname, "/dev/dri/card")) {
      add_v3d_cards(device, devname, devices_list, count);
    }
  }

  nvtop_enumerator_unref(enumerator);
  return true;
}

void gpuinfo_v3d_populate_static_info(struct gpu_info *_gpu_info) {
  struct gpu_info_v3d *gpu_info = container_of(_gpu_info, struct gpu_info_v3d, base);
  struct gpuinfo_static_info *static_info = &gpu_info->base.static_info;
  const char *dev_name = "VIDEO CORE";

  static_info->integrated_graphics = true;
  static_info->encode_decode_shared = false;
  RESET_ALL(static_info->valid);

  snprintf(static_info->device_name, sizeof(static_info->device_name), "%s", dev_name);
  SET_VALID(gpuinfo_device_name_valid, static_info->valid);
  if (gpu_info->mb >= 0)
    set_init_max_memory(gpu_info->mb);
}

// The gpu_stats file of the driver has a line for each queue, after a header:
// queue	timestamp	jobs	runtime
static bool read_v3d_gpu_stats(FILE *file, struct v3d_gpu_stats *stats) {
  char line[256];
  bool found = false;
  while (fgets(line, sizeof(line), file)) {
    char name[32];
    uint64_t timestamp, busy;
    if (sscanf(line, "%31s %" SCNu64 " %*u %" SCNu64, name, &timestamp, &busy) != 3)
      continue;
    enum v3d_queue queue = v3d_queue_from_name(name);
    if (queue == v3d_queue_count)
      continue;
    stats->timestamp = timestamp;
    stats->queue_busy[queue] = v3d_queue_busy_time(busy);
    found = true;
  }
  return found;
}

// Unlike the fdinfo of the processes, it covers those of the other users too
static void refresh_gpu_usage(struct gpu_info_v3d *gpu_info, const char *driver_syspath) {
  struct v3d_gpu_stats stats = {0}, *last = &gpu_info->last_gpu_stats;
  gpu_info->base.gpu_util_rate_measured = false;

  char path[PATH_MAX];
  snprintf(path, sizeof(path), "%s/gpu_stats", driver_syspath);
  FILE *file = fopen(path, "r");
  if (file) {
    bool available = read_v3d_gpu_stats(file, &stats);
    fclose(file);
    if (available && last->timestamp && stats.timestamp >= last->timestamp) {
      if (stats.timestamp == last->timestamp)
        return;
      struct gpu_engine_usage usage =
          v3d_update_queue_usage(stats.queue_busy, last->queue_busy, stats.timestamp - last->timestamp);
      SET_GPUINFO_DYNAMIC(&gpu_info->base.dynamic_info, gpu_util_rate, gpu_engine_usage_busiest(&usage));
      gpu_info->base.gpu_util_rate_measured = true;
      last->timestamp = stats.timestamp;
      return;
    }
  }
  *last = stats;
}

void gpuinfo_v3d_refresh_dynamic_info(struct gpu_info *_gpu_info) {
  struct gpu_info_v3d *gpu_info = container_of(_gpu_info, struct gpu_info_v3d, base);
  struct gpuinfo_dynamic_info *dynamic_info = &gpu_info->base.dynamic_info;

  RESET_ALL(dynamic_info->valid);

  nvtop_device *card_dev_copy;
  const char *syspath;
  nvtop_device_get_syspath(gpu_info->card_device, &syspath);
  nvtop_device_new_from_syspath(&card_dev_copy, syspath);

  set_memory_gpuinfo(dynamic_info);
  if (gpu_info->mb >= 0)
    set_gpuinfo_from_vcio(dynamic_info, gpu_info->mb);
  nvtop_device_unref(card_dev_copy);

  if (nvtop_device_get_syspath(gpu_info->driver_device, &syspath) >= 0)
    refresh_gpu_usage(gpu_info, syspath);
}

static void swap_process_cache_for_next_update(struct gpu_info_v3d *gpu_info) {
  // Free old cache data and set the cache for the next update
  if (gpu_info->last_update_process_cache) {
    struct v3d_process_info_cache *cache_entry, *tmp;
    HASH_ITER(hh, gpu_info->last_update_process_cache, cache_entry, tmp) {
      HASH_DEL(gpu_info->last_update_process_cache, cache_entry);
      free(cache_entry);
    }
  }
  gpu_info->last_update_process_cache = gpu_info->current_update_process_cache;
  gpu_info->current_update_process_cache = NULL;
}

void gpuinfo_v3d_get_running_processes(struct gpu_info *_gpu_info) {
  // For v3d, we register a fdinfo callback that will fill the gpu_process datastructure of the gpu_info structure
  // for us. This avoids going through /proc multiple times per update for multiple GPUs.
  struct gpu_info_v3d *gpu_info = container_of(_gpu_info, struct gpu_info_v3d, base);
  swap_process_cache_for_next_update(gpu_info);
}
