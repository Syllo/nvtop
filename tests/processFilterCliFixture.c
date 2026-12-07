/* SPDX-License-Identifier: GPL-3.0-or-later */

// Deterministic devices for testing the real CLI, snapshot loop and filters.
#include "nvtop/extract_gpuinfo_common.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static struct gpu_vendor vendor;
static struct gpu_info devices[2];

static bool init(void) {
  if (getenv("NVTOP_TEST_NO_GPUS")) {
    fprintf(stderr, "Test GPU discovery attempted\n");
    return false;
  }
  return true;
}

static void shutdown(void) {}

static bool get_devices(struct list_head *list, unsigned *count) {
  *count = 2;
  for (unsigned i = 0; i < *count; ++i) {
    devices[i].vendor = &vendor;
    snprintf(devices[i].pdev, sizeof(devices[i].pdev), "0000:%02x:00.0", i + 1);
    devices[i].processes = calloc(4, sizeof(*devices[i].processes));
    if (!devices[i].processes)
      abort();
    devices[i].processes_array_size = 4;
    list_add_tail(&devices[i].list, list);
  }
  return true;
}

static void populate_static(struct gpu_info *device) {
  snprintf(device->static_info.device_name, sizeof(device->static_info.device_name), "Filter test GPU");
  SET_VALID(gpuinfo_device_name_valid, device->static_info.valid);
}

static void refresh_dynamic(struct gpu_info *device) { (void)device; }

static void refresh_processes(struct gpu_info *device) {
  const enum gpu_process_type types[] = {gpu_process_graphical, gpu_process_compute, gpu_process_graphical_compute,
                                         gpu_process_unknown,   gpu_process_compute, gpu_process_graphical,
                                         gpu_process_unknown,   gpu_process_compute};
  const char *users[] = {"root", "demo", "demo", "root", "root", "demon", NULL, "demo"};
  unsigned first = device == &devices[0] ? 0 : 4;
  memset(device->processes, 0, 4 * sizeof(*device->processes));
  for (unsigned i = 0; i < 4; ++i) {
    struct gpu_process *process = &device->processes[i];
    // Beyond Linux's PID range, so /proc cannot replace the fixture's names.
    process->pid = 900000000 + first + i;
    process->type = types[first + i];
    if (users[first + i])
      SET_GPUINFO_PROCESS(process, user_name, (char *)users[first + i]);
    SET_GPUINFO_PROCESS(process, cmdline, "filter-test");
  }
  device->processes_count = 4;
  device->processes_query_succeeded = true;
}

static struct gpu_vendor vendor = {
    .name = "Filter test",
    .init = init,
    .shutdown = shutdown,
    .get_device_handles = get_devices,
    .populate_static_info = populate_static,
    .refresh_dynamic_info = refresh_dynamic,
    .refresh_running_processes = refresh_processes,
};

__attribute__((constructor)) static void register_test_vendor(void) { register_gpu_vendor(&vendor); }
