/*
 *
 * Copyright (C) 2017-2021 Maxime Schmitt <maxime.schmitt91@gmail.com>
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

#ifndef EXTRACT_GPUINFO_H_
#define EXTRACT_GPUINFO_H_

#include "nvtop/device_runtime_pm.h"
#include "nvtop/extract_gpuinfo_common.h"
#include "nvtop/extract_processinfo_fdinfo.h"

#include <stdbool.h>

bool gpuinfo_init_info_extraction(unsigned *total_dev_count, struct list_head *devices);

// The amdgpu backend reads pcie_bw only when asked: on older GCN, Polaris, Vega
// and CDNA GPUs, each read blocks for about one second in the driver.
void gpuinfo_set_amdgpu_pcie_bw_enabled(bool enabled);
bool gpuinfo_amdgpu_pcie_bw_enabled(void);

// Whether the reads of an idle device pause to let it sleep, and after how
// long without activity (see device_pm_pace). No effect without a backend
// that follows runtime PM.
void gpuinfo_set_device_sleep_policy(struct device_pm_policy policy);

bool gpuinfo_shutdown_info_extraction(struct list_head *devices);

bool gpuinfo_populate_static_infos(struct list_head *devices);

// Starts or stops monitoring a device: its processes are only scanned, and its
// backend only keeps the resources it needs to refresh it, while monitored.
static inline void gpuinfo_set_device_monitored(struct gpu_info *device, bool monitored) {
  processinfo_enable_disable_callback_for(device, monitored);
  if (device->vendor && device->vendor->set_monitored)
    device->vendor->set_monitored(device, monitored);
}

// nvtop starts refreshing the device: at startup, or when it becomes monitored
static inline void gpuinfo_start_device_pacing(struct gpu_info *device, nvtop_time start) {
  if (device->vendor && device->vendor->start_pacing)
    device->vendor->start_pacing(device, start);
}

bool gpuinfo_refresh_dynamic_info(struct list_head *devices);

bool gpuinfo_fix_dynamic_info_from_process_info(struct list_head *devices);

bool gpuinfo_refresh_processes(struct list_head *devices);

bool gpuinfo_utilisation_rate(struct list_head *devices);

void gpuinfo_clean(struct list_head *devices);

void gpuinfo_clear_cache(void);

#endif // EXTRACT_GPUINFO_H_
