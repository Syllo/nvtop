/*
 * Copyright (C) 2026 NVTOP contributors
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
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with nvtop. If not, see <http://www.gnu.org/licenses/>.
 */

#ifndef NVTOP_EXTRACT_GPUINFO_AMDGPU_PM_H_
#define NVTOP_EXTRACT_GPUINFO_AMDGPU_PM_H_

#include "nvtop/time.h"

#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

enum amdgpu_pm_state {
  amdgpu_pm_active,
  amdgpu_pm_suspending,
  amdgpu_pm_suspended,
  amdgpu_pm_resuming,
};

struct amdgpu_pm_status {
  enum amdgpu_pm_state state;
  bool can_suspend;
  unsigned delay_ms;
};

// Once something is found to keep the device awake (busy processes, or a
// connected display), the device is read at every refresh for this long after
// the last sign of it, before nvtop pauses its reads to let the device suspend.
#define AMDGPU_PM_HOLD_NS UINT64_C(60000000000)

// Each read of a device restarts the autosuspend delay of the driver. A device
// that can runtime suspend is only read again once nvtop stayed quiet long
// enough for it to suspend, unless something else keeps it awake anyway.
struct amdgpu_pm_pacing {
  bool started;
  nvtop_time last_read;
  bool busy_holds; // Processes used the device less than AMDGPU_PM_HOLD_NS ago
  nvtop_time last_busy;
  bool display_holds; // A connected display kept the device awake through a quiet period
  nvtop_time display_holds_since;
};

bool amdgpu_read_sysfs_line(int directory, const char *attribute, char *value, size_t capacity);
enum amdgpu_pm_state amdgpu_read_pm_state(int device_directory);
struct amdgpu_pm_status amdgpu_read_runtime_pm(int device_directory);

// Whether the device can be read now without keeping it from suspending, and its
// runtime state in state. in_use tells that processes used the device at the
// previous refresh. With read_when_quiet, the device is also read each time it stays
// awake through a quiet period; without, only while something keeps it awake.
bool amdgpu_pm_read_due(struct amdgpu_pm_pacing *pacing, int device_directory, nvtop_time now, bool in_use,
                        bool read_when_quiet, enum amdgpu_pm_state *state);
void amdgpu_pm_record_read(struct amdgpu_pm_pacing *pacing, nvtop_time now);

#endif
