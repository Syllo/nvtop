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

#ifndef NVTOP_DEVICE_RUNTIME_PM_H_
#define NVTOP_DEVICE_RUNTIME_PM_H_

#include "nvtop/time.h"

#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

enum device_pm_state {
  device_pm_active,
  device_pm_suspending,
  device_pm_suspended,
  device_pm_resuming,
};

struct device_pm_status {
  enum device_pm_state state;
  bool can_suspend;
  unsigned delay_ms;
};

// Once something is found to keep the device awake (busy processes, or the
// device staying awake through a quiet period), the device is read at every
// refresh for this long, before nvtop pauses its reads to let it suspend.
#define DEVICE_PM_HOLD_NS UINT64_C(60000000000)

// Each read of a device restarts the autosuspend delay of the driver. A device
// that can runtime suspend is only read again once nvtop stayed quiet long
// enough for it to suspend, unless something else keeps it awake anyway.
struct device_pm_pacing {
  bool started;
  nvtop_time last_read;
  bool busy_holds; // Processes used the device less than DEVICE_PM_HOLD_NS ago
  nvtop_time last_busy;
  bool awake_holds; // The device stayed awake through a quiet period
  nvtop_time awake_holds_since;
};

bool device_sysfs_read_line(int directory, const char *attribute, char *value, size_t capacity);
enum device_pm_state device_pm_read_state(int device_directory);
struct device_pm_status device_pm_read_status(int device_directory);

// Whether the device can be read now without keeping it from suspending, and its
// runtime state in state. in_use tells that processes used the device at the
// previous refresh.
bool device_pm_read_due(struct device_pm_pacing *pacing, int device_directory, nvtop_time now, bool in_use,
                        enum device_pm_state *state);
void device_pm_record_access(struct device_pm_pacing *pacing, nvtop_time now);

#endif
