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

// Runtime PM of the devices that a read can keep awake: the driver suspends a
// device once it is left alone for its autosuspend delay, and most reads of the
// device (sensors, queries, some fdinfo) restart that delay. A device is read as
// usual while it is in use; once idle, nvtop pauses its reads long enough for
// the device to suspend, and does not wake a suspended device.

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

// How long a device keeps being read at every refresh after the last sign that
// it is in use, in seconds
#define DEVICE_PM_DEFAULT_HOLD_S 30u
#define DEVICE_PM_MIN_HOLD_S 10u
#define DEVICE_PM_MAX_HOLD_S 3600u

struct device_pm_policy {
  bool let_sleep;  // Without, an awake device is read at every refresh
  unsigned hold_s; // Clamped to [DEVICE_PM_MIN_HOLD_S, DEVICE_PM_MAX_HOLD_S]
};

void device_pm_set_policy(struct device_pm_policy policy);
struct device_pm_policy device_pm_get_policy(void);

// The pacing of a device, zero-initialized
struct device_pm_pacing {
  bool started;
  nvtop_time last_read;
  bool busy_holds; // The device was in use less than the hold ago
  nvtop_time last_busy;
  bool awake_holds; // The device stayed awake through a quiet period
  nvtop_time awake_holds_since;
};

bool device_sysfs_read_line(int directory, const char *attribute, char *value, size_t capacity);
// From the sysfs directory of the device. Reading it does not wake the device.
enum device_pm_state device_pm_read_state(int device_directory);
struct device_pm_status device_pm_read_status(int device_directory);
// Whether a display of the device is on, which keeps the device awake
bool device_pm_display_on(int device_directory);

enum device_pm_hint {
  device_pm_busy = 1,        // In use at the previous refresh: read, and hold
  device_pm_need_sample = 2, // The backend needs one more read, without a hold
};

enum device_pm_decision {
  device_pm_read,   // Read the device
  device_pm_pause,  // Leave the awake device alone, to let it suspend
  device_pm_asleep, // Suspended, suspending or resuming: leave it alone
};

// What to do with the device at this refresh, and its runtime state in state.
// Call device_pm_record_access() after each access that restarts the
// autosuspend delay.
enum device_pm_decision device_pm_pace(struct device_pm_pacing *pacing, int device_directory, nvtop_time now,
                                       unsigned hints, enum device_pm_state *state);
void device_pm_record_access(struct device_pm_pacing *pacing, nvtop_time now);
// When nvtop starts reading the device: it is read for the hold that follows, as
// a busy one, so that the first refreshes and snapshots are complete. One asleep
// at its first pacing is left asleep.
void device_pm_start_hold(struct device_pm_pacing *pacing, nvtop_time start);

#endif
