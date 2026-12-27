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

#include "nvtop/device_runtime_pm.h"

#include <ctype.h>
#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

bool device_sysfs_read_line(int directory, const char *attribute, char *value, size_t capacity) {
  if (directory < 0 || capacity < 2)
    return false;
  int fd = openat(directory, attribute, O_RDONLY | O_CLOEXEC);
  if (fd < 0)
    return false;
  ssize_t length = read(fd, value, capacity - 1);
  close(fd);
  if (length <= 0 || (size_t)length == capacity - 1)
    return false;
  while (length && isspace((unsigned char)value[length - 1]))
    --length;
  value[length] = '\0';
  return length > 0;
}

// A device whose runtime PM nvtop cannot follow is read as one that cannot
// suspend, as before nvtop followed runtime PM.
static struct device_pm_status device_pm_read_basic_status(int device_directory) {
  const struct device_pm_status always_active = {device_pm_active, false, 0};
  char value[32];
  if (!device_sysfs_read_line(device_directory, "power/runtime_status", value, sizeof(value)))
    return always_active;
  struct device_pm_status status = {device_pm_active, true, 0};
  if (!strcmp(value, "suspended"))
    status.state = device_pm_suspended;
  else if (!strcmp(value, "suspending"))
    status.state = device_pm_suspending;
  else if (!strcmp(value, "resuming"))
    status.state = device_pm_resuming;
  else if (strcmp(value, "active")) // "unsupported", or "error" after a failed transition
    return always_active;
  return status;
}

enum device_pm_state device_pm_read_state(int device_directory) {
  return device_pm_read_basic_status(device_directory).state;
}

// The device can suspend when runtime PM is allowed (control "auto") after a
// delay that can be read. Anything else is read as a device that cannot suspend.
// The delay only fails to read while the driver does not use autosuspend, and
// the drivers that let their device runtime suspend all use it: a device with
// control "auto" but no delay stays awake (nouveau even forbids runtime PM
// again when its own is off), so pausing its reads would only lose samples.
struct device_pm_status device_pm_read_status(int device_directory) {
  struct device_pm_status status = device_pm_read_basic_status(device_directory);
  if (status.state != device_pm_active || !status.can_suspend)
    return status;

  status.can_suspend = false;
  char value[32];
  if (!device_sysfs_read_line(device_directory, "power/control", value, sizeof(value)) || strcmp(value, "auto") ||
      !device_sysfs_read_line(device_directory, "power/autosuspend_delay_ms", value, sizeof(value)))
    return status;
  char *end;
  errno = 0;
  long delay = strtol(value, &end, 10);
  if (errno || end == value || *end || delay < 0 || (unsigned long)delay > UINT_MAX)
    return status;
  status.can_suspend = true;
  status.delay_ms = (unsigned)delay;
  return status;
}

static DIR *device_open_sysfs_directory(int directory, const char *name) {
  int fd = openat(directory, name, O_RDONLY | O_DIRECTORY | O_CLOEXEC);
  if (fd < 0)
    return NULL;
  DIR *dir = fdopendir(fd);
  if (!dir)
    close(fd);
  return dir;
}

static bool device_card_has_display_on(int drm_fd, const char *card_name) {
  DIR *card = device_open_sysfs_directory(drm_fd, card_name);
  if (!card)
    return false;
  int card_fd = dirfd(card);

  size_t card_name_len = strlen(card_name);
  bool on = false;
  struct dirent *entry;
  while (!on && (entry = readdir(card))) {
    if (strncmp(entry->d_name, card_name, card_name_len) || entry->d_name[card_name_len] != '-')
      continue;
    int connector = openat(card_fd, entry->d_name, O_RDONLY | O_DIRECTORY | O_CLOEXEC);
    if (connector < 0)
      continue;
    char value[16];
    on = device_sysfs_read_line(connector, "enabled", value, sizeof(value)) && !strcmp(value, "enabled") &&
         device_sysfs_read_line(connector, "dpms", value, sizeof(value)) && !strcmp(value, "On");
    close(connector);
  }
  closedir(card);
  return on;
}

bool device_pm_display_on(int device_directory) {
  DIR *drm = device_open_sysfs_directory(device_directory, "drm");
  if (!drm)
    return false;
  bool on = false;
  struct dirent *entry;
  while (!on && (entry = readdir(drm))) {
    const char *name = entry->d_name;
    if (!strncmp(name, "card", 4) && name[4] && !name[4 + strspn(name + 4, "0123456789")])
      on = device_card_has_display_on(dirfd(drm), name);
  }
  closedir(drm);
  return on;
}

// The tests replace the second read of the state, to suspend the device in between
#ifndef DEVICE_PM_RECHECK_STATE
#define DEVICE_PM_RECHECK_STATE device_pm_read_state
#endif

static struct device_pm_policy device_pm_policy = {true, DEVICE_PM_DEFAULT_HOLD_S};

void device_pm_set_policy(struct device_pm_policy policy) {
  if (policy.hold_s < DEVICE_PM_MIN_HOLD_S)
    policy.hold_s = DEVICE_PM_MIN_HOLD_S;
  if (policy.hold_s > DEVICE_PM_MAX_HOLD_S)
    policy.hold_s = DEVICE_PM_MAX_HOLD_S;
  device_pm_policy = policy;
}

struct device_pm_policy device_pm_get_policy(void) { return device_pm_policy; }

static void device_pm_reset(struct device_pm_pacing *pacing) {
  pacing->started = false;
  pacing->busy_holds = false;
  pacing->awake_holds = false;
}

// Busy processes keep the device awake: their submissions restart the
// autosuspend delay, and the driver does not suspend with work in flight. Work
// often comes in bursts, so the device is read at every refresh until the hold
// of the policy passed since the last work seen. The driver also keeps the
// device awake while a display is on. Anything else keeping the device awake
// (the work of processes nvtop cannot see, a blanked display that recent kernels
// do not suspend with, another program reading the device) shows as a device
// still active after a quiet period: the device is then read at every refresh
// for the hold, before nvtop is quiet again to check.
//
// A runtime status that cannot be read, or that tells runtime PM is not running
// ("unsupported", or "error" after a failed transition, which stops runtime PM
// of the device), is read as a device that cannot suspend: pausing would not
// let it suspend.
enum device_pm_decision device_pm_pace(struct device_pm_pacing *pacing, int device_directory, nvtop_time now,
                                       unsigned hints, enum device_pm_state *state) {
  struct device_pm_status pm = device_pm_read_status(device_directory);
  *state = pm.state;
  // Discovery woke the device when nvtop started: it is read for the hold, as
  // a busy one, so that the first refreshes and snapshots are complete. One
  // asleep then is left asleep.
  bool starting = !pacing->past_start;
  pacing->past_start = true;
  if (pm.state != device_pm_active) {
    device_pm_reset(pacing);
    return device_pm_asleep;
  }
  if ((hints & device_pm_busy) || starting) {
    pacing->busy_holds = true;
    pacing->last_busy = now;
  }
  if (!device_pm_policy.let_sleep || !pm.can_suspend || !pacing->started || (hints & device_pm_busy))
    return device_pm_read;
  uint64_t hold_ns = device_pm_policy.hold_s * UINT64_C(1000000000);
  if (pacing->busy_holds) {
    if (nvtop_difftime_u64(pacing->last_busy, now) < hold_ns)
      return device_pm_read;
    pacing->busy_holds = false;
  }
  if (pacing->awake_holds) {
    if (nvtop_difftime_u64(pacing->awake_holds_since, now) < hold_ns)
      return device_pm_read;
    pacing->awake_holds = false;
  }
  if ((hints & device_pm_need_sample) || device_pm_display_on(device_directory))
    return device_pm_read;

  uint64_t quiet_ns = ((uint64_t)pm.delay_ms + pm.delay_ms / 4 + 200) * UINT64_C(1000000);
  if (nvtop_difftime_u64(pacing->last_read, now) < quiet_ns)
    return device_pm_pause;
  // The device had the time to suspend: it may just be doing so
  *state = DEVICE_PM_RECHECK_STATE(device_directory);
  if (*state != device_pm_active) {
    device_pm_reset(pacing);
    return device_pm_asleep;
  }
  pacing->awake_holds = true;
  pacing->awake_holds_since = now;
  return device_pm_read;
}

void device_pm_record_access(struct device_pm_pacing *pacing, nvtop_time now) {
  pacing->started = true;
  pacing->last_read = now;
}
