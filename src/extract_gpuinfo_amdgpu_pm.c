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

#include "nvtop/extract_gpuinfo_amdgpu_pm.h"

#include <ctype.h>
#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

bool amdgpu_read_sysfs_line(int directory, const char *attribute, char *value, size_t capacity) {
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
static struct amdgpu_pm_status amdgpu_read_pm_status(int device_directory) {
  const struct amdgpu_pm_status always_active = {amdgpu_pm_active, false, 0};
  char value[32];
  if (!amdgpu_read_sysfs_line(device_directory, "power/runtime_status", value, sizeof(value)))
    return always_active;
  struct amdgpu_pm_status status = {amdgpu_pm_active, true, 5000};
  if (!strcmp(value, "suspended"))
    status.state = amdgpu_pm_suspended;
  else if (!strcmp(value, "suspending"))
    status.state = amdgpu_pm_suspending;
  else if (!strcmp(value, "resuming"))
    status.state = amdgpu_pm_resuming;
  else if (strcmp(value, "active")) // "unsupported", or "error" after a failed transition
    return always_active;
  return status;
}

enum amdgpu_pm_state amdgpu_read_pm_state(int device_directory) {
  return amdgpu_read_pm_status(device_directory).state;
}

struct amdgpu_pm_status amdgpu_read_runtime_pm(int device_directory) {
  struct amdgpu_pm_status status = amdgpu_read_pm_status(device_directory);
  if (status.state != amdgpu_pm_active || !status.can_suspend)
    return status;

  char value[32];
  if (amdgpu_read_sysfs_line(device_directory, "power/control", value, sizeof(value)) && !strcmp(value, "on"))
    status.can_suspend = false;
  else if (amdgpu_read_sysfs_line(device_directory, "power/autosuspend_delay_ms", value, sizeof(value))) {
    char *end;
    errno = 0;
    long delay = strtol(value, &end, 10);
    if (!errno && end != value && !*end) {
      if (delay < 0)
        status.can_suspend = false;
      else if ((unsigned long)delay <= UINT_MAX)
        status.delay_ms = (unsigned)delay;
    }
  }
  return status;
}

enum amdgpu_displays {
  amdgpu_display_connected = 1,
  amdgpu_display_on = 2,
};

static DIR *amdgpu_open_sysfs_directory(int directory, const char *name) {
  int fd = openat(directory, name, O_RDONLY | O_DIRECTORY | O_CLOEXEC);
  if (fd < 0)
    return NULL;
  DIR *dir = fdopendir(fd);
  if (!dir)
    close(fd);
  return dir;
}

static unsigned amdgpu_card_displays(int drm_fd, const char *card_name) {
  DIR *card = amdgpu_open_sysfs_directory(drm_fd, card_name);
  if (!card)
    return 0;
  int card_fd = dirfd(card);

  size_t card_name_len = strlen(card_name);
  unsigned displays = 0;
  struct dirent *entry;
  while (!(displays & amdgpu_display_on) && (entry = readdir(card))) {
    if (strncmp(entry->d_name, card_name, card_name_len) || entry->d_name[card_name_len] != '-')
      continue;
    int connector = openat(card_fd, entry->d_name, O_RDONLY | O_DIRECTORY | O_CLOEXEC);
    if (connector < 0)
      continue;
    char value[16];
    if (amdgpu_read_sysfs_line(connector, "status", value, sizeof(value)) && !strcmp(value, "connected"))
      displays |= amdgpu_display_connected;
    if (amdgpu_read_sysfs_line(connector, "enabled", value, sizeof(value)) && !strcmp(value, "enabled") &&
        amdgpu_read_sysfs_line(connector, "dpms", value, sizeof(value)) && !strcmp(value, "On"))
      displays |= amdgpu_display_on;
    close(connector);
  }
  closedir(card);
  return displays;
}

static unsigned amdgpu_displays(int device_directory) {
  DIR *drm = amdgpu_open_sysfs_directory(device_directory, "drm");
  if (!drm)
    return 0;
  unsigned displays = 0;
  struct dirent *entry;
  while (!(displays & amdgpu_display_on) && (entry = readdir(drm))) {
    const char *name = entry->d_name;
    if (!strncmp(name, "card", 4) && name[4] && !name[4 + strspn(name + 4, "0123456789")])
      displays |= amdgpu_card_displays(dirfd(drm), name);
  }
  closedir(drm);
  return displays;
}

// The driver keeps the device awake while a display is on. Recent kernels also
// keep it awake while a display is connected, even blanked, which older kernels
// do not: a connected display only counts once the device stayed awake with it
// through a quiet period, and is checked again after AMDGPU_PM_HOLD_NS.
// Busy processes keep the device awake too: their submissions restart the
// autosuspend delay, and the driver does not suspend with work in flight. Work
// often comes in bursts, so the device is read at every refresh until
// AMDGPU_PM_HOLD_NS after the last work seen.
bool amdgpu_pm_read_due(struct amdgpu_pm_pacing *pacing, int device_directory, nvtop_time now, bool in_use,
                        bool read_when_quiet, enum amdgpu_pm_state *state) {
  struct amdgpu_pm_status pm = amdgpu_read_runtime_pm(device_directory);
  *state = pm.state;
  if (pm.state != amdgpu_pm_active) {
    pacing->started = false;
    pacing->busy_holds = false;
    pacing->display_holds = false;
    return false;
  }
  if (!pm.can_suspend)
    return true;
  if (!pacing->started) {
    pacing->started = true;
    pacing->last_read = now;
    if (read_when_quiet)
      return true;
  }
  if (in_use) {
    pacing->busy_holds = true;
    pacing->last_busy = now;
    return true;
  }
  if (pacing->busy_holds) {
    if (nvtop_difftime_u64(pacing->last_busy, now) < AMDGPU_PM_HOLD_NS)
      return true;
    pacing->busy_holds = false;
  }
  unsigned displays = amdgpu_displays(device_directory);
  if (displays & amdgpu_display_on)
    return true;
  if (pacing->display_holds) {
    if ((displays & amdgpu_display_connected) &&
        nvtop_difftime_u64(pacing->display_holds_since, now) < AMDGPU_PM_HOLD_NS)
      return true;
    pacing->display_holds = false;
  }

  uint64_t quiet_ns = ((uint64_t)pm.delay_ms + pm.delay_ms / 4 + 200) * UINT64_C(1000000);
  if (nvtop_difftime_u64(pacing->last_read, now) < quiet_ns)
    return false;
  // The device had the time to suspend: it may just be doing so
  *state = amdgpu_read_pm_state(device_directory);
  if (*state != amdgpu_pm_active) {
    pacing->started = false;
    return false;
  }
  if (displays & amdgpu_display_connected) {
    pacing->display_holds = true;
    pacing->display_holds_since = now;
    return true;
  }
  return read_when_quiet;
}

void amdgpu_pm_record_read(struct amdgpu_pm_pacing *pacing, nvtop_time now) {
  pacing->started = true;
  pacing->last_read = now;
}
