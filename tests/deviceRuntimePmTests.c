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

/* The runtime PM pacing shared by the backends, on a sysfs tree written by the tests */
#include "nvtop/device_runtime_pm.h"

#include <fcntl.h>
#include <ftw.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>

// Suspends the device right before device_pm_pace reads its state again
static int suspend_on_recheck = -1;
static enum device_pm_state recheck_state(int device_directory);
#define DEVICE_PM_RECHECK_STATE recheck_state
#include "../src/device_runtime_pm.c"

#define CHECK(condition)                                                                                               \
  do {                                                                                                                 \
    if (!(condition)) {                                                                                                \
      fprintf(stderr, "%s:%d: %s\n", __FILE__, __LINE__, #condition);                                                  \
      return false;                                                                                                    \
    }                                                                                                                  \
  } while (0)

static bool write_attribute(int directory, const char *attribute, const char *value) {
  int fd = openat(directory, attribute, O_WRONLY | O_CREAT | O_TRUNC | O_CLOEXEC, 0600);
  if (fd < 0)
    return false;
  size_t length = strlen(value);
  bool ok = write(fd, value, length) == (ssize_t)length;
  close(fd);
  return ok;
}

static int remove_entry(const char *path, const struct stat *st, int flag, struct FTW *ftw) {
  (void)st;
  (void)flag;
  (void)ftw;
  return remove(path);
}

struct fixture {
  char root[sizeof("/tmp/nvtop-device-pm-XXXXXX")];
  int directory;
  struct device_pm_pacing pacing;
};

// An awake device that can suspend after 1000 ms: quiet periods of 1.45 s
static bool fixture_init(struct fixture *fixture) {
  strcpy(fixture->root, "/tmp/nvtop-device-pm-XXXXXX");
  CHECK(mkdtemp(fixture->root));
  fixture->directory = open(fixture->root, O_RDONLY | O_DIRECTORY | O_CLOEXEC);
  CHECK(fixture->directory >= 0);
  CHECK(mkdirat(fixture->directory, "power", 0700) == 0);
  CHECK(write_attribute(fixture->directory, "power/runtime_status", "active\n"));
  CHECK(write_attribute(fixture->directory, "power/control", "auto\n"));
  CHECK(write_attribute(fixture->directory, "power/autosuspend_delay_ms", "1000\n"));
  // Past the hold at the start of nvtop (see startup_hold)
  fixture->pacing = (struct device_pm_pacing){.past_start = true};
  device_pm_set_policy((struct device_pm_policy){true, DEVICE_PM_DEFAULT_HOLD_S});
  return true;
}

static void fixture_finish(struct fixture *fixture) {
  close(fixture->directory);
  nftw(fixture->root, remove_entry, 16, FTW_DEPTH | FTW_PHYS);
}

static nvtop_time at(long seconds, long milliseconds) {
  nvtop_time time = {0};
  time.tv_sec = seconds;
  time.tv_nsec = milliseconds * 1000000L;
  return time;
}

// Reads the device as a backend does: records the access after each read
static enum device_pm_decision pace(struct fixture *fixture, nvtop_time now, unsigned hints) {
  enum device_pm_state state;
  enum device_pm_decision decision = device_pm_pace(&fixture->pacing, fixture->directory, now, hints, &state);
  if (decision == device_pm_read)
    device_pm_record_access(&fixture->pacing, now);
  return decision;
}

static bool default_policy(void) {
  struct device_pm_policy policy = device_pm_get_policy();
  CHECK(policy.let_sleep && policy.hold_s == 30);
  device_pm_set_policy((struct device_pm_policy){true, 1});
  CHECK(device_pm_get_policy().hold_s == DEVICE_PM_MIN_HOLD_S);
  device_pm_set_policy((struct device_pm_policy){true, 100000});
  CHECK(device_pm_get_policy().hold_s == DEVICE_PM_MAX_HOLD_S);
  return true;
}

// Read once, then left alone until it could suspend
static bool idle_pause(void) {
  struct fixture fixture;
  CHECK(fixture_init(&fixture));
  CHECK(pace(&fixture, at(0, 0), 0) == device_pm_read);
  CHECK(pace(&fixture, at(0, 500), 0) == device_pm_pause);
  CHECK(pace(&fixture, at(1, 400), 0) == device_pm_pause);
  // It suspended
  CHECK(write_attribute(fixture.directory, "power/runtime_status", "suspended\n"));
  enum device_pm_state state;
  CHECK(device_pm_pace(&fixture.pacing, fixture.directory, at(1, 500), 0, &state) == device_pm_asleep);
  CHECK(state == device_pm_suspended && !fixture.pacing.started);
  CHECK(write_attribute(fixture.directory, "power/runtime_status", "suspending\n"));
  CHECK(pace(&fixture, at(1, 600), 0) == device_pm_asleep);
  CHECK(write_attribute(fixture.directory, "power/runtime_status", "resuming\n"));
  CHECK(pace(&fixture, at(1, 700), 0) == device_pm_asleep);
  // Woken by someone else: read at once
  CHECK(write_attribute(fixture.directory, "power/runtime_status", "active\n"));
  CHECK(pace(&fixture, at(5, 0), 0) == device_pm_read);
  CHECK(pace(&fixture, at(5, 100), 0) == device_pm_pause);
  fixture_finish(&fixture);
  return true;
}

// Read at every refresh while in use, and for the hold after the last activity
static bool busy_hold(void) {
  struct fixture fixture;
  CHECK(fixture_init(&fixture));
  CHECK(pace(&fixture, at(0, 0), 0) == device_pm_read);
  CHECK(pace(&fixture, at(0, 100), device_pm_busy) == device_pm_read);
  CHECK(pace(&fixture, at(10, 0), device_pm_busy) == device_pm_read);
  CHECK(pace(&fixture, at(20, 0), 0) == device_pm_read);
  CHECK(pace(&fixture, at(39, 900), 0) == device_pm_read);
  // 30 s after the last activity
  CHECK(pace(&fixture, at(40, 0), 0) == device_pm_pause);
  CHECK(!fixture.pacing.busy_holds);
  fixture_finish(&fixture);
  return true;
}

// Still awake after a quiet period: something else keeps it awake, read it for the hold, then check again
static bool awake_hold(void) {
  struct fixture fixture;
  CHECK(fixture_init(&fixture));
  CHECK(pace(&fixture, at(0, 0), 0) == device_pm_read);
  CHECK(pace(&fixture, at(1, 400), 0) == device_pm_pause);
  CHECK(pace(&fixture, at(1, 450), 0) == device_pm_read);
  CHECK(fixture.pacing.awake_holds);
  CHECK(pace(&fixture, at(31, 400), 0) == device_pm_read);
  CHECK(pace(&fixture, at(31, 450), 0) == device_pm_pause);
  CHECK(!fixture.pacing.awake_holds);
  CHECK(pace(&fixture, at(32, 800), 0) == device_pm_pause);
  CHECK(pace(&fixture, at(32, 850), 0) == device_pm_read);
  CHECK(fixture.pacing.awake_holds);
  fixture_finish(&fixture);
  return true;
}

// A sample the backend needs does not start a hold
static bool need_sample(void) {
  struct fixture fixture;
  CHECK(fixture_init(&fixture));
  CHECK(pace(&fixture, at(0, 0), 0) == device_pm_read);
  CHECK(pace(&fixture, at(0, 100), device_pm_need_sample) == device_pm_read);
  CHECK(!fixture.pacing.busy_holds && !fixture.pacing.awake_holds);
  CHECK(pace(&fixture, at(0, 200), 0) == device_pm_pause);
  fixture_finish(&fixture);
  return true;
}

// A display that is on keeps the device awake
static bool display_on(void) {
  struct fixture fixture;
  CHECK(fixture_init(&fixture));
  int directory = fixture.directory;
  CHECK(mkdirat(directory, "drm", 0700) == 0);
  CHECK(mkdirat(directory, "drm/card1", 0700) == 0);
  CHECK(mkdirat(directory, "drm/card1/card1-DP-1", 0700) == 0);
  CHECK(write_attribute(directory, "drm/card1/card1-DP-1/enabled", "enabled\n"));
  CHECK(write_attribute(directory, "drm/card1/card1-DP-1/dpms", "Off\n"));
  CHECK(!device_pm_display_on(directory));
  CHECK(pace(&fixture, at(0, 0), 0) == device_pm_read);
  CHECK(pace(&fixture, at(0, 100), 0) == device_pm_pause);
  CHECK(write_attribute(directory, "drm/card1/card1-DP-1/dpms", "On\n"));
  CHECK(device_pm_display_on(directory));
  CHECK(pace(&fixture, at(0, 200), 0) == device_pm_read);
  CHECK(write_attribute(directory, "drm/card1/card1-DP-1/enabled", "disabled\n"));
  CHECK(!device_pm_display_on(directory));
  // Not the connectors of another card, nor the render node
  CHECK(mkdirat(directory, "drm/renderD128", 0700) == 0);
  CHECK(mkdirat(directory, "drm/card1/card2-DP-1", 0700) == 0);
  CHECK(write_attribute(directory, "drm/card1/card2-DP-1/enabled", "enabled\n"));
  CHECK(write_attribute(directory, "drm/card1/card2-DP-1/dpms", "On\n"));
  CHECK(!device_pm_display_on(directory));
  fixture_finish(&fixture);
  return true;
}

// Read at every refresh when the device cannot suspend, or its runtime PM cannot be followed
static bool cannot_suspend(void) {
  const char *const settings[][2] = {{"power/control", "on\n"},
                                     {"power/autosuspend_delay_ms", "-1\n"},
                                     {"power/autosuspend_delay_ms", "1000tail\n"},
                                     {"power/autosuspend_delay_ms", "4294967296\n"},
                                     {"power/control", "invalid\n"},
                                     {"power/runtime_status", "error\n"},
                                     {"power/runtime_status", "unsupported\n"}};
  for (unsigned i = 0; i < sizeof(settings) / sizeof(*settings); ++i) {
    struct fixture fixture;
    CHECK(fixture_init(&fixture));
    CHECK(write_attribute(fixture.directory, settings[i][0], settings[i][1]));
    CHECK(pace(&fixture, at(0, 0), 0) == device_pm_read);
    CHECK(pace(&fixture, at(0, 100), 0) == device_pm_read);
    fixture_finish(&fixture);
  }
  const char *const files[] = {"power/runtime_status", "power/control", "power/autosuspend_delay_ms"};
  for (unsigned i = 0; i < sizeof(files) / sizeof(*files); ++i) {
    struct fixture fixture;
    CHECK(fixture_init(&fixture));
    CHECK(unlinkat(fixture.directory, files[i], 0) == 0);
    CHECK(pace(&fixture, at(0, 0), 0) == device_pm_read);
    CHECK(pace(&fixture, at(0, 100), 0) == device_pm_read);
    fixture_finish(&fixture);
  }
  struct device_pm_pacing pacing = {0};
  enum device_pm_state state;
  CHECK(device_pm_pace(&pacing, -1, at(0, 0), 0, &state) == device_pm_read && state == device_pm_active);
  return true;
}

// Without letting devices sleep, an awake device is read at every refresh, and a sleeping one is left alone
static bool sleep_disabled(void) {
  struct fixture fixture;
  CHECK(fixture_init(&fixture));
  device_pm_set_policy((struct device_pm_policy){false, DEVICE_PM_DEFAULT_HOLD_S});
  CHECK(pace(&fixture, at(0, 0), 0) == device_pm_read);
  CHECK(pace(&fixture, at(0, 100), 0) == device_pm_read);
  CHECK(pace(&fixture, at(5, 0), 0) == device_pm_read);
  CHECK(write_attribute(fixture.directory, "power/runtime_status", "suspended\n"));
  CHECK(pace(&fixture, at(5, 100), 0) == device_pm_asleep);
  fixture_finish(&fixture);
  return true;
}

// The hold follows the policy
static bool hold_policy(void) {
  struct fixture fixture;
  CHECK(fixture_init(&fixture));
  device_pm_set_policy((struct device_pm_policy){true, 10});
  CHECK(pace(&fixture, at(0, 0), device_pm_busy) == device_pm_read);
  CHECK(pace(&fixture, at(9, 900), 0) == device_pm_read);
  CHECK(pace(&fixture, at(10, 0), 0) == device_pm_pause);
  fixture_finish(&fixture);
  return true;
}

static enum device_pm_state recheck_state(int device_directory) {
  if (suspend_on_recheck >= 0) {
    write_attribute(suspend_on_recheck, "power/runtime_status", "suspended\n");
    suspend_on_recheck = -1;
  }
  return device_pm_read_state(device_directory);
}

// After a quiet period, the device can be found suspending or suspended only
// once device_pm_pace checked it was awake: it is then left asleep, without a hold
static bool suspended_after_quiet_period(void) {
  struct fixture fixture;
  CHECK(fixture_init(&fixture));
  CHECK(pace(&fixture, at(0, 0), 0) == device_pm_read);
  CHECK(pace(&fixture, at(1, 0), 0) == device_pm_pause);
  suspend_on_recheck = fixture.directory;
  enum device_pm_state state;
  CHECK(device_pm_pace(&fixture.pacing, fixture.directory, at(1, 500), 0, &state) == device_pm_asleep);
  CHECK(suspend_on_recheck < 0 && state == device_pm_suspended);
  CHECK(!fixture.pacing.started && !fixture.pacing.awake_holds);
  fixture_finish(&fixture);
  return true;
}

// Discovery woke the devices when nvtop started: an awake one is read for the
// hold, then paced. One asleep is left asleep, and paced from its first read.
static bool startup_hold(void) {
  struct fixture fixture;
  CHECK(fixture_init(&fixture));
  fixture.pacing = (struct device_pm_pacing){0};
  CHECK(pace(&fixture, at(0, 0), 0) == device_pm_read);
  CHECK(fixture.pacing.busy_holds);
  CHECK(pace(&fixture, at(0, 100), 0) == device_pm_read);
  CHECK(pace(&fixture, at(29, 900), 0) == device_pm_read);
  CHECK(pace(&fixture, at(30, 100), 0) == device_pm_pause);

  fixture.pacing = (struct device_pm_pacing){0};
  CHECK(write_attribute(fixture.directory, "power/runtime_status", "suspended\n"));
  CHECK(pace(&fixture, at(40, 0), 0) == device_pm_asleep);
  CHECK(write_attribute(fixture.directory, "power/runtime_status", "active\n"));
  CHECK(pace(&fixture, at(50, 0), 0) == device_pm_read);
  CHECK(pace(&fixture, at(50, 100), 0) == device_pm_pause && !fixture.pacing.busy_holds);
  fixture_finish(&fixture);
  return true;
}

int main(int argc, char **argv) {
  const struct {
    const char *name;
    bool (*run)(void);
  } tests[] = {
      {"default_policy", default_policy}, {"idle_pause", idle_pause},
      {"busy_hold", busy_hold},           {"awake_hold", awake_hold},
      {"need_sample", need_sample},       {"display_on", display_on},
      {"cannot_suspend", cannot_suspend}, {"sleep_disabled", sleep_disabled},
      {"hold_policy", hold_policy},       {"suspended_after_quiet_period", suspended_after_quiet_period},
      {"startup_hold", startup_hold},
  };
  for (unsigned i = 0; argc == 2 && i < sizeof(tests) / sizeof(*tests); ++i)
    if (!strcmp(argv[1], tests[i].name))
      return tests[i].run() ? EXIT_SUCCESS : EXIT_FAILURE;
  fprintf(stderr, "Usage: %s TEST\n", argv[0]);
  return EXIT_FAILURE;
}
