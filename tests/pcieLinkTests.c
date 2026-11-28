/* SPDX-License-Identifier: GPL-3.0-or-later */

/* The PCIe link lookup, checked on the PCI devices of the machine running the tests against the sysfs files of the
 * devices on their path to the host. */
#include "nvtop/device_discovery.h"

#include <dirent.h>
#include <limits.h>
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define SKIP_RETURN_CODE 77
#define PCI_DEVICES "/sys/bus/pci/devices"

static bool read_link_file(const char *dir, const char *attr, unsigned *value) {
  char path[PATH_MAX];
  int length = snprintf(path, sizeof(path), "%s/%s", dir, attr);
  if (length < 0 || (size_t)length >= sizeof(path))
    return false;
  FILE *file = fopen(path, "r");
  if (!file)
    return false;
  bool ok = fscanf(file, "%u", value) == 1 && *value > 0;
  fclose(file);
  return ok;
}

static bool is_bridge(const char *dir) {
  char path[PATH_MAX];
  int length = snprintf(path, sizeof(path), "%s/class", dir);
  if (length < 0 || (size_t)length >= sizeof(path))
    return false;
  FILE *file = fopen(path, "r");
  if (!file)
    return false;
  unsigned pci_class;
  bool bridge = fscanf(file, "%x", &pci_class) == 1 && (pci_class >> 16) == 0x06;
  fclose(file);
  return bridge;
}

// The slowest link of the bridges above the device, and of the device itself if it is a bridge, up to /sys/devices,
// read directly from the files
static bool expected_link(const char *device_dir, const char *speed_attr, const char *width_attr,
                          nvtop_pcie_link *link) {
  static const char devices_root[] = "/sys/devices/";
  char dir[PATH_MAX];
  if (!realpath(device_dir, dir))
    return false;
  bool found = false, skip = !is_bridge(dir);
  link->speed = UINT_MAX;
  link->width = UINT_MAX;
  while (!strncmp(dir, devices_root, sizeof(devices_root) - 1)) {
    unsigned speed, width;
    if (!skip && read_link_file(dir, speed_attr, &speed) && read_link_file(dir, width_attr, &width)) {
      link->speed = speed < link->speed ? speed : link->speed;
      link->width = width < link->width ? width : link->width;
      found = true;
    }
    skip = false;
    *strrchr(dir, '/') = '\0'; // Found, as dir starts with devices_root
  }
  return found;
}

int main(void) {
  DIR *devices = opendir(PCI_DEVICES);
  if (!devices) {
    fprintf(stderr, "No %s, skipping\n", PCI_DEVICES);
    return SKIP_RETURN_CODE;
  }
  unsigned checked = 0, skipped = 0, failures = 0;
  struct dirent *entry;
  while ((entry = readdir(devices))) {
    if (entry->d_name[0] == '.')
      continue;
    char device_dir[PATH_MAX];
    snprintf(device_dir, sizeof(device_dir), "%s/%s", PCI_DEVICES, entry->d_name);
    nvtop_device *device;
    // Sandboxes can expose a partial sysfs, which the device discovery library cannot open
    if (nvtop_device_new_from_syspath(&device, device_dir) < 0) {
      fprintf(stderr, "%s: cannot open the device, skipped\n", entry->d_name);
      skipped++;
      continue;
    }
    nvtop_pcie_link max, current, expected;
    bool max_found = nvtop_device_maximum_pcie_link(device, &max) >= 0;
    bool current_found = nvtop_device_current_pcie_link(device, &current) >= 0;
    nvtop_device_unref(device);

    // The maximum link does not change: it must match exactly. The values are not checked against the PCIe ones,
    // as some devices report odd ones.
    bool expected_found = expected_link(device_dir, "max_link_speed", "max_link_width", &expected);
    if (max_found != expected_found || (max_found && (max.speed != expected.speed || max.width != expected.width))) {
      fprintf(stderr, "%s: maximum link %s %u GT/s x%u, expected %s %u GT/s x%u\n", entry->d_name,
              max_found ? "found" : "not found", max.speed, max.width, expected_found ? "found" : "not found",
              expected.speed, expected.width);
      failures++;
    }
    // The current link follows the power management of the link, so only its presence is checked
    expected_found = expected_link(device_dir, "current_link_speed", "current_link_width", &expected);
    if (current_found != expected_found) {
      fprintf(stderr, "%s: current link %s %u GT/s x%u, expected %s\n", entry->d_name,
              current_found ? "found" : "not found", current.speed, current.width,
              expected_found ? "found" : "not found");
      failures++;
    }
    checked++;
  }
  closedir(devices);
  printf("%u PCI devices checked, %u skipped, %u failures\n", checked, skipped, failures);
  if (!checked)
    return SKIP_RETURN_CODE;
  return failures ? EXIT_FAILURE : EXIT_SUCCESS;
}
