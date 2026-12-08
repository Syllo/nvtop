/* SPDX-License-Identifier: GPL-3.0-or-later */
#include "nvtop/qmonitor.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

struct nvtop_qmonitor {
  unsigned value;
};

/* Mark lifecycle events without using a SDK, driver, or service. */
static void record(char event) {
  const char *path = getenv("NVTOP_QMONITOR_TEST_LOG");
  if (!path)
    return;
  FILE *log = fopen(path, "a");
  if (log) {
    fputc(event, log);
    fclose(log);
  }
}

__attribute__((constructor)) static void loaded(void) { record('L'); }
__attribute__((destructor)) static void unloaded(void) { record('U'); }

unsigned nvtop_qmonitor_abi_version(void) {
#ifdef QMONITOR_STUB_BAD_ABI
  return NVTOP_QMONITOR_ABI_VERSION + 1;
#else
  return NVTOP_QMONITOR_ABI_VERSION;
#endif
}

#ifdef QMONITOR_STUB_DEPENDENCY
extern unsigned nvtop_qmonitor_stub_value(void);
#endif

struct nvtop_qmonitor *nvtop_qmonitor_create(const char *pci_address) {
  record('C');
  if (!strcmp(pci_address, "create-fails"))
    return NULL;
  struct nvtop_qmonitor *monitor = malloc(sizeof(*monitor));
  if (monitor) {
#ifdef QMONITOR_STUB_DEPENDENCY
    monitor->value = nvtop_qmonitor_stub_value();
#else
    monitor->value = 41;
#endif
  }
  return monitor;
}

#ifndef QMONITOR_STUB_MISSING_READ
void nvtop_qmonitor_read(struct nvtop_qmonitor *monitor, struct nvtop_qmonitor_sample *sample) {
  record('R');
  *sample = (struct nvtop_qmonitor_sample){
      .hvx_percent = monitor->value, .hmx_percent = 73, .hvx_valid = true, .hmx_valid = true};
}
#endif

void nvtop_qmonitor_destroy(struct nvtop_qmonitor *monitor) {
  record('D');
  free(monitor);
}
