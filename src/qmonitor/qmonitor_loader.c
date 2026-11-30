/* SPDX-License-Identifier: GPL-3.0-or-later */
#include "qmonitor_loader.h"

#include <dlfcn.h>
#include <stdlib.h>

/* Each handle retains its own dlopen reference. The last module reference
 * is released only after the C++ component has joined all SDK workers. */
struct nvtop_qmonitor {
  void *library;
  struct nvtop_qmonitor *context;
  void (*read)(struct nvtop_qmonitor *, struct nvtop_qmonitor_sample *);
  void (*destroy)(struct nvtop_qmonitor *);
};

struct nvtop_qmonitor *nvtop_qmonitor_create_from_module(const char *pci_address, const char *module_path) {
  if (!pci_address || !module_path)
    return NULL;
  void *library = dlopen(module_path, RTLD_NOW | RTLD_LOCAL);
  if (!library)
    return NULL;
  unsigned (*abi_version)(void) = dlsym(library, "nvtop_qmonitor_abi_version");
  struct nvtop_qmonitor *(*create)(const char *) = dlsym(library, "nvtop_qmonitor_create");
  void (*read)(struct nvtop_qmonitor *, struct nvtop_qmonitor_sample *) = dlsym(library, "nvtop_qmonitor_read");
  void (*destroy)(struct nvtop_qmonitor *) = dlsym(library, "nvtop_qmonitor_destroy");
  if (!abi_version || !create || !read || !destroy || abi_version() != NVTOP_QMONITOR_ABI_VERSION) {
    dlclose(library);
    return NULL;
  }
  struct nvtop_qmonitor *monitor = malloc(sizeof(*monitor));
  if (!monitor) {
    dlclose(library);
    return NULL;
  }
  monitor->context = create(pci_address);
  if (!monitor->context) {
    free(monitor);
    dlclose(library);
    return NULL;
  }
  monitor->library = library;
  monitor->read = read;
  monitor->destroy = destroy;
  return monitor;
}

struct nvtop_qmonitor *nvtop_qmonitor_create(const char *pci_address) {
  struct nvtop_qmonitor *monitor = nvtop_qmonitor_create_from_module(pci_address, "libnvtop_qmonitor.so");
#ifdef NVTOP_QMONITOR_DIR
  if (!monitor)
    monitor = nvtop_qmonitor_create_from_module(pci_address, NVTOP_QMONITOR_DIR "/libnvtop_qmonitor.so");
#endif
  return monitor;
}

void nvtop_qmonitor_read(struct nvtop_qmonitor *monitor, struct nvtop_qmonitor_sample *sample) {
  if (!sample)
    return;
  *sample = (struct nvtop_qmonitor_sample){0};
  if (monitor)
    monitor->read(monitor->context, sample);
}

void nvtop_qmonitor_destroy(struct nvtop_qmonitor *monitor) {
  if (!monitor)
    return;
  monitor->destroy(monitor->context);
  dlclose(monitor->library);
  free(monitor);
}
