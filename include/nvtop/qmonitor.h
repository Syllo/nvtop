/* SPDX-License-Identifier: GPL-3.0-or-later */
#ifndef NVTOP_QMONITOR_H
#define NVTOP_QMONITOR_H

#include <stdbool.h>

#define NVTOP_QMONITOR_ABI_VERSION 1u
#ifdef NVTOP_QMONITOR_BUILDING_MODULE
#define NVTOP_QMONITOR_EXPORT __attribute__((visibility("default")))
#else
#define NVTOP_QMONITOR_EXPORT
#endif

#ifdef __cplusplus
extern "C" {
#endif

struct nvtop_qmonitor;
struct nvtop_qmonitor_sample {
  unsigned hvx_percent;
  unsigned hmx_percent;
  bool hvx_valid;
  bool hmx_valid;
};

/* Creation starts an SDK worker without waiting for it. The first read may
 * wait for a complete sample until three seconds after creation; subsequent
 * reads return immediately. Missing or stale counters remain invalid,
 * including when the server disappears after startup. */
NVTOP_QMONITOR_EXPORT struct nvtop_qmonitor *nvtop_qmonitor_create(const char *pci_address);
NVTOP_QMONITOR_EXPORT void nvtop_qmonitor_read(struct nvtop_qmonitor *monitor, struct nvtop_qmonitor_sample *sample);
NVTOP_QMONITOR_EXPORT void nvtop_qmonitor_destroy(struct nvtop_qmonitor *monitor);

/* Exported by the module. The C loader checks this before using its handles
 * or sample layout. Zero means that the SDK runtime is incompatible.
 *
 * The C++ bridge is SDK-linked; nvtop loads only these C symbols with dlopen
 * and dlsym. Rebuild the module after SDK/Protobuf upgrades: generated C++ code
 * and runtime versions must match, and Protobuf provides no stable C++ ABI.
 * Our ABI and native SDK major/minor checks cannot validate every SDK patch.
 * Keep the module loaded until all callback resources and workers are gone. */
NVTOP_QMONITOR_EXPORT unsigned nvtop_qmonitor_abi_version(void);

#ifdef __cplusplus
}
#endif
#endif
