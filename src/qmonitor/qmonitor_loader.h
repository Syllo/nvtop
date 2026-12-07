/* SPDX-License-Identifier: GPL-3.0-or-later */
#ifndef NVTOP_QMONITOR_LOADER_H
#define NVTOP_QMONITOR_LOADER_H
#include "nvtop/qmonitor.h"

/* An explicit module path lets loader tests use fixtures without an SDK. */
struct nvtop_qmonitor *nvtop_qmonitor_create_from_module(const char *pci_address, const char *module_path);
#endif
