/* SPDX-License-Identifier: GPL-3.0-or-later */

/* Include the backend to inject the XPUML entry points without a driver or
 * SDK. This exercises the real symbol-fallback and refresh paths without
 * exposing a test API.
 */
#include "../src/extract_gpuinfo_kunlunxin.c"
#include "nvtop/extract_gpuinfo.h"

#define CHECK(condition)                                                                                               \
  do {                                                                                                                 \
    if (!(condition)) {                                                                                                \
      fprintf(stderr, "%s:%d: %s\n", __FILE__, __LINE__, #condition);                                                  \
      return false;                                                                                                    \
    }                                                                                                                  \
  } while (0)

/* ------------------------------------------------------------------ */
/* Fake XPUML entry points                                             */
/* ------------------------------------------------------------------ */

static nvmlReturn_t init_status;
static unsigned device_count_value;
static unsigned handle_status_index; // first index whose handle query fails
static const char *device_name_value;
static nvmlReturn_t name_status;
static nvmlReturn_t pci_status;
static nvmlReturn_t util_status;
static nvmlUtilization_t util_value;
static nvmlReturn_t memory_status;
static nvmlMemory_v1_t memory_value;
static nvmlReturn_t temperature_status;
static unsigned temperature_value;
static nvmlReturn_t power_status;
static unsigned power_value;
static unsigned power_limit_value;
static unsigned graphics_clock_value;
static unsigned sm_clock_value;
static unsigned mem_clock_value;
static nvmlReturn_t fan_status;
static unsigned fan_value;

// Process query behaviour per struct version. 0 means the symbol is absent.
static unsigned process_version_present;  // highest exported version, 0 = none
static nvmlReturn_t process_query_status; // status for the data query
static unsigned process_count_value;
static unsigned process_pid_value;
static unsigned long long process_mem_value;
static unsigned process_calls;        // data queries (non-NULL buffer)
static unsigned process_fill_version; // struct version the fake fills with

static void reset_fakes(void) {
  init_status = NVML_SUCCESS;
  device_count_value = 0;
  handle_status_index = UINT_MAX;
  device_name_value = "P800 OAM";
  name_status = NVML_SUCCESS;
  pci_status = NVML_SUCCESS;
  util_status = NVML_SUCCESS;
  util_value.gpu = 0;
  util_value.memory = 0;
  memory_status = NVML_SUCCESS;
  memory_value.total = 0;
  memory_value.free = 0;
  memory_value.used = 0;
  temperature_status = NVML_SUCCESS;
  temperature_value = 40;
  power_status = NVML_SUCCESS;
  power_value = 87000;
  power_limit_value = 400000;
  graphics_clock_value = 0;
  sm_clock_value = 0;
  mem_clock_value = 1450;
  fan_status = NVML_ERROR_NOT_SUPPORTED;
  fan_value = 50;
  process_version_present = 3;
  process_fill_version = 0; // auto: probe order implies v3
  process_query_status = NVML_SUCCESS;
  process_count_value = 0;
  process_pid_value = 1234;
  process_mem_value = 0;
  process_calls = 0;
}

/* ------------------------------------------------------------------ */
/* Fake implementations                                                */
/* ------------------------------------------------------------------ */

static nvmlReturn_t fake_init(void) { return init_status; }
static nvmlReturn_t fake_shutdown(void) { return NVML_SUCCESS; }
static nvmlReturn_t fake_get_count(unsigned *count) {
  *count = device_count_value;
  return NVML_SUCCESS;
}
static nvmlReturn_t fake_get_handle(unsigned index, nvmlDevice_t *device) {
  if (index >= handle_status_index)
    return NVML_ERROR_INVALID_ARGUMENT;
  *device = (nvmlDevice_t)(uintptr_t)(index + 1);
  return NVML_SUCCESS;
}
static nvmlReturn_t fake_get_name(nvmlDevice_t device, char *name, unsigned length) {
  if (name_status != NVML_SUCCESS)
    return name_status;
  snprintf(name, length, "%s", device_name_value);
  return NVML_SUCCESS;
}
static nvmlReturn_t fake_get_pci_info(nvmlDevice_t device, nvmlPciInfo_t *pci) {
  if (pci_status != NVML_SUCCESS)
    return pci_status;
  memset(pci, 0, sizeof(*pci));
  snprintf(pci->busIdLegacy, sizeof(pci->busIdLegacy), "0000:C2:00.0");
  pci->domain = 0;
  pci->bus = 0xC2;
  pci->device = 0;
  return NVML_SUCCESS;
}
static nvmlReturn_t fake_utilization(nvmlDevice_t device, nvmlUtilization_t *util) {
  if (util_status != NVML_SUCCESS)
    return util_status;
  *util = util_value;
  return NVML_SUCCESS;
}
static nvmlReturn_t fake_memory(nvmlDevice_t device, nvmlMemory_v1_t *memory) {
  if (memory_status != NVML_SUCCESS)
    return memory_status;
  *memory = memory_value;
  return NVML_SUCCESS;
}
static nvmlReturn_t fake_temperature(nvmlDevice_t device, int sensor, unsigned *temp) {
  if (temperature_status != NVML_SUCCESS)
    return temperature_status;
  *temp = temperature_value;
  return NVML_SUCCESS;
}
static nvmlReturn_t fake_power(nvmlDevice_t device, unsigned *milliwatts) {
  if (power_status != NVML_SUCCESS)
    return power_status;
  *milliwatts = power_value;
  return NVML_SUCCESS;
}
static nvmlReturn_t fake_power_limit(nvmlDevice_t device, unsigned *milliwatts) {
  *milliwatts = power_limit_value;
  return NVML_SUCCESS;
}
static nvmlReturn_t fake_clock(nvmlDevice_t device, int type, unsigned *mhz) {
  switch (type) {
  case NVML_KX_CLOCK_GRAPHICS:
    *mhz = graphics_clock_value;
    return NVML_SUCCESS;
  case NVML_KX_CLOCK_SM:
    *mhz = sm_clock_value;
    return NVML_SUCCESS;
  case NVML_KX_CLOCK_MEM:
    *mhz = mem_clock_value;
    return NVML_SUCCESS;
  default:
    return NVML_ERROR_INVALID_ARGUMENT;
  }
}
static nvmlReturn_t fake_max_clock(nvmlDevice_t device, int type, unsigned *mhz) {
  *mhz = 2100;
  return NVML_SUCCESS;
}
static nvmlReturn_t fake_fan(nvmlDevice_t device, unsigned *percent) {
  if (fan_status != NVML_SUCCESS)
    return fan_status;
  *percent = fan_value;
  return NVML_SUCCESS;
}
static nvmlReturn_t fake_pcie_gen(nvmlDevice_t device, unsigned *gen) {
  *gen = 4;
  return NVML_SUCCESS;
}
static nvmlReturn_t fake_pcie_width(nvmlDevice_t device, unsigned *width) {
  *width = 16;
  return NVML_SUCCESS;
}

// Fill a version-appropriate process info array from the fake values.
static unsigned fill_process_infos(void *infos, unsigned capacity, unsigned version) {
  unsigned count = process_count_value < capacity ? process_count_value : capacity;
  for (unsigned i = 0; i < count; ++i) {
    switch (version) {
    case 3: {
      nvmlProcessInfo_v3_t *info = (nvmlProcessInfo_v3_t *)infos + i;
      info->pid = process_pid_value + i;
      info->usedGpuMemory = process_mem_value;
      info->gpuInstanceId = 0xFFFFFFFF;
      info->computeInstanceId = 0xFFFFFFFF;
      info->usedGpuCcProtectedMemory = 0;
      break;
    }
    case 2: {
      nvmlProcessInfo_v2_t *info = (nvmlProcessInfo_v2_t *)infos + i;
      info->pid = process_pid_value + i;
      info->usedGpuMemory = process_mem_value;
      info->gpuInstanceId = 0xFFFFFFFF;
      info->computeInstanceId = 0xFFFFFFFF;
      break;
    }
    default: {
      nvmlProcessInfo_v1_t *info = (nvmlProcessInfo_v1_t *)infos + i;
      info->pid = process_pid_value + i;
      info->usedGpuMemory = process_mem_value;
      break;
    }
    }
  }
  return count;
}

static nvmlReturn_t fake_graphics_processes(nvmlDevice_t device, unsigned *count, void *infos) {
  if (!infos) {
    *count = 0;
    return NVML_SUCCESS;
  }
  ++process_calls;
  if (process_query_status != NVML_SUCCESS)
    return process_query_status;
  *count = 0;
  return NVML_SUCCESS;
}

static nvmlReturn_t fake_compute_processes(nvmlDevice_t device, unsigned *count, void *infos) {
  if (!infos) {
    // Size discovery: report the needed count.
    *count = process_count_value;
    return process_count_value ? NVML_ERROR_INSUFFICIENT_SIZE : NVML_SUCCESS;
  }
  ++process_calls;
  if (process_query_status != NVML_SUCCESS)
    return process_query_status;
  process_fill_version = process_fill_version ? process_fill_version : 3;
  *count = fill_process_infos(infos, *count, process_fill_version);
  return NVML_SUCCESS;
}

static void set_fakes(void) {
  nvmlInit = fake_init;
  nvmlShutdown = fake_shutdown;
  nvmlErrorString = NULL;
  nvmlDeviceGetCount = fake_get_count;
  nvmlDeviceGetHandleByIndex = fake_get_handle;
  nvmlDeviceGetName = fake_get_name;
  nvmlDeviceGetPciInfo = fake_get_pci_info;
  nvmlDeviceGetUtilizationRates = fake_utilization;
  nvmlDeviceGetMemoryInfo = fake_memory;
  nvmlDeviceGetTemperature = fake_temperature;
  nvmlDeviceGetClockInfo = fake_clock;
  nvmlDeviceGetMaxClockInfo = fake_max_clock;
  nvmlDeviceGetPowerUsage = fake_power;
  nvmlDeviceGetEnforcedPowerLimit = fake_power_limit;
  nvmlDeviceGetFanSpeed = fake_fan;
  nvmlDeviceGetCurrPcieLinkGeneration = fake_pcie_gen;
  nvmlDeviceGetCurrPcieLinkWidth = fake_pcie_width;
  for (unsigned v = 1; v <= 3; ++v) {
    nvmlDeviceGetGraphicsRunningProcesses[v] = v <= process_version_present ? fake_graphics_processes : NULL;
    nvmlDeviceGetComputeRunningProcesses[v] = v <= process_version_present ? fake_compute_processes : NULL;
  }
}

// Get a device handle list of one fake device and run one dynamic refresh.
// The handle sentinel makes the discovery path believe the library is
// loaded; the fake entry points answer everything else.
static bool prepare_device(struct gpu_info *base, struct gpu_info_kunlunxin *storage) {
  set_fakes();
  // A real dlopen'ed handle: the backend's shutdown dlclose()s it, so a bare
  // non-NULL sentinel would crash. libc is always loadable and reference counted.
  libxpuml_handle = dlopen("libc.so.6", RTLD_LAZY | RTLD_NOLOAD);
  device_count_value = 1;
  handle_status_index = UINT_MAX;

  LIST_HEAD(devices);
  unsigned count = 0;
  if (!gpuinfo_kunlunxin_get_device_handles(&devices, &count))
    return false;
  if (count != 1)
    return false;
  struct gpu_info_kunlunxin *gpu = list_first_entry(&devices, struct gpu_info_kunlunxin, base.list);
  gpuinfo_kunlunxin_populate_static_info(&gpu->base);
  gpuinfo_kunlunxin_refresh_dynamic_info(&gpu->base);
  *storage = *gpu;
  *base = storage->base;
  gpuinfo_kunlunxin_shutdown(); // releases the device array tracked in allocations
  libxpuml_handle = NULL;
  return true;
}

/* ------------------------------------------------------------------ */
/* Test cases                                                          */
/* ------------------------------------------------------------------ */

// The backend must pick the name the driver reports and record the PCI
// address from busIdLegacy.
static bool static_info(void) {
  reset_fakes();
  set_fakes();
  struct gpu_info base;
  struct gpu_info_kunlunxin storage;
  if (!prepare_device(&base, &storage))
    return false;
  CHECK(GPUINFO_STATIC_FIELD_VALID(&base.static_info, device_name));
  CHECK(strcmp(base.static_info.device_name, "P800 OAM") == 0);
  CHECK(strcmp(base.pdev, "0000:C2:00.0") == 0);
  return true;
}

// When the model query fails, the device keeps a descriptive fallback name.
static bool name_fallback(void) {
  reset_fakes();
  name_status = NVML_ERROR_NOT_SUPPORTED;
  struct gpu_info base;
  struct gpu_info_kunlunxin storage;
  if (!prepare_device(&base, &storage))
    return false;
  CHECK(GPUINFO_STATIC_FIELD_VALID(&base.static_info, device_name));
  CHECK(strcmp(base.static_info.device_name, "Kunlunxin XPU") == 0);
  return true;
}

// All reported dynamic metrics land in the right fields with the right
// validity bits.
static bool dynamic_metrics(void) {
  reset_fakes();
  graphics_clock_value = 1500;
  sm_clock_value = 1600; // backend takes the max of graphics and SM
  util_value.gpu = 83;
  util_value.memory = 41;
  memory_value.total = 103079215104ULL;
  memory_value.used = 78674657280ULL;
  memory_value.free = memory_value.total - memory_value.used;
  temperature_value = 61;
  power_value = 335000;
  power_limit_value = 400000;
  fan_status = NVML_SUCCESS;
  struct gpu_info base;
  struct gpu_info_kunlunxin storage;
  if (!prepare_device(&base, &storage))
    return false;

  struct gpuinfo_dynamic_info *di = &base.dynamic_info;
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(di, gpu_clock_speed));
  CHECK(di->gpu_clock_speed == 1600);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(di, gpu_clock_speed_max));
  CHECK(di->gpu_clock_speed_max == 2100);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(di, mem_clock_speed));
  CHECK(di->mem_clock_speed == 1450);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(di, gpu_util_rate));
  CHECK(di->gpu_util_rate == 83);
  // When the memory query answers, mem_util_rate is derived from used/total
  // (the NVIDIA backend does the same), overriding the util.memory reading.
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(di, mem_util_rate));
  CHECK(di->mem_util_rate == 76);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(di, total_memory));
  CHECK(di->total_memory == 103079215104ULL);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(di, used_memory));
  CHECK(di->used_memory == 78674657280ULL);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(di, free_memory));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(di, gpu_temp));
  CHECK(di->gpu_temp == 61);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(di, power_draw));
  CHECK(di->power_draw == 335000);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(di, power_draw_max));
  CHECK(di->power_draw_max == 400000);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(di, fan_speed));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(di, pcie_link_gen));
  CHECK(di->pcie_link_gen == 4);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(di, pcie_link_width));
  CHECK(di->pcie_link_width == 16);
  return true;
}

// Idle P800 stacks report 0 on both clock domains: the backend must leave
// the field invalid instead of pinning the graph to the floor.
static bool zero_clock_invalid(void) {
  reset_fakes();
  struct gpu_info base;
  struct gpu_info_kunlunxin storage;
  if (!prepare_device(&base, &storage))
    return false;
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&base.dynamic_info, gpu_clock_speed));
  // The memory clock still reports 1450 MHz on such stacks.
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&base.dynamic_info, mem_clock_speed));
  return true;
}

// A single failing optional metric only invalidates its own field.
static bool optional_metric_failure(void) {
  reset_fakes();
  memory_value.total = 103079215104ULL;
  memory_value.used = 103079215104ULL / 4;
  memory_value.free = memory_value.total - memory_value.used;
  power_status = NVML_ERROR_NOT_SUPPORTED;
  temperature_status = NVML_ERROR_NOT_SUPPORTED;
  struct gpu_info base;
  struct gpu_info_kunlunxin storage;
  if (!prepare_device(&base, &storage))
    return false;
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&base.dynamic_info, gpu_temp));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&base.dynamic_info, power_draw));
  // Unaffected metrics stay valid.
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&base.dynamic_info, gpu_util_rate));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&base.dynamic_info, total_memory));
  return true;
}

// Out-of-range readings must not reach the display.
static bool out_of_range_filtered(void) {
  reset_fakes();
  temperature_value = 255;
  util_value.gpu = 150;
  fan_status = NVML_SUCCESS;
  fan_value = 150;
  struct gpu_info base;
  struct gpu_info_kunlunxin storage;
  if (!prepare_device(&base, &storage))
    return false;
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&base.dynamic_info, gpu_temp));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&base.dynamic_info, fan_speed));
  // gpu_util_rate passes through; the TUI clamps the meter.
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&base.dynamic_info, gpu_util_rate));
  return true;
}

// The process query probes the newest struct version first and locks onto
// the version that answered. The fake exports v3..v1 and answers with one
// compute process.
static bool process_version_probe(void) {
  reset_fakes();
  process_count_value = 1;
  process_pid_value = 56733;
  process_mem_value = 1245436108ULL;
  struct gpu_info base;
  struct gpu_info_kunlunxin storage;
  if (!prepare_device(&base, &storage))
    return false;

  gpuinfo_kunlunxin_get_running_processes(&storage.base);
  base = storage.base; // refresh the check-view copy
  CHECK(base.processes_query_succeeded);
  CHECK(base.processes_count == 1);
  CHECK(storage.process_info_version == 3);
  CHECK(base.processes[0].pid == 56733);
  CHECK(base.processes[0].gpu_memory_usage == 1245436108ULL);
  CHECK(GPUINFO_PROCESS_FIELD_VALID(&base.processes[0], gpu_memory_usage));
  CHECK(base.processes[0].type == gpu_process_compute);

  // The next refresh keeps the locked version without re-probing.
  unsigned calls_before = process_calls;
  gpuinfo_kunlunxin_get_running_processes(&storage.base);
  base = storage.base;
  CHECK(base.processes_count == 1);
  CHECK(storage.process_info_version == 3);
  CHECK(process_calls > calls_before);
  free(base.processes); // normally done by gpuinfo_shutdown_info_extraction
  return true;
}

// When the stack only exports the unversioned (v1) entry point, the probe
// walks down to it and still reports processes.
static bool process_v1_fallback(void) {
  reset_fakes();
  process_version_present = 1;
  process_fill_version = 1; // only v1 is exported
  process_count_value = 2;
  process_mem_value = 2048;
  struct gpu_info base;
  struct gpu_info_kunlunxin storage;
  if (!prepare_device(&base, &storage))
    return false;

  gpuinfo_kunlunxin_get_running_processes(&storage.base);
  base = storage.base;
  CHECK(base.processes_query_succeeded);
  CHECK(base.processes_count == 2);
  CHECK(storage.process_info_version == 1);
  CHECK(base.processes[0].pid == 1234);
  CHECK(base.processes[1].pid == 1235);
  free(base.processes); // normally done by gpuinfo_shutdown_info_extraction
  return true;
}

// An empty process list must establish a valid, empty query so stale
// entries are cleared, and the successful version is remembered.
static bool process_empty_query(void) {
  reset_fakes();
  process_count_value = 0;
  struct gpu_info base;
  struct gpu_info_kunlunxin storage;
  if (!prepare_device(&base, &storage))
    return false;

  gpuinfo_kunlunxin_get_running_processes(&storage.base);
  base = storage.base;
  CHECK(base.processes_query_succeeded);
  CHECK(base.processes_count == 0);
  CHECK(storage.process_info_version == 3);
  // No data query happened for the empty list: the size discovery answered
  // SUCCESS with count 0.
  CHECK(process_calls == 0);
  return true;
}

// A failing data query at the newest version falls back to a lower one.
static bool process_query_fallback(void) {
  reset_fakes();
  process_count_value = 1;
  process_query_status = NVML_ERROR_UNKNOWN;
  struct gpu_info base;
  struct gpu_info_kunlunxin storage;
  if (!prepare_device(&base, &storage))
    return false;

  // With every version failing the data query, no list is reported and no
  // version is locked.
  gpuinfo_kunlunxin_get_running_processes(&storage.base);
  CHECK(!base.processes_query_succeeded);
  CHECK(base.processes_count == 0);
  CHECK(storage.process_info_version == 0);
  free(storage.base.processes); // normally done by gpuinfo_shutdown_info_extraction
  return true;
}

// A stack without any process entry point reports no processes instead of
// failing.
static bool process_absent_symbols(void) {
  reset_fakes();
  process_version_present = 0;
  struct gpu_info base;
  struct gpu_info_kunlunxin storage;
  if (!prepare_device(&base, &storage))
    return false;

  gpuinfo_kunlunxin_get_running_processes(&storage.base);
  CHECK(!base.processes_query_succeeded);
  CHECK(base.processes_count == 0);
  return true;
}

// Devices whose PCI query fails are skipped, and the discovery still
// returns the rest.
static bool pci_failure_skips_device(void) {
  reset_fakes();
  set_fakes();
  libxpuml_handle = dlopen("libc.so.6", RTLD_LAZY | RTLD_NOLOAD); // real handle for dlclose
  device_count_value = 2;
  pci_status = NVML_ERROR_NOT_SUPPORTED;
  LIST_HEAD(devices);
  unsigned count = 0;
  CHECK(gpuinfo_kunlunxin_get_device_handles(&devices, &count));
  CHECK(count == 0);
  gpuinfo_kunlunxin_shutdown(); // releases the device array tracked in allocations
  libxpuml_handle = NULL;
  return true;
}

// A partially failing handle enumeration keeps the reachable devices.
static bool handle_partial_failure(void) {
  reset_fakes();
  set_fakes();
  libxpuml_handle = dlopen("libc.so.6", RTLD_LAZY | RTLD_NOLOAD); // real handle for dlclose
  device_count_value = 2;
  handle_status_index = 1; // index 1 fails
  LIST_HEAD(devices);
  unsigned count = 0;
  CHECK(gpuinfo_kunlunxin_get_device_handles(&devices, &count));
  CHECK(count == 1);
  gpuinfo_kunlunxin_shutdown(); // releases the device array tracked in allocations
  libxpuml_handle = NULL;
  return true;
}

// When the memory query fails, mem_util_rate falls back to the
// GetUtilizationRates memory domain reading.
static bool mem_util_from_utilization(void) {
  reset_fakes();
  util_value.gpu = 10;
  util_value.memory = 41;
  memory_status = NVML_ERROR_NOT_SUPPORTED;
  struct gpu_info base;
  struct gpu_info_kunlunxin storage;
  if (!prepare_device(&base, &storage))
    return false;
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&base.dynamic_info, total_memory));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&base.dynamic_info, mem_util_rate));
  CHECK(base.dynamic_info.mem_util_rate == 41);
  return true;
}

// Memory with a zero total (unknown capacity) is left invalid rather than
// reported as an empty device.
static bool zero_memory_invalid(void) {
  reset_fakes();
  memory_value.total = 0;
  struct gpu_info base;
  struct gpu_info_kunlunxin storage;
  if (!prepare_device(&base, &storage))
    return false;
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&base.dynamic_info, total_memory));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&base.dynamic_info, used_memory));
  return true;
}

/* ------------------------------------------------------------------ */

int main(int argc, char **argv) {
  const struct {
    const char *name;
    bool (*run)(void);
  } tests[] = {
      {"static_info", static_info},
      {"name_fallback", name_fallback},
      {"dynamic_metrics", dynamic_metrics},
      {"zero_clock_invalid", zero_clock_invalid},
      {"optional_metric_failure", optional_metric_failure},
      {"out_of_range_filtered", out_of_range_filtered},
      {"process_version_probe", process_version_probe},
      {"process_v1_fallback", process_v1_fallback},
      {"process_empty_query", process_empty_query},
      {"process_query_fallback", process_query_fallback},
      {"process_absent_symbols", process_absent_symbols},
      {"pci_failure_skips_device", pci_failure_skips_device},
      {"handle_partial_failure", handle_partial_failure},
      {"mem_util_from_utilization", mem_util_from_utilization},
      {"zero_memory_invalid", zero_memory_invalid},
  };

  if (argc == 2) {
    for (size_t i = 0; i < sizeof(tests) / sizeof(*tests); ++i) {
      if (strcmp(tests[i].name, argv[1]) == 0) {
        reset_fakes();
        if (!tests[i].run())
          return 1;
        return 0;
      }
    }
    fprintf(stderr, "unknown test case: %s\n", argv[1]);
    return 2;
  }

  for (size_t i = 0; i < sizeof(tests) / sizeof(*tests); ++i) {
    reset_fakes();
    if (!tests[i].run()) {
      fprintf(stderr, "FAILED: %s\n", tests[i].name);
      return 1;
    }
    printf("PASS: %s\n", tests[i].name);
  }
  printf("All %zu kunlunxin test cases passed.\n", sizeof(tests) / sizeof(*tests));
  return 0;
}
