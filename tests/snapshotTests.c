/* SPDX-License-Identifier: GPL-3.0-or-later */
#include "nvtop/extract_gpuinfo.h"
#include "nvtop/time.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static bool snapshot_test_init(unsigned *count, struct list_head *devices);
static int snapshot_test_sleep(const struct timespec *delay, struct timespec *remaining);

#define main nvtop_snapshot_main
#define gpuinfo_init_info_extraction snapshot_test_init
#define nanosleep snapshot_test_sleep
#include "../src/nvtop.c"
#include "../src/nvtop_monitor.c"
#include "../src/nvtop_replay.c"
#undef nanosleep
#undef gpuinfo_init_info_extraction
#undef main

#define CHECK(condition)                                                                                               \
  do {                                                                                                                 \
    if (!(condition)) {                                                                                                \
      fprintf(stderr, "%s:%d: %s\n", __FILE__, __LINE__, #condition);                                                  \
      return EXIT_FAILURE;                                                                                             \
    }                                                                                                                  \
  } while (0)

static const char *test_case;
static unsigned elapsed_ms, starts, stops, num_devices;
// The pacing of every device starts once, from the same time, before the refreshes
static unsigned pacing_starts;
static nvtop_time pacing_start;
static bool pacing_started_together = true;
static struct gpu_info test_devices[2];
static bool sampling;

static bool mode(const char *name) { return strcmp(test_case, name) == 0; }
static bool continuous(void) { return mode("loop") || mode("logging_loop"); }
static bool logging(void) { return mode("logging") || mode("logging_loop"); }
// A PF with two VFs, sharing its video engines like Intel GPUs
static bool sriov(void) { return mode("sriov"); }
static bool shared_video(void) { return mode("shared") || sriov(); }
static bool video(void) { return mode("video") || shared_video(); }
static struct gpu_sriov_function test_functions[3];

static void backend_log(const char *message) {
  if (logging())
    fputs(message, stdout);
}

static int snapshot_test_sleep(const struct timespec *delay, struct timespec *remaining) {
  (void)remaining;
  elapsed_ms += delay->tv_sec * 1000 + delay->tv_nsec / 1000000;
  return 0;
}

static void set_monitored(struct gpu_info *device, bool monitored) {
  (void)device;
  if (monitored) {
    ++starts;
    sampling = !mode("missing");
  } else {
    ++stops;
  }
}

static void start_pacing(struct gpu_info *device, nvtop_time start) {
  (void)device;
  if (pacing_starts++ && (start.tv_sec != pacing_start.tv_sec || start.tv_nsec != pacing_start.tv_nsec))
    pacing_started_together = false;
  pacing_start = start;
}

static void static_info(struct gpu_info *device) {
  snprintf(device->static_info.device_name, sizeof(device->static_info.device_name), "Snapshot fixture");
  SET_VALID(gpuinfo_device_name_valid, device->static_info.valid);
  device->static_info.auxiliary_utilization = gpuinfo_auxiliary_utilization_hvx_hmx;
  // Compute bars take precedence over this flag and unrelated video counters.
  device->static_info.encode_decode_shared = true;
  if (video()) {
    device->static_info.auxiliary_utilization = gpuinfo_auxiliary_utilization_encode_decode;
    device->static_info.encode_decode_shared = shared_video();
  }
}

static void refresh_device(struct gpu_info *device) {
  backend_log("SDK refresh diagnostic\n");
  if (pacing_starts != num_devices)
    pacing_started_together = false;
  struct gpuinfo_dynamic_info *dynamic = &device->dynamic_info;
  RESET_ALL(dynamic->valid);
  SET_GPUINFO_DYNAMIC(dynamic, mem_util_rate, 1);
  SET_GPUINFO_DYNAMIC(dynamic, total_memory, 16ULL << 30);
  SET_GPUINFO_DYNAMIC(dynamic, used_memory, 160ULL << 20);
  SET_GPUINFO_DYNAMIC(dynamic, free_memory, (16ULL << 30) - (160ULL << 20));
  SET_GPUINFO_DYNAMIC(dynamic, encoder_rate, 16);
  SET_GPUINFO_DYNAMIC(dynamic, decoder_rate, 27);
  // A vendor clock name that JSON has to escape
  if (mode("clock"))
    gpuinfo_add_extra_clock(dynamic, "a\"b", 900, false);
  if (video()) {
    SET_GPUINFO_DYNAMIC(dynamic, gpu_util_rate, 45);
    return;
  }
  if (!sampling)
    return;
  if (mode("partial")) {
    SET_GPUINFO_DYNAMIC(dynamic, hvx_util_rate, 41);
    return;
  }
  unsigned hvx = mode("idle") ? 0 : device == &test_devices[1] ? 25 : 41;
  unsigned hmx = mode("idle") ? 0 : device == &test_devices[1] ? 75 : 73;
  SET_GPUINFO_DYNAMIC(dynamic, hvx_util_rate, hvx);
  SET_GPUINFO_DYNAMIC(dynamic, hmx_util_rate, hmx);
  SET_GPUINFO_DYNAMIC(dynamic, gpu_util_rate, (hvx + hmx + 1) / 2);
  device->gpu_util_rate_measured = true;
  if (continuous() && elapsed_ms >= 300)
    signal_exit = 1;
}

static void processes(struct gpu_info *device) { (void)device; }

static void shutdown_backend(void) {
  backend_log("SDK shutdown diagnostic\n");
  for (unsigned i = 0; i < num_devices; ++i)
    set_monitored(&test_devices[i], false);
}

static struct gpu_vendor test_vendor = {
    .shutdown = shutdown_backend,
    .populate_static_info = static_info,
    .refresh_dynamic_info = refresh_device,
    .refresh_running_processes = processes,
    .set_monitored = set_monitored,
    .start_pacing = start_pacing,
    .name = "Snapshot fixture",
    .processing_unit = gpu_processing_unit_npu,
};

static bool snapshot_test_init(unsigned *count, struct list_head *devices) {
  backend_log("SDK initialization diagnostic\n");
  // Some SDKs also bypass stdio and write directly to descriptor 1.
  if (logging()) {
    const char message[] = "SDK descriptor diagnostic\n";
    if (write(STDOUT_FILENO, message, sizeof(message) - 1) != sizeof(message) - 1)
      return false;
  }
  register_gpu_vendor(&test_vendor);
  num_devices = mode("none") || mode("hidden_host") ? 0 : mode("dual") ? 2 : 1;
  *count = num_devices;
  for (unsigned i = 0; i < num_devices; ++i) {
    test_devices[i].vendor = &test_vendor;
    list_add_tail(&test_devices[i].list, devices);
  }
  if (sriov()) {
    // The PF's own work, a VF driven by xe on the host and a VF passed to a VM
    test_functions[0] = (struct gpu_sriov_function){
        .pdev = "0000:03:00.0", .driver = "xe", .gpu_util_valid = true, .gpu_util_rate = 12};
    test_functions[1] = (struct gpu_sriov_function){.pdev = "0000:03:00.1",
                                                    .driver = "xe",
                                                    .gpu_util_valid = true,
                                                    .gpu_util_rate = 23,
                                                    .decoder_valid = true,
                                                    .decoder_rate = 4,
                                                    .memory_valid = true,
                                                    .total_memory_valid = true,
                                                    .total_memory = 4ULL << 30,
                                                    .used_memory = 1ULL << 30};
    // Of the VF passed to a VM, only the size of its quota is known
    test_functions[2] = (struct gpu_sriov_function){
        .pdev = "0000:03:00.2", .driver = "vfio-pci", .total_memory_valid = true, .total_memory = 2ULL << 30};
    test_devices[0].sriov_function_count = 3;
    test_devices[0].sriov_functions = test_functions;
  }
  return true;
}

static unsigned occurrences(const char *text, const char *needle) {
  unsigned count = 0;
  while ((text = strstr(text, needle))) {
    ++count;
    text += strlen(needle);
  }
  return count;
}

int main(int argc, char **argv) {
  CHECK(argc >= 2);
  test_case = argv[1];
  FILE *capture = tmpfile();
  FILE *diagnostics = tmpfile();
  CHECK(capture && diagnostics);
  fflush(stdout);
  fflush(stderr);
  int original_stdout = dup(STDOUT_FILENO);
  int original_stderr = dup(STDERR_FILENO);
  CHECK(original_stdout >= 0 && dup2(fileno(capture), STDOUT_FILENO) >= 0);
  CHECK(original_stderr >= 0 && dup2(fileno(diagnostics), STDERR_FILENO) >= 0);
  // The host written is NVTOP_HOSTNAME. Set empty, it names nothing: the
  // host name is written.
  CHECK(setenv("NVTOP_HOSTNAME", mode("hidden_host") ? "" : "snapshot-host", 1) == 0);
  char host[300] = "\n \"host\": \"snapshot-host\",\n";
  if (mode("hidden_host")) {
    char name[256];
    CHECK(gethostname(name, sizeof(name)) == 0);
    name[sizeof(name) - 1] = '\0';
    snprintf(host, sizeof(host), "\n \"host\": \"%s\",\n", name);
  }
  char *args[] = {"nvtop", continuous() ? "-l" : "-s", "-P", NULL};
  int result = nvtop_snapshot_main(3, args);
  fflush(stdout);
  fflush(stderr);
  CHECK(dup2(original_stdout, STDOUT_FILENO) >= 0 && close(original_stdout) == 0);
  CHECK(dup2(original_stderr, STDERR_FILENO) >= 0 && close(original_stderr) == 0);
  rewind(capture);
  char json[32768];
  size_t length = fread(json, 1, sizeof(json) - 1, capture);
  json[length] = '\0';
  CHECK(!ferror(capture) && feof(capture));
  fclose(capture);
  rewind(diagnostics);
  char diagnostic_text[4096];
  size_t diagnostic_length = fread(diagnostic_text, 1, sizeof(diagnostic_text) - 1, diagnostics);
  diagnostic_text[diagnostic_length] = '\0';
  CHECK(!ferror(diagnostics) && feof(diagnostics));
  fclose(diagnostics);
  CHECK(!strstr(json, "SDK "));
  // The times, then the host written
  const char *header = strstr(json, "{\n \"nvtop_snapshot_format_version\": 1,\n \"time\": ");
  CHECK(header);
  unsigned long long written_time, unix_time;
  int header_length = 0;
  CHECK(sscanf(header, "{\n \"nvtop_snapshot_format_version\": 1,\n \"time\": %llu,\n \"unix_time\": %llu,%n",
               &written_time, &unix_time, &header_length) == 2 &&
        header_length > 0);
  unsigned long long now = (unsigned long long)time(NULL) * 1000;
  CHECK(unix_time + 60000 > now && unix_time < now + 60000);
  // How often -l writes, 0.1 s without -d. -s writes once.
  static const char interval[] = "\n \"update_interval\": 100,";
  bool has_interval = strncmp(header + header_length, interval, sizeof(interval) - 1) == 0;
  CHECK(has_interval == continuous());
  if (has_interval)
    header_length += (int)sizeof(interval) - 1;
  CHECK(strncmp(header + header_length, host, strlen(host)) == 0);
  // Without devices, the output stays valid JSON and the message goes to stderr
  if (mode("none") || mode("hidden_host")) {
    static const char empty[] = " \"devices\": []\n}\n";
    CHECK(result == EXIT_SUCCESS && header == json && strcmp(header + header_length + strlen(host), empty) == 0);
    CHECK(strstr(diagnostic_text, "No GPU to monitor."));
    return EXIT_SUCCESS;
  }
  if (logging()) {
    CHECK(strstr(diagnostic_text, "SDK initialization diagnostic"));
    CHECK(strstr(diagnostic_text, "SDK descriptor diagnostic"));
    CHECK(strstr(diagnostic_text, "SDK refresh diagnostic"));
    CHECK(strstr(diagnostic_text, "SDK shutdown diagnostic"));
  }
  CHECK(result == EXIT_SUCCESS && starts == num_devices && stops == num_devices);
  CHECK(pacing_starts == num_devices && pacing_started_together);
  CHECK(strstr(json, "\"mem_util\": 1,"));
  // What the interface takes from the vendor, and the static info it lays out with
  CHECK(strstr(json, "\"vendor\": \"Snapshot fixture\",\n") && strstr(json, "\"processing_unit\": \"NPU\",\n"));
  // A backend without default charts leaves those of nvtop
  CHECK(!strstr(json, "default_charts"));
  CHECK(strstr(json, "\"memory_shared_with_host\": false,\n") && strstr(json, "\"mem_temp_sensor\": false,\n"));
  CHECK(strstr(json, "\"ecc_supported\": false") && !strstr(json, "\"nvlink_") && !strstr(json, "secondary_clocks"));
  CHECK(strstr(json, video() ? "\"auxiliary_utilization\": \"encode_decode\",\n"
                             : "\"auxiliary_utilization\": \"hvx_hmx\",\n"));
  if (video()) {
    CHECK(elapsed_ms == 100 && !strstr(json, "\"hvx\"") && !strstr(json, "\"hmx\""));
    CHECK(strstr(json, "\"gpu_util\": 45,"));
    if (sriov()) {
      CHECK(strstr(json, "{\"function\": 0, \"kind\": \"pf\", \"pci\": \"0000:03:00.0\", \"driver\": \"xe\", "
                         "\"gpu_util\": 12},"));
      CHECK(strstr(json, "{\"function\": 1, \"kind\": \"vf\", \"pci\": \"0000:03:00.1\", \"driver\": \"xe\", "
                         "\"gpu_util\": 23, \"encode_decode\": 4, \"mem_total\": 4294967296, "
                         "\"mem_used\": 1073741824},"));
      CHECK(strstr(json, "{\"function\": 2, \"kind\": \"vf\", \"pci\": \"0000:03:00.2\", \"driver\": \"vfio-pci\", "
                         "\"mem_total\": 2147483648}\n"));
    } else {
      CHECK(!strstr(json, "sriov"));
    }
    if (shared_video()) {
      CHECK(strstr(json, "\"encode_decode\": 27,"));
      CHECK(!strstr(json, "\"encode\"") && !strstr(json, "\"decode\""));
    } else {
      CHECK(strstr(json, "\"encode\": 16,") && strstr(json, "\"decode\": 27,"));
    }
  } else {
    CHECK(!strstr(json, "\"encode\"") && !strstr(json, "\"decode\""));
    CHECK(!strstr(json, "\"encode_decode\"") && !strstr(json, "busiest_engine"));
    if (mode("missing") || mode("partial")) {
      // The readings the device does not report are left out
      CHECK(!strstr(json, "\"gpu_util\"") && !strstr(json, "\"hmx\"") && !strstr(json, "null"));
      CHECK(mode("partial") ? strstr(json, "\"hvx\": 41,") != NULL : !strstr(json, "\"hvx\""));
      CHECK(elapsed_ms == 100);
    } else {
      CHECK(strstr(json, mode("idle") ? "\"hvx\": 0," : "\"hvx\": 41,"));
      CHECK(strstr(json, mode("idle") ? "\"hmx\": 0," : "\"hmx\": 73,"));
      CHECK(strstr(json, mode("idle") ? "\"gpu_util\": 0," : "\"gpu_util\": 57,"));
      CHECK(elapsed_ms == (continuous() ? 300 : 100));
      if (mode("clock"))
        CHECK(strstr(json, "\"a\\\"b_clock\": 900000000,"));
      if (mode("dual"))
        CHECK(strstr(json, "\"hvx\": 25,") && strstr(json, "\"gpu_util\": 50,"));
    }
  }
  CHECK(occurrences(json, "\"device_name\"") == (continuous() ? 3 : num_devices));
  // -l writes a JSON text sequence, each snapshot between two RS; -s one JSON
  // text
  if (continuous())
    CHECK(json[0] == '\x1e' && occurrences(json, "\x1e{\n") == 3 && occurrences(json, "}\n\x1e") == 3);
  else
    CHECK(!strchr(json, '\x1e') && json[0] == '{');
  if (argc >= 3 && strcmp(argv[2], "--emit") == 0)
    fputs(json, stdout);
  return EXIT_SUCCESS;
}
