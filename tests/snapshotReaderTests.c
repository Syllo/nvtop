/* SPDX-License-Identifier: GPL-3.0-or-later */
#include "nvtop/interface.h"
#include "nvtop/interface_options.h"
#include "nvtop/snapshot_reader.h"
#include "nvtop/snapshot_writer.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define CHECK(condition)                                                                                               \
  do {                                                                                                                 \
    if (!(condition)) {                                                                                                \
      fprintf(stderr, "%s:%d: %s\n", __FILE__, __LINE__, #condition);                                                  \
      return EXIT_FAILURE;                                                                                             \
    }                                                                                                                  \
  } while (0)

// An update holding the given list of devices
#define SNAPSHOT(devices) "{\"nvtop_snapshot_format_version\": 1, \"devices\": " devices "}"

// Strings with brackets, quotes and escapes, a multibyte character and an
// escaped quote right before the closing one, so that the framer only finds
// the end of the documents when it follows strings properly
static const char first_document[] =
    SNAPSHOT("[\n  {\"cmdline\": \"a]\\\"[}{\\\\\", \"user\": \"caf\xc3\xa9\\\"\"}\n]");
static const char second_document[] = SNAPSHOT("[{\"device_name\": \"}}}\"}, {\"processes\" : []}]");

// Feeds the stream to a framer in pieces of the given size and checks that it
// gives back both documents
static int frame_in_pieces(size_t piece) {
  char stream[512];
  int stream_length = snprintf(stream, sizeof(stream), "%s\n%s\n", first_document, second_document);
  CHECK(stream_length > 0 && (size_t)stream_length < sizeof(stream));
  struct snapshot_framer framer;
  snapshot_framer_init(&framer, 1 << 20);
  const char *expected[] = {first_document, second_document};
  unsigned found = 0;
  for (size_t offset = 0; offset < (size_t)stream_length; offset += piece) {
    size_t size = (size_t)stream_length - offset < piece ? (size_t)stream_length - offset : piece;
    CHECK(snapshot_framer_append(&framer, stream + offset, size));
    const char *document;
    size_t length;
    enum snapshot_frame_result result;
    while ((result = snapshot_framer_next(&framer, &document, &length)) == snapshot_frame_ready) {
      CHECK(found < 2);
      CHECK(length == strlen(expected[found]) && memcmp(document, expected[found], length) == 0);
      found++;
    }
    CHECK(result == snapshot_frame_none);
  }
  CHECK(found == 2 && !snapshot_framer_has_partial(&framer) && framer.skipped == 0);
  snapshot_framer_free(&framer);
  return EXIT_SUCCESS;
}

static int test_framer_pieces(void) {
  for (size_t piece = 1; piece <= 16; ++piece)
    if (frame_in_pieces(piece) != EXIT_SUCCESS)
      return EXIT_FAILURE;
  return frame_in_pieces(4096);
}

// Text that is no document is skipped, and a stream can end in the middle of
// a document
static int test_framer_garbage(void) {
  static const char stream[] = "No GPU to monitor.\n{}\n{\"a\": \"}";
  struct snapshot_framer framer;
  snapshot_framer_init(&framer, 1 << 20);
  CHECK(snapshot_framer_append(&framer, stream, sizeof(stream) - 1));
  const char *document;
  size_t length;
  CHECK(snapshot_framer_next(&framer, &document, &length) == snapshot_frame_ready);
  CHECK(length == 2 && memcmp(document, "{}", 2) == 0);
  CHECK(framer.skipped == strlen("NoGPUtomonitor."));
  CHECK(snapshot_framer_next(&framer, &document, &length) == snapshot_frame_none);
  CHECK(snapshot_framer_has_partial(&framer));
  snapshot_framer_free(&framer);
  return EXIT_SUCCESS;
}

// A document over the limit is dropped without being kept, the next one is
// still found
static int test_framer_too_large(void) {
  static const char stream[] = "{\"this document is longer than the limit\": 1}\n{\"a\": 1}";
  struct snapshot_framer framer;
  snapshot_framer_init(&framer, 16);
  const char *document;
  size_t length;
  enum snapshot_frame_result results[2];
  unsigned count = 0;
  for (size_t i = 0; i < sizeof(stream) - 1; ++i) {
    CHECK(snapshot_framer_append(&framer, stream + i, 1));
    CHECK(framer.length <= 17);
    enum snapshot_frame_result result;
    while ((result = snapshot_framer_next(&framer, &document, &length)) != snapshot_frame_none) {
      CHECK(count < 2);
      results[count++] = result;
    }
  }
  CHECK(count == 2 && results[0] == snapshot_frame_too_large && results[1] == snapshot_frame_ready);
  CHECK(length == 8 && memcmp(document, "{\"a\": 1}", 8) == 0);
  snapshot_framer_free(&framer);
  return EXIT_SUCCESS;
}

// Feeds the whole stream and lists what the framer gives: R for a document,
// C for one cut short, L for one too large
static int frame_results(const char *stream, size_t max_length, char *results, size_t size) {
  struct snapshot_framer framer;
  snapshot_framer_init(&framer, max_length);
  CHECK(snapshot_framer_append(&framer, stream, strlen(stream)));
  size_t count = 0;
  const char *document;
  size_t length;
  enum snapshot_frame_result result;
  while ((result = snapshot_framer_next(&framer, &document, &length)) != snapshot_frame_none) {
    CHECK(count + 1 < size);
    results[count++] = result == snapshot_frame_ready ? 'R' : result == snapshot_frame_cut_short ? 'C' : 'L';
    // The documents after a cut are whole ones
    if (result == snapshot_frame_ready)
      CHECK(document[0] == '{' && document[length - 1] == '}');
  }
  results[count] = '\0';
  snapshot_framer_free(&framer);
  return EXIT_SUCCESS;
}

// An update cut short, inside a string or not, does not take the next ones
// with it: a '{' at the beginning of a line starts the next update
static int test_framer_cut_short(void) {
  char results[16];
  // Cut inside a string: every quote after it is on the wrong side
  CHECK(frame_results("{\n \"devices\": [\n  {\"cmdline\": \"python3 tra\n{\n \"a\": \"}\"\n}\n{}\n", 1 << 20, results,
                      sizeof(results)) == EXIT_SUCCESS);
  CHECK(strcmp(results, "CRR") == 0);
  // Cut outside of a string: brackets left open
  CHECK(frame_results("{\n \"devices\": [\n  {\"pci\": \"0000:01:00.0\",\n{\n \"devices\": []\n}\n", 1 << 20, results,
                      sizeof(results)) == EXIT_SUCCESS);
  CHECK(strcmp(results, "CR") == 0);
  // Cut while too large, which is reported as such
  CHECK(frame_results("{\"longer than the limit, never closed\n{}\n", 16, results, sizeof(results)) == EXIT_SUCCESS);
  CHECK(strcmp(results, "LR") == 0);
  // Up to max_length bytes exactly
  CHECK(frame_results("{\"a\": \"1234567\"}\n{\"a\": \"12345678\"}\n", 16, results, sizeof(results)) ==
        EXIT_SUCCESS);
  CHECK(strcmp(results, "RL") == 0);
  // Only a '{' at the beginning of a line: nested objects elsewhere, and a
  // '[' even at the beginning of a line, stay nested
  CHECK(frame_results("{\n \"a\": [1, {\"b\": [2]}],\n \"c\": {\n  \"d\": {}\n },\n \"e\":\n[3]\n}\n", 1 << 20, results,
                      sizeof(results)) == EXIT_SUCCESS);
  CHECK(strcmp(results, "R") == 0);
  return EXIT_SUCCESS;
}

// What is past the limits is dropped and counted
static int test_parse_limits(void) {
  size_t size = 64 * 1024 * 2;
  char *document = malloc(size);
  CHECK(document);
  // Devices
  size_t length = (size_t)snprintf(document, size, "{\"nvtop_snapshot_format_version\": 1, \"devices\": [");
  for (unsigned i = 0; i < SNAPSHOT_MAX_DEVICES + 3; ++i)
    length += (size_t)snprintf(document + length, size - length, "%s{}", i ? "," : "");
  length += (size_t)snprintf(document + length, size - length, "]}");
  struct snapshot snapshot;
  const char *error = NULL;
  CHECK(snapshot_parse(document, length, &snapshot, &error));
  CHECK(snapshot.device_count == SNAPSHOT_MAX_DEVICES && snapshot.dropped_devices == 3);
  snapshot_free(&snapshot);
  // Processes and SR-IOV functions of a device
  length =
      (size_t)snprintf(document, size, "{\"nvtop_snapshot_format_version\": 1, \"devices\": [{\"sriov_functions\": [");
  for (unsigned i = 0; i < SNAPSHOT_MAX_SRIOV_FUNCTIONS + 2; ++i)
    length += (size_t)snprintf(document + length, size - length, "%s{\"function\": %u}", i ? "," : "", i);
  length += (size_t)snprintf(document + length, size - length, "], \"processes\": [");
  for (unsigned i = 0; i < SNAPSHOT_MAX_PROCESSES + 5; ++i)
    length += (size_t)snprintf(document + length, size - length, "%s{\"pid\": \"%u\"}", i ? "," : "", i + 1);
  length += (size_t)snprintf(document + length, size - length, "]}]}");
  CHECK(length < size);
  CHECK(snapshot_parse(document, length, &snapshot, &error));
  CHECK(snapshot.device_count == 1 && snapshot.dropped_devices == 0);
  CHECK(snapshot.devices[0].sriov_function_count == SNAPSHOT_MAX_SRIOV_FUNCTIONS && snapshot.dropped_functions == 2);
  CHECK(snapshot.devices[0].processes_count == SNAPSHOT_MAX_PROCESSES && snapshot.dropped_processes == 5);
  CHECK(snapshot.devices[0].processes[SNAPSHOT_MAX_PROCESSES - 1].pid == SNAPSHOT_MAX_PROCESSES);
  snapshot_free(&snapshot);
  free(document);
  return EXIT_SUCCESS;
}

static int test_parse_invalid(void) {
  static const char *const documents[] = {
      "{",
      "[]",                                                          // A list of devices alone
      "{\"devices\": []}",                                           // No nvtop_snapshot_format_version
      "{\"nvtop_snapshot_format_version\": \"1\", \"devices\": []}", // Not a number
      SNAPSHOT("{}"),                                                // Devices not in a list
      "{\"nvtop_snapshot_format_version\": 1}",
      SNAPSHOT("[1]"),
      SNAPSHOT("[{}, \"device\"]"),
  };
  for (size_t i = 0; i < sizeof(documents) / sizeof(*documents); ++i) {
    struct snapshot snapshot;
    const char *error = NULL;
    CHECK(!snapshot_parse(documents[i], strlen(documents[i]), &snapshot, &error));
    CHECK(error && snapshot.device_count == 0 && !snapshot.devices);
  }
  return EXIT_SUCCESS;
}

// A newer format is read as far as it goes, and tells its number
static int test_parse_format(void) {
  static const char document[] =
      "{\"nvtop_snapshot_format_version\": 7, \"devices\": [{\"device_name\": \"A\"}], \"later\": {}}";
  struct snapshot snapshot;
  const char *error = NULL;
  CHECK(snapshot_parse(document, sizeof(document) - 1, &snapshot, &error));
  CHECK(snapshot.format_version == 7 && snapshot.device_count == 1);
  CHECK(strcmp(snapshot.devices[0].static_info.device_name, "A") == 0);
  snapshot_free(&snapshot);
  return EXIT_SUCCESS;
}

// Values of an unexpected kind or unit are left invalid, like null ones
static int test_parse_unexpected(void) {
  static const char document[] =
      SNAPSHOT("[{\"device_name\": 3, \"gpu_util\": \"42\", \"mem_util\": 12, \"temp\": \"50K\", \"mem_total\": \"-1\","
               " \"power_draw\": \"1W\", \"fan_speed\": \"System Fan\", \"gpu_clock\": \"MHz\", \"pcie_link_gen\": -1,"
               " \"encode\": \"150%\", \"processes\": [{\"cmdline\": \"no pid\"}, 3, {\"pid\": \"7\", \"user\": 1}]}]");
  struct snapshot snapshot;
  const char *error = NULL;
  CHECK(snapshot_parse(document, sizeof(document) - 1, &snapshot, &error));
  CHECK(snapshot.device_count == 1);
  const struct gpu_info *device = &snapshot.devices[0];
  CHECK(!GPUINFO_STATIC_FIELD_VALID(&device->static_info, device_name));
  const struct gpuinfo_dynamic_info *dynamic = &device->dynamic_info;
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, gpu_util_rate) && !GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_util_rate));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, gpu_temp) && !GPUINFO_DYNAMIC_FIELD_VALID(dynamic, total_memory));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, power_draw) && !GPUINFO_DYNAMIC_FIELD_VALID(dynamic, fan_speed));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, fan_rpm) && !GPUINFO_DYNAMIC_FIELD_VALID(dynamic, gpu_clock_speed));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, pcie_link_gen));
  // Percentages are capped at what the meters show
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, encoder_rate) && dynamic->encoder_rate == 100);
  // Only the process with a PID is kept
  CHECK(device->processes_query_succeeded && device->processes_count == 1 && device->processes[0].pid == 7);
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(&device->processes[0], user_name) && !device->processes[0].user_name);
  snapshot_free(&snapshot);
  return EXIT_SUCCESS;
}

// The control characters a string can carry through its escapes are replaced:
// C0, DEL and C1 (here U+009B, a CSI on some terminals)
static int test_parse_control_characters(void) {
  static const char document[] =
      "{\"nvtop_snapshot_format_version\": 1, \"host\": \"evil\\u001b]0;x\\u0007\", \"devices\": "
      "[{\"device_name\": \"GPU\\u001b[2J\\nA\", \"vendor\": \"V\\b\\t\\u007f\","
      " \"ai\\u0007_clock\": \"5MHz\", \"secondary_clocks\": [\"ai\\u0007\"],"
      " \"processes\": [{\"pid\": \"7\", \"cmdline\": \"run\\u009b31m \\u00e9\", \"user\": \"\\r\\u0000x\"}]}]}";
  struct snapshot snapshot;
  const char *error = NULL;
  CHECK(snapshot_parse(document, sizeof(document) - 1, &snapshot, &error));
  CHECK(snapshot.device_count == 1);
  CHECK(strcmp(snapshot.host, "evil?]0;x?") == 0);
  const struct gpu_info *device = &snapshot.devices[0];
  CHECK(GPUINFO_STATIC_FIELD_VALID(&device->static_info, device_name));
  CHECK(strcmp(device->static_info.device_name, "GPU?[2J?A") == 0);
  CHECK(strcmp(device->imported->vendor_name, "V???") == 0);
  CHECK(device->dynamic_info.extra_clock_count == 1);
  CHECK(strcmp(device->dynamic_info.extra_clocks[0].name, "ai?") == 0);
  CHECK(device->dynamic_info.extra_clocks[0].secondary);
  CHECK(device->processes_count == 1);
  // The multibyte é is kept; cJSON stops the string at the escaped NUL
  CHECK(strcmp(device->processes[0].cmdline, "run?31m \xc3\xa9") == 0);
  CHECK(strcmp(device->processes[0].user_name, "?") == 0);
  snapshot_free(&snapshot);
  return EXIT_SUCCESS;
}

// The devices written by print_snapshot, read back
static struct gpu_vendor roundtrip_vendor = {.name = "Round trip"};
static struct gpu_vendor roundtrip_npu_vendor = {.name = "QCOM-NPU", .processing_unit = gpu_processing_unit_npu};
// What the backend of the GPU answers, as if it was itself read back
static struct gpuinfo_imported roundtrip_imported;
static struct gpu_info roundtrip_devices[2];
static struct gpu_process roundtrip_processes[2];
static struct gpu_sriov_function roundtrip_functions[2];

static void fill_roundtrip_devices(struct list_head *devices) {
  memset(roundtrip_devices, 0, sizeof(roundtrip_devices));
  memset(roundtrip_processes, 0, sizeof(roundtrip_processes));
  for (unsigned i = 0; i < 2; ++i) {
    roundtrip_devices[i].vendor = i ? &roundtrip_npu_vendor : &roundtrip_vendor;
    list_add_tail(&roundtrip_devices[i].list, devices);
  }

  // A dedicated GPU with SR-IOV functions and processes
  struct gpu_info *gpu = &roundtrip_devices[0];
  struct gpuinfo_static_info *static_info = &gpu->static_info;
  snprintf(static_info->device_name, sizeof(static_info->device_name), "GPU \"A\"");
  SET_VALID(gpuinfo_device_name_valid, static_info->valid);
  snprintf(static_info->memory_type, sizeof(static_info->memory_type), "GDDR6");
  SET_VALID(gpuinfo_memory_type_valid, static_info->valid);
  snprintf(gpu->pdev, sizeof(gpu->pdev), "0000:03:00.0");
  SET_GPUINFO_STATIC(static_info, max_pcie_gen, 4);
  SET_GPUINFO_STATIC(static_info, n_shared_cores, 4096);
  SET_GPUINFO_STATIC(static_info, temperature_slowdown_threshold, 87);
  SET_GPUINFO_STATIC(static_info, temperature_mem_max_threshold, 95);
  static_info->encode_decode_shared = true;
  static_info->mem_temp_sensor = true;
  roundtrip_imported = (struct gpuinfo_imported){
      .vendor_name = "NVIDIA",
      .ecc_supported = true,
      .nvlink = {.supported = true,
                 .num_links = 18,
                 .version = 4,
                 .has_throughput = true,
                 .aggregate_rx = 2048,
                 .aggregate_tx = 1024},
      .nvlink_errors_valid = true,
      .nvlink_flit_errors = 5,
      .nvlink_crc_errors = 6,
      .nvlink_ecc_errors = 7,
  };
  gpu->imported = &roundtrip_imported;
  struct gpuinfo_dynamic_info *dynamic = &gpu->dynamic_info;
  SET_GPUINFO_DYNAMIC(dynamic, gpu_clock_speed, 1350);
  SET_GPUINFO_DYNAMIC(dynamic, mem_clock_speed_max, 7000);
  SET_GPUINFO_DYNAMIC(dynamic, gpu_temp, 51);
  SET_GPUINFO_DYNAMIC(dynamic, mem_temp, 63);
  SET_GPUINFO_DYNAMIC(dynamic, fan_speed, 30);
  SET_GPUINFO_DYNAMIC(dynamic, fan_rpm, 1200);
  SET_GPUINFO_DYNAMIC(dynamic, power_draw, 250000);
  SET_GPUINFO_DYNAMIC(dynamic, gpu_util_rate, 42);
  SET_GPUINFO_DYNAMIC(dynamic, gpu_util_busiest_engine_rate, 77);
  SET_GPUINFO_DYNAMIC(dynamic, decoder_rate, 9);
  SET_GPUINFO_DYNAMIC(dynamic, total_memory, 16ULL << 30);
  SET_GPUINFO_DYNAMIC(dynamic, used_memory, 3ULL << 30);
  SET_GPUINFO_DYNAMIC(dynamic, pcie_rx, 1024);
  SET_GPUINFO_DYNAMIC(dynamic, pcie_link_width, 16);
  SET_GPUINFO_DYNAMIC(dynamic, ecc_uncorrected, 2);
  dynamic->extra_clock_count = 2;
  snprintf(dynamic->extra_clocks[0].name, sizeof(dynamic->extra_clocks[0].name), "soc");
  dynamic->extra_clocks[0].speed = 800;
  snprintf(dynamic->extra_clocks[1].name, sizeof(dynamic->extra_clocks[1].name), "fclk");
  dynamic->extra_clocks[1].speed = 1600;
  dynamic->extra_clocks[1].secondary = true;
  SET_VALID(gpuinfo_extra_clocks_valid, dynamic->valid);
  roundtrip_functions[0] =
      (struct gpu_sriov_function){.pdev = "0000:03:00.0", .driver = "xe", .gpu_util_valid = true, .gpu_util_rate = 12};
  roundtrip_functions[1] = (struct gpu_sriov_function){.pdev = "0000:03:00.1",
                                                       .driver = "vfio-pci",
                                                       .decoder_valid = true,
                                                       .decoder_rate = 4,
                                                       .total_memory_valid = true,
                                                       .total_memory = 4ULL << 30};
  gpu->sriov_function_count = 2;
  gpu->sriov_functions = roundtrip_functions;
  gpu->processes_count = 2;
  gpu->processes = roundtrip_processes;
  struct gpu_process *process = &roundtrip_processes[0];
  process->pid = 4242;
  process->type = gpu_process_graphical_compute;
  SET_GPUINFO_PROCESS(process, cmdline, "python3 \"train\".py\t--x");
  SET_GPUINFO_PROCESS(process, user_name, "alice");
  SET_GPUINFO_PROCESS(process, gpu_usage, 37);
  SET_GPUINFO_PROCESS(process, gpu_memory_usage, 1ULL << 30);
  SET_GPUINFO_PROCESS(process, decode_usage, 3);
  SET_GPUINFO_PROCESS(process, cpu_usage, 250);
  SET_GPUINFO_PROCESS(process, cpu_memory_res, 3ul << 30);
  process = &roundtrip_processes[1];
  process->pid = 17;
  process->sriov_function = 1;
  process->type = gpu_process_compute;

  // An integrated NPU sharing the system memory, while suspended
  struct gpu_info *npu = &roundtrip_devices[1];
  npu->static_info.integrated_graphics = true;
  npu->static_info.memory_shared_with_host = true;
  npu->static_info.auxiliary_utilization = gpuinfo_auxiliary_utilization_hvx_hmx;
  npu->runtime_state = gpu_runtime_state_suspended;
  SET_GPUINFO_DYNAMIC(&npu->dynamic_info, hvx_util_rate, 41);
  SET_GPUINFO_DYNAMIC(&npu->dynamic_info, system_total_memory, 32ULL << 30);
  SET_GPUINFO_DYNAMIC(&npu->dynamic_info, system_free_memory, 20ULL << 30);
}

static int check_roundtrip(bool fahrenheit) {
  LIST_HEAD(devices);
  fill_roundtrip_devices(&devices);
  nvtop_interface_option filter = {.show_graphical_processes = true, .show_compute_processes = true};
  char *text = NULL;
  size_t text_length = 0;
  FILE *output = open_memstream(&text, &text_length);
  CHECK(output);
  // A host with a quote to escape, and none, which is written as null
  const char *host = fahrenheit ? NULL : "server \"a\"";
  print_snapshot(output, host, &devices, fahrenheit, false, &filter);
  CHECK(fclose(output) == 0);

  struct snapshot_framer framer;
  snapshot_framer_init(&framer, 1 << 20);
  CHECK(snapshot_framer_append(&framer, text, text_length));
  const char *document;
  size_t length;
  CHECK(snapshot_framer_next(&framer, &document, &length) == snapshot_frame_ready);
  struct snapshot snapshot;
  const char *error = NULL;
  CHECK(snapshot_parse(document, length, &snapshot, &error));
  snapshot_framer_free(&framer);
  free(text);
  CHECK(snapshot.format_version == NVTOP_SNAPSHOT_FORMAT_VERSION && snapshot.device_count == 2);
  CHECK(strcmp(snapshot.host, host ? host : "") == 0);

  const struct gpu_info *gpu = &snapshot.devices[0];
  const struct gpuinfo_static_info *static_info = &gpu->static_info;
  CHECK(GPUINFO_STATIC_FIELD_VALID(static_info, device_name) && strcmp(static_info->device_name, "GPU \"A\"") == 0);
  CHECK(!GPUINFO_STATIC_FIELD_VALID(static_info, device_architecture));
  CHECK(GPUINFO_STATIC_FIELD_VALID(static_info, memory_type) && strcmp(static_info->memory_type, "GDDR6") == 0);
  CHECK(strcmp(gpu->pdev, "0000:03:00.0") == 0);
  CHECK(GPUINFO_STATIC_FIELD_VALID(static_info, max_pcie_gen) && static_info->max_pcie_gen == 4);
  CHECK(!GPUINFO_STATIC_FIELD_VALID(static_info, max_pcie_link_width));
  CHECK(GPUINFO_STATIC_FIELD_VALID(static_info, n_shared_cores) && static_info->n_shared_cores == 4096);
  CHECK(static_info->temperature_slowdown_threshold == 87 && static_info->temperature_mem_max_threshold == 95);
  CHECK(static_info->encode_decode_shared && !static_info->integrated_graphics && static_info->mem_temp_sensor);
  CHECK(static_info->auxiliary_utilization == gpuinfo_auxiliary_utilization_encode_decode);
  CHECK(!static_info->memory_shared_with_host);
  const struct gpuinfo_dynamic_info *dynamic = &gpu->dynamic_info;
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, gpu_clock_speed) && dynamic->gpu_clock_speed == 1350);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, gpu_clock_speed_max));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_clock_speed_max) && dynamic->mem_clock_speed_max == 7000);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, gpu_temp) && dynamic->gpu_temp == 51);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_temp) && dynamic->mem_temp == 63);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, gpu_hotspot_temp));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, fan_speed) && dynamic->fan_speed == 30);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, fan_rpm) && dynamic->fan_rpm == 1200);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, power_draw) && dynamic->power_draw == 250000);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, gpu_util_rate) && dynamic->gpu_util_rate == 42);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, gpu_util_busiest_engine_rate) &&
        dynamic->gpu_util_busiest_engine_rate == 77);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, decoder_rate) && dynamic->decoder_rate == 9);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, encoder_rate));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, total_memory) && dynamic->total_memory == 16ULL << 30);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, used_memory) && dynamic->used_memory == 3ULL << 30);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, free_memory));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, pcie_rx) && dynamic->pcie_rx == 1024);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, pcie_link_width) && dynamic->pcie_link_width == 16);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, ecc_uncorrected) && dynamic->ecc_uncorrected == 2);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, ecc_corrected));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, extra_clocks) && dynamic->extra_clock_count == 2);
  CHECK(strcmp(dynamic->extra_clocks[0].name, "soc") == 0 && dynamic->extra_clocks[0].speed == 800);
  CHECK(!dynamic->extra_clocks[0].secondary);
  CHECK(strcmp(dynamic->extra_clocks[1].name, "fclk") == 0 && dynamic->extra_clocks[1].speed == 1600);
  CHECK(dynamic->extra_clocks[1].secondary);
  // The answers of the backend
  const struct gpuinfo_imported *imported = gpu->imported;
  CHECK(imported && strcmp(imported->vendor_name, "NVIDIA") == 0 && strcmp(gpuinfo_vendor_name(gpu), "NVIDIA") == 0);
  CHECK(imported->processing_unit == gpu_processing_unit_gpu && imported->ecc_supported);
  CHECK(imported->nvlink.supported && imported->nvlink.num_links == 18 && imported->nvlink.version == 4);
  CHECK(imported->nvlink.has_throughput && imported->nvlink.aggregate_rx == 2048 &&
        imported->nvlink.aggregate_tx == 1024);
  CHECK(imported->nvlink_errors_valid && imported->nvlink_flit_errors == 5 && imported->nvlink_crc_errors == 6 &&
        imported->nvlink_ecc_errors == 7);
  CHECK(gpu->runtime_state == gpu_runtime_state_running);

  CHECK(gpu->sriov_function_count == 2);
  const struct gpu_sriov_function *function = &gpu->sriov_functions[0];
  CHECK(strcmp(function->pdev, "0000:03:00.0") == 0 && strcmp(function->driver, "xe") == 0);
  CHECK(function->gpu_util_valid && function->gpu_util_rate == 12 && !function->decoder_valid);
  CHECK(!function->total_memory_valid && !function->memory_valid);
  function = &gpu->sriov_functions[1];
  CHECK(strcmp(function->driver, "vfio-pci") == 0 && !function->gpu_util_valid);
  CHECK(function->decoder_valid && function->decoder_rate == 4);
  CHECK(function->total_memory_valid && function->total_memory == 4ULL << 30 && !function->memory_valid);

  CHECK(gpu->processes_query_succeeded && gpu->processes_count == 2);
  const struct gpu_process *process = &gpu->processes[0];
  CHECK(process->pid == 4242 && process->sriov_function == 0 && process->type == gpu_process_graphical_compute);
  // The tab is written escaped, and read back as a control character replaced
  CHECK(GPUINFO_PROCESS_FIELD_VALID(process, cmdline) && strcmp(process->cmdline, "python3 \"train\".py?--x") == 0);
  CHECK(GPUINFO_PROCESS_FIELD_VALID(process, user_name) && strcmp(process->user_name, "alice") == 0);
  CHECK(GPUINFO_PROCESS_FIELD_VALID(process, gpu_usage) && process->gpu_usage == 37);
  CHECK(GPUINFO_PROCESS_FIELD_VALID(process, gpu_memory_usage) && process->gpu_memory_usage == 1ULL << 30);
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(process, gpu_memory_percentage));
  CHECK(GPUINFO_PROCESS_FIELD_VALID(process, decode_usage) && process->decode_usage == 3);
  // Several cores: not capped at 100%
  CHECK(GPUINFO_PROCESS_FIELD_VALID(process, cpu_usage) && process->cpu_usage == 250);
  CHECK(GPUINFO_PROCESS_FIELD_VALID(process, cpu_memory_res) && process->cpu_memory_res == 3ul << 30);
  process = &gpu->processes[1];
  CHECK(process->pid == 17 && process->sriov_function == 1 && process->type == gpu_process_compute);
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(process, cmdline) && !process->cmdline);
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(process, cpu_usage) && !GPUINFO_PROCESS_FIELD_VALID(process, cpu_memory_res));

  const struct gpu_info *npu = &snapshot.devices[1];
  CHECK(!GPUINFO_STATIC_FIELD_VALID(&npu->static_info, device_name) && npu->pdev[0] == '\0');
  CHECK(npu->static_info.integrated_graphics && npu->static_info.memory_shared_with_host);
  CHECK(npu->static_info.auxiliary_utilization == gpuinfo_auxiliary_utilization_hvx_hmx);
  CHECK(strcmp(gpuinfo_vendor_name(npu), "QCOM-NPU") == 0);
  CHECK(npu->imported->processing_unit == gpu_processing_unit_npu);
  CHECK(!npu->imported->ecc_supported && !npu->imported->nvlink.supported && !npu->imported->nvlink_errors_valid);
  CHECK(!npu->static_info.mem_temp_sensor);
  CHECK(npu->runtime_state == gpu_runtime_state_suspended);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&npu->dynamic_info, hvx_util_rate) && npu->dynamic_info.hvx_util_rate == 41);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&npu->dynamic_info, hmx_util_rate));
  // "System Fan" is no fan reading
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&npu->dynamic_info, fan_speed));
  CHECK(npu->dynamic_info.system_free_memory == 20ULL << 30);
  CHECK(npu->processes_query_succeeded && npu->processes_count == 0);

  // Moving a device keeps the list and vendor of the destination
  struct gpu_info destination = {.vendor = &roundtrip_vendor};
  INIT_LIST_HEAD(&destination.list);
  snapshot_move_device(&destination, &snapshot.devices[0]);
  CHECK(destination.vendor == &roundtrip_vendor && destination.list.next == &destination.list);
  CHECK(destination.processes_count == 2 && snapshot.devices[0].processes_count == 0);
  CHECK(!snapshot.devices[0].processes && !snapshot.devices[0].sriov_functions);
  // The interface empties the process list of an unmonitored device this way:
  // its processes must still be freed (checked by the leak sanitizer)
  destination.processes_count = 0;
  snapshot_clear_device(&destination);
  snapshot_free(&snapshot);
  return EXIT_SUCCESS;
}

static int test_roundtrip(void) { return check_roundtrip(false); }
static int test_roundtrip_fahrenheit(void) { return check_roundtrip(true); }

// Written by nvtop -P, without processes
static int test_parse_no_processes(void) {
  static const char document[] = SNAPSHOT("[{\"device_name\": \"A\", \"ecc_uncorrected\": null}]");
  struct snapshot snapshot;
  const char *error = NULL;
  CHECK(snapshot_parse(document, sizeof(document) - 1, &snapshot, &error));
  CHECK(snapshot.device_count == 1 && !snapshot.devices[0].processes_query_succeeded);
  CHECK(snapshot.devices[0].processes_count == 0);
  snapshot_free(&snapshot);
  static const char none[] = SNAPSHOT("[]");
  CHECK(snapshot_parse(none, sizeof(none) - 1, &snapshot, &error) && snapshot.device_count == 0);
  snapshot_free(&snapshot);
  return EXIT_SUCCESS;
}

static const struct {
  const char *name;
  int (*run)(void);
} tests[] = {
    {"framer_pieces", test_framer_pieces},
    {"framer_garbage", test_framer_garbage},
    {"framer_too_large", test_framer_too_large},
    {"framer_cut_short", test_framer_cut_short},
    {"parse_limits", test_parse_limits},
    {"parse_invalid", test_parse_invalid},
    {"parse_format", test_parse_format},
    {"parse_unexpected", test_parse_unexpected},
    {"parse_no_processes", test_parse_no_processes},
    {"parse_control_characters", test_parse_control_characters},
    {"roundtrip", test_roundtrip},
    {"roundtrip_fahrenheit", test_roundtrip_fahrenheit},
};

int main(int argc, char **argv) {
  if (argc != 2) {
    fprintf(stderr, "Usage: %s TEST\n", argv[0]);
    return EXIT_FAILURE;
  }
  for (size_t i = 0; i < sizeof(tests) / sizeof(*tests); ++i)
    if (strcmp(argv[1], tests[i].name) == 0)
      return tests[i].run();
  fprintf(stderr, "Unknown test %s\n", argv[1]);
  return EXIT_FAILURE;
}
