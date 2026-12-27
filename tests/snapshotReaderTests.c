/* SPDX-License-Identifier: GPL-3.0-or-later */
#include "cJSON.h"
#include "nvtop/interface.h"
#include "nvtop/interface_options.h"
#include "nvtop/json/nvtop_json.h"

#include <math.h>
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

// The record separator around each update of a JSON text sequence
#define RS "\x1e"

// The updates come as given, with what is between the RS around them: here
// the newline after the snapshot
static const char first_document[] = SNAPSHOT("[{\"device_name\": \"A\"}]") "\n";
static const char second_document[] = SNAPSHOT("[{\"device_name\": \"B\"}]") "\n";

// Feeds the stream to a framer in pieces of the given size and checks that it
// gives back both updates, each as soon as the RS after it arrives
static int frame_in_pieces(size_t piece) {
  char stream[256];
  int stream_length = snprintf(stream, sizeof(stream), RS "%s" RS RS "%s" RS, first_document, second_document);
  CHECK(stream_length > 0 && (size_t)stream_length < sizeof(stream));
  struct snapshot_framer framer;
  snapshot_framer_init(&framer, 1 << 20);
  const char *expected[] = {first_document, second_document};
  size_t expected_end[] = {strlen(first_document) + 2, (size_t)stream_length};
  unsigned found = 0;
  for (size_t offset = 0; offset < (size_t)stream_length; offset += piece) {
    size_t size = (size_t)stream_length - offset < piece ? (size_t)stream_length - offset : piece;
    CHECK(snapshot_framer_append(&framer, stream + offset, size));
    const char *document;
    size_t length;
    enum snapshot_frame_result result;
    while ((result = snapshot_framer_next(&framer, &document, &length)) == snapshot_frame_ready) {
      CHECK(found < 2 && offset + size >= expected_end[found]);
      CHECK(length == strlen(expected[found]) && memcmp(document, expected[found], length) == 0);
      found++;
    }
    CHECK(result == snapshot_frame_none);
    CHECK(found == 2 || offset + size < expected_end[found]);
  }
  CHECK(found == 2);
  snapshot_framer_free(&framer);
  return EXIT_SUCCESS;
}

static int test_framer_pieces(void) {
  for (size_t piece = 1; piece <= 16; ++piece)
    if (frame_in_pieces(piece) != EXIT_SUCCESS)
      return EXIT_FAILURE;
  return frame_in_pieces(4096);
}

// Feeds the stream one byte at a time and lists what comes out: R for a
// snapshot, I for an update snapshot_parse rejects, L for one too large, N for
// an input that is no JSON text sequence, which ends the list
static int frame_results(const char *stream, size_t max_length, char *results, size_t size) {
  struct snapshot_framer framer;
  snapshot_framer_init(&framer, max_length);
  size_t count = 0;
  for (const char *byte = stream; *byte; ++byte) {
    CHECK(snapshot_framer_append(&framer, byte, 1));
    // Only the update being received is kept
    CHECK(framer.length <= max_length + 1);
    const char *document;
    size_t length;
    enum snapshot_frame_result result;
    while ((result = snapshot_framer_next(&framer, &document, &length)) != snapshot_frame_none) {
      CHECK(count + 1 < size);
      if (result == snapshot_frame_not_sequence) {
        results[count++] = 'N';
        results[count] = '\0';
        // It stays so, and nothing of it is kept
        CHECK(snapshot_framer_next(&framer, &document, &length) == snapshot_frame_not_sequence);
        CHECK(framer.start == framer.length);
        snapshot_framer_free(&framer);
        return EXIT_SUCCESS;
      }
      char kind = 'L';
      if (result == snapshot_frame_ready) {
        struct snapshot snapshot;
        const char *error;
        kind = snapshot_parse(document, length, &snapshot, &error) ? 'R' : 'I';
        if (kind == 'R')
          snapshot_free(&snapshot);
      }
      results[count++] = kind;
    }
  }
  results[count] = '\0';
  snapshot_framer_free(&framer);
  return EXIT_SUCCESS;
}

// What holds only whitespace is no update; anything else is, for
// snapshot_parse to reject. Without the RS after it, as other RFC 7464
// writers put it, an update comes with the next RS.
static int test_framer_updates(void) {
  char results[16];
  CHECK(frame_results(RS RS " \n\t\r" RS RS, 1 << 20, results, sizeof(results)) == EXIT_SUCCESS);
  CHECK(strcmp(results, "") == 0);
  CHECK(frame_results(RS SNAPSHOT("[]") "\n" RS RS "42\n" RS, 1 << 20, results, sizeof(results)) == EXIT_SUCCESS);
  CHECK(strcmp(results, "RI") == 0);
  CHECK(frame_results(RS SNAPSHOT("[]") "\n" RS SNAPSHOT("[]") "\n", 1 << 20, results, sizeof(results)) ==
        EXIT_SUCCESS);
  CHECK(strcmp(results, "R") == 0);
  // A JSON text sequence starts with an RS: the JSON text of nvtop -s, or
  // anything before the first RS, is refused
  CHECK(frame_results(SNAPSHOT("[]") "\n", 1 << 20, results, sizeof(results)) == EXIT_SUCCESS);
  CHECK(strcmp(results, "N") == 0);
  CHECK(frame_results("\n" RS SNAPSHOT("[]") "\n" RS, 1 << 20, results, sizeof(results)) == EXIT_SUCCESS);
  CHECK(strcmp(results, "N") == 0);
  CHECK(frame_results("", 1 << 20, results, sizeof(results)) == EXIT_SUCCESS);
  CHECK(strcmp(results, "") == 0);
  // An update cut short ends at the RS of the next one
  CHECK(frame_results(RS "{\"devices\": [{\"cmdline\": \"python3 tra" RS SNAPSHOT("[]") "\n" RS, 1 << 20, results,
                      sizeof(results)) == EXIT_SUCCESS);
  CHECK(strcmp(results, "IR") == 0);
  return EXIT_SUCCESS;
}

// An update over the limit is dropped without being kept, cut short or not,
// and the next one is still found. Up to max_length bytes between the RS.
static int test_framer_too_large(void) {
  char results[16];
  CHECK(frame_results(RS "{\"this update is longer than the limit\": 1}\n" RS RS "{\"a\": 1}\n" RS, 16, results,
                      sizeof(results)) == EXIT_SUCCESS);
  CHECK(strcmp(results, "LI") == 0);
  CHECK(frame_results(RS "{\"longer than the limit, never closed" RS "{}\n" RS, 16, results, sizeof(results)) ==
        EXIT_SUCCESS);
  CHECK(strcmp(results, "LI") == 0);
  static const char exactly[] = SNAPSHOT("[]") "\n";
  char stream[256];
  snprintf(stream, sizeof(stream), RS "%s" RS RS "%s " RS, exactly, exactly);
  CHECK(frame_results(stream, strlen(exactly), results, sizeof(results)) == EXIT_SUCCESS);
  CHECK(strcmp(results, "RL") == 0);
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
    length += (size_t)snprintf(document + length, size - length, "%s{\"pid\": %u}", i ? "," : "", i + 1);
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
      SNAPSHOT("[]") "\n" SNAPSHOT("[]"), // Two texts, without an RS between them
      SNAPSHOT("[]") " x",
  };
  for (size_t i = 0; i < sizeof(documents) / sizeof(*documents); ++i) {
    struct snapshot snapshot;
    const char *error = NULL;
    CHECK(!snapshot_parse(documents[i], strlen(documents[i]), &snapshot, &error));
    CHECK(error && snapshot.device_count == 0 && !snapshot.devices);
  }
  // Whitespace around the text is no other text
  static const char spaced[] = " \n" SNAPSHOT("[]") "\n\t ";
  struct snapshot snapshot;
  const char *error = NULL;
  CHECK(snapshot_parse(spaced, sizeof(spaced) - 1, &snapshot, &error));
  snapshot_free(&snapshot);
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

// The times are read whatever their origin, and left out when they are not
// milliseconds a double holds exactly
static int test_parse_time(void) {
  static const char timed[] = "{\"nvtop_snapshot_format_version\": 1, \"time\": 0, \"unix_time\": 1765000000123,"
                              " \"update_interval\": 99900, \"devices\": []}";
  static const char wrong[] = "{\"nvtop_snapshot_format_version\": 1, \"time\": -1, \"unix_time\": 1e16,"
                              " \"devices\": []}";
  struct snapshot snapshot;
  const char *error = NULL;
  CHECK(snapshot_parse(timed, sizeof(timed) - 1, &snapshot, &error));
  CHECK(snapshot.has_time && snapshot.time == 0 && snapshot.has_unix_time && snapshot.unix_time == 1765000000123ull);
  CHECK(snapshot.has_update_interval && snapshot.update_interval == 99900);
  snapshot_free(&snapshot);
  CHECK(snapshot_parse(wrong, sizeof(wrong) - 1, &snapshot, &error));
  CHECK(!snapshot.has_time && !snapshot.has_unix_time);
  snapshot_free(&snapshot);
  // An update_interval outside the range of nvtop -d is left out
  static const char *const absurd[] = {"99", "100000", "-1", "\"1000\""};
  for (size_t i = 0; i < sizeof(absurd) / sizeof(absurd[0]); ++i) {
    char document[128];
    snprintf(document, sizeof(document),
             "{\"nvtop_snapshot_format_version\": 1, \"update_interval\": %s, \"devices\": []}", absurd[i]);
    CHECK(snapshot_parse(document, strlen(document), &snapshot, &error) && !snapshot.has_update_interval);
    snapshot_free(&snapshot);
  }
  return EXIT_SUCCESS;
}

// Values of an unexpected kind or out of range are left invalid, like null ones
static int test_parse_unexpected(void) {
  static const char document[] =
      SNAPSHOT("[{\"device_name\": 3, \"gpu_util\": \"42\", \"mem_util\": \"12%\", \"temp\": \"324150\","
               " \"mem_total\": -1, \"power_draw\": true, \"fan_speed\": \"System Fan\", \"fan_rpm\": [1200],"
               " \"gpu_clock\": 4294967296e6, \"mem_clock\": -400000, \"pcie_link_gen\": -1, \"encode\": 150,"
               " \"processes\": [{\"cmdline\": \"no pid\"}, 3, {\"pid\": \"8\"}, {\"pid\": 2147483648}, {\"pid\": -0.3},"
               " {\"pid\": 7, \"user\": 1}]}]");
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
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, pcie_link_gen) && !GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_clock_speed));
  // Percentages are capped at what the meters show
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, encoder_rate) && dynamic->encoder_rate == 100);
  // Only the process with a PID is kept
  CHECK(device->processes_query_succeeded && device->processes_count == 1 && device->processes[0].pid == 7);
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(&device->processes[0], user_name) && !device->processes[0].user_name);
  snapshot_free(&snapshot);
  return EXIT_SUCCESS;
}

// The SI units of the snapshot, read back in the units of the device data and
// rounded to the nearest one
static int test_parse_units(void) {
  static const char document[] =
      SNAPSHOT("[{\"temp\": 324650, \"hotspot_temp\": 324649, \"mem_temp\": 200000,"
               " \"temp_shutdown_threshold\": 273150, \"temp_slowdown_threshold\": 274649.6,"
               " \"gpu_clock\": 1350500000, \"mem_clock\": 1349999999.5,"
               " \"soc_clock\": 800000000, \"pcie_rx\": 1048576, \"pcie_tx\": 1535, \"power_draw\": 250000,"
               " \"fan_rpm\": 12000, \"gpu_util\": 42.5, \"mem_total\": 9007199254740992,"
               " \"nvlink_link_count\": 2, \"nvlink_rx\": 2097152, \"nvlink_tx\": 0}]");
  struct snapshot snapshot;
  const char *error = NULL;
  CHECK(snapshot_parse(document, sizeof(document) - 1, &snapshot, &error));
  CHECK(snapshot.device_count == 1);
  const struct gpu_info *device = &snapshot.devices[0];
  const struct gpuinfo_dynamic_info *dynamic = &device->dynamic_info;
  // Millikelvin to degrees Celsius, rounded once; below 0°C does not fit
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, gpu_temp) && dynamic->gpu_temp == 52);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, gpu_hotspot_temp) && dynamic->gpu_hotspot_temp == 51);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_temp));
  CHECK(GPUINFO_STATIC_FIELD_VALID(&device->static_info, temperature_shutdown_threshold) &&
        device->static_info.temperature_shutdown_threshold == 0);
  CHECK(GPUINFO_STATIC_FIELD_VALID(&device->static_info, temperature_slowdown_threshold) &&
        device->static_info.temperature_slowdown_threshold == 1);
  // Hz to MHz
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, gpu_clock_speed) && dynamic->gpu_clock_speed == 1351);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, mem_clock_speed) && dynamic->mem_clock_speed == 1350);
  CHECK(dynamic->extra_clock_count == 1 && dynamic->extra_clocks[0].speed == 800);
  // Bytes per second to KiB/s
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, pcie_rx) && dynamic->pcie_rx == 1024);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, pcie_tx) && dynamic->pcie_tx == 1);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, nvlink_rx) && dynamic->nvlink_rx == 2048);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, nvlink_tx) && dynamic->nvlink_tx == 0);
  // Already in the units of the device data
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, power_draw) && dynamic->power_draw == 250000);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, fan_rpm) && dynamic->fan_rpm == 12000);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, gpu_util_rate) && dynamic->gpu_util_rate == 43);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, total_memory) && dynamic->total_memory == 1ULL << 53);
  snapshot_free(&snapshot);
  return EXIT_SUCCESS;
}

// The control characters a string can carry through its escapes are replaced:
// C0, DEL and C1 (here U+009B, a CSI on some terminals)
static int test_parse_control_characters(void) {
  static const char document[] =
      "{\"nvtop_snapshot_format_version\": 1, \"host\": \"evil\\u001b]0;x\\u0007\", \"devices\": "
      "[{\"device_name\": \"GPU\\u001b[2J\\nA\", \"vendor\": \"V\\b\\t\\u007f\","
      " \"ai\\u0007_clock\": 5000000, \"secondary_clocks\": [\"ai\\u0007\"],"
      " \"processes\": [{\"pid\": 7, \"cmdline\": \"run\\u009b31m \\u00e9\", \"user\": \"\\r\\u0000x\"}]}]}";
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
static const enum plot_information *roundtrip_npu_default_plots(const struct gpu_info *gpu_info, unsigned *count) {
  (void)gpu_info;
  static const enum plot_information plots[] = {plot_gpu_rate, plot_hvx_util_rate};
  *count = 2;
  return plots;
}
static struct gpu_vendor roundtrip_npu_vendor = {
    .name = "QCOM-NPU", .processing_unit = gpu_processing_unit_npu, .default_plots = roundtrip_npu_default_plots};
// What the backend of the GPU answers, as if it was itself read back
static struct gpuinfo_imported roundtrip_imported;
static struct gpu_info roundtrip_devices[2];
static struct gpu_process roundtrip_processes[3];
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
  static_info->reserved_memory_region_count = 2;
  static_info->reserved_memory_regions[0] = (struct gpuinfo_reserved_memory_region){.id = 1, .name = "PRE_OS_DISP_FW",
                                                                                 .size = 288ULL << 20};
  static_info->reserved_memory_regions[1] = (struct gpuinfo_reserved_memory_region){.id = 99, .name = "UN\"KNOWN",
                                                                                 .size = 4ULL << 30};
  snprintf(gpu->pdev, sizeof(gpu->pdev), "0000:03:00.0");
  SET_GPUINFO_STATIC(static_info, max_pcie_gen, 4);
  SET_GPUINFO_STATIC(static_info, n_shared_cores, 4096);
  SET_GPUINFO_STATIC(static_info, temperature_slowdown_threshold, 87);
  SET_GPUINFO_STATIC(static_info, temperature_mem_max_threshold, 95);
  static_info->encode_decode_shared = true;
  static_info->mem_temp_sensor = true;
  static_info->ecc_supported = true;
  SET_GPUINFO_STATIC(static_info, nvlink_link_count, 18);
  SET_GPUINFO_STATIC(static_info, nvlink_version, 4);
  roundtrip_imported = (struct gpuinfo_imported){.vendor_name = "NVIDIA"};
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
  SET_GPUINFO_DYNAMIC(dynamic, nvlink_rx, 2048);
  SET_GPUINFO_DYNAMIC(dynamic, nvlink_tx, 1024);
  // The ECC data errors not reported
  SET_GPUINFO_DYNAMIC(dynamic, nvlink_flit_errors, 5);
  SET_GPUINFO_DYNAMIC(dynamic, nvlink_crc_errors, 6);
  SET_GPUINFO_DYNAMIC(dynamic, total_memory, 16ULL << 30);
  SET_GPUINFO_DYNAMIC(dynamic, used_memory, 3ULL << 30);
  SET_GPUINFO_DYNAMIC(dynamic, reserved_memory, 0);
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
  gpu->processes_count = 3;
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
  SET_GPUINFO_PROCESS(process, cpu_time, 12.345);
  SET_GPUINFO_PROCESS(process, elapsed_time, 98765.432);
  SET_GPUINFO_PROCESS(process, cpu_memory_res, 3ul << 30);
  process = &roundtrip_processes[1];
  process->pid = 17;
  process->sriov_function = 1;
  process->type = gpu_process_compute;
  process = &roundtrip_processes[2];
  process->pid = 23;
  process->type = gpu_process_idle;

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

static int check_roundtrip(const char *host) {
  LIST_HEAD(devices);
  fill_roundtrip_devices(&devices);
  nvtop_interface_option filter = {.show_graphical_processes = true,
                                   .show_compute_processes = true,
                                   .show_video_processes = true,
                                   .show_idle_processes = true,
                                   .show_unknown_processes = true};
  char *text = NULL;
  size_t text_length = 0;
  FILE *output = open_memstream(&text, &text_length);
  CHECK(output);
  // A host with a quote to escape, or none, which is left out, with the times
  // or without them
  const struct snapshot_time time = {.time = 5, .unix_time = 1765000000123ull, .update_interval = 2000};
  print_snapshot_record(output, host ? &time : NULL, host, &devices, false, &filter);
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
  CHECK(snapshot.has_time == (host != NULL) && snapshot.has_unix_time == (host != NULL));
  CHECK(!host || (snapshot.time == 5 && snapshot.unix_time == 1765000000123ull && snapshot.has_update_interval &&
                  snapshot.update_interval == 2000));

  const struct gpu_info *gpu = &snapshot.devices[0];
  const struct gpuinfo_static_info *static_info = &gpu->static_info;
  CHECK(GPUINFO_STATIC_FIELD_VALID(static_info, device_name) && strcmp(static_info->device_name, "GPU \"A\"") == 0);
  CHECK(!GPUINFO_STATIC_FIELD_VALID(static_info, device_architecture));
  CHECK(GPUINFO_STATIC_FIELD_VALID(static_info, memory_type) && strcmp(static_info->memory_type, "GDDR6") == 0);
  CHECK(static_info->reserved_memory_region_count == 2);
  CHECK(static_info->reserved_memory_regions[0].id == 1 && static_info->reserved_memory_regions[0].size == 288ULL << 20);
  CHECK(strcmp(static_info->reserved_memory_regions[0].name, "PRE_OS_DISP_FW") == 0);
  CHECK(static_info->reserved_memory_regions[1].id == 99 && static_info->reserved_memory_regions[1].size == 4ULL << 30);
  CHECK(strcmp(static_info->reserved_memory_regions[1].name, "UN\"KNOWN") == 0);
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
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, reserved_memory) && dynamic->reserved_memory == 0);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, pcie_rx) && dynamic->pcie_rx == 1024);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, pcie_link_width) && dynamic->pcie_link_width == 16);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, ecc_uncorrected) && dynamic->ecc_uncorrected == 2);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, ecc_corrected));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, extra_clocks) && dynamic->extra_clock_count == 2);
  CHECK(strcmp(dynamic->extra_clocks[0].name, "soc") == 0 && dynamic->extra_clocks[0].speed == 800);
  CHECK(!dynamic->extra_clocks[0].secondary);
  CHECK(strcmp(dynamic->extra_clocks[1].name, "fclk") == 0 && dynamic->extra_clocks[1].speed == 1600);
  CHECK(dynamic->extra_clocks[1].secondary);
  // What the vendor gives, ECC support and NVLink
  const struct gpuinfo_imported *imported = gpu->imported;
  CHECK(imported && strcmp(imported->vendor_name, "NVIDIA") == 0 && strcmp(gpuinfo_vendor_name(gpu), "NVIDIA") == 0);
  CHECK(imported->processing_unit == gpu_processing_unit_gpu && static_info->ecc_supported);
  CHECK(GPUINFO_STATIC_FIELD_VALID(static_info, nvlink_link_count) && static_info->nvlink_link_count == 18);
  CHECK(GPUINFO_STATIC_FIELD_VALID(static_info, nvlink_version) && static_info->nvlink_version == 4);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, nvlink_rx) && dynamic->nvlink_rx == 2048);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, nvlink_tx) && dynamic->nvlink_tx == 1024);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, nvlink_flit_errors) && dynamic->nvlink_flit_errors == 5);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(dynamic, nvlink_crc_errors) && dynamic->nvlink_crc_errors == 6);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(dynamic, nvlink_ecc_errors));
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

  CHECK(gpu->processes_query_succeeded && gpu->processes_count == 3);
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
  CHECK(GPUINFO_PROCESS_FIELD_VALID(process, cpu_time) && process->cpu_time == 12.345);
  CHECK(GPUINFO_PROCESS_FIELD_VALID(process, elapsed_time) && process->elapsed_time == 98765.432);
  CHECK(GPUINFO_PROCESS_FIELD_VALID(process, cpu_memory_res) && process->cpu_memory_res == 3ul << 30);
  process = &gpu->processes[1];
  CHECK(process->pid == 17 && process->sriov_function == 1 && process->type == gpu_process_compute);
  CHECK(gpu->processes[2].pid == 23 && gpu->processes[2].type == gpu_process_idle);
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(process, cmdline) && !process->cmdline);
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(process, cpu_usage) && !GPUINFO_PROCESS_FIELD_VALID(process, cpu_time) &&
        !GPUINFO_PROCESS_FIELD_VALID(process, elapsed_time) && !GPUINFO_PROCESS_FIELD_VALID(process, cpu_memory_res));

  const struct gpu_info *npu = &snapshot.devices[1];
  CHECK(!GPUINFO_STATIC_FIELD_VALID(&npu->static_info, device_name) && npu->pdev[0] == '\0');
  CHECK(npu->static_info.integrated_graphics && npu->static_info.memory_shared_with_host);
  CHECK(npu->static_info.reserved_memory_region_count == 0);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&npu->dynamic_info, reserved_memory));
  CHECK(npu->static_info.auxiliary_utilization == gpuinfo_auxiliary_utilization_hvx_hmx);
  CHECK(strcmp(gpuinfo_vendor_name(npu), "QCOM-NPU") == 0);
  CHECK(npu->imported->processing_unit == gpu_processing_unit_npu);
  // The default charts of its backend, and none for a backend that leaves those of nvtop
  CHECK(npu->imported->has_default_plots && npu->imported->default_plots_count == 2 &&
        npu->imported->default_plots[0] == plot_gpu_rate && npu->imported->default_plots[1] == plot_hvx_util_rate);
  unsigned count;
  CHECK(!snapshot.devices[0].imported->has_default_plots && !gpuinfo_default_plots(&snapshot.devices[0], &count) &&
        count == 0);
  CHECK(!npu->static_info.ecc_supported && !GPUINFO_STATIC_FIELD_VALID(&npu->static_info, nvlink_link_count));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&npu->dynamic_info, nvlink_flit_errors));
  CHECK(!npu->static_info.mem_temp_sensor);
  CHECK(npu->runtime_state == gpu_runtime_state_suspended);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&npu->dynamic_info, hvx_util_rate) && npu->dynamic_info.hvx_util_rate == 41);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&npu->dynamic_info, hmx_util_rate));
  // An integrated device without a fan reading has none
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&npu->dynamic_info, fan_speed));
  CHECK(npu->dynamic_info.system_free_memory == 20ULL << 30);
  CHECK(npu->processes_query_succeeded && npu->processes_count == 0);

  // Moving a device keeps the list and vendor of the destination
  struct gpu_info destination = {.vendor = &roundtrip_vendor};
  INIT_LIST_HEAD(&destination.list);
  snapshot_move_device(&destination, &snapshot.devices[0]);
  CHECK(destination.vendor == &roundtrip_vendor && destination.list.next == &destination.list);
  CHECK(destination.processes_count == 3 && snapshot.devices[0].processes_count == 0);
  CHECK(!snapshot.devices[0].processes && !snapshot.devices[0].sriov_functions);
  // The interface empties the process list of an unmonitored device this way:
  // its processes must still be freed (checked by the leak sanitizer)
  destination.processes_count = 0;
  snapshot_clear_device(&destination);
  snapshot_free(&snapshot);
  return EXIT_SUCCESS;
}

// The writer leaves out what has no value, but a null is read like a missing key
static int test_parse_nulls(void) {
  static const char document[] =
      SNAPSHOT("[{\"device_name\": null, \"vendor\": null, \"processing_unit\": null, \"default_charts\": null,"
               " \"pci\": null,"
               " \"integrated_graphics\": null, \"auxiliary_utilization\": null, \"hvx\": 3, \"gpu_util\": null,"
               " \"temp\": null, \"mem_total\": null, \"nvlink_link_count\": null, \"secondary_clocks\": null,"
               " \"sriov_functions\": null, \"processes\": [null, {\"pid\": 7, \"cmdline\": null, \"kind\": null,"
               " \"user\": null, \"gpu_usage\": null}]},"
               " {\"auxiliary_utilization\": \"other\", \"processes\": null},"
               " {\"auxiliary_utilization\": \"hvx_hmx\"}]");
  struct snapshot snapshot;
  const char *error = NULL;
  CHECK(snapshot_parse(document, sizeof(document) - 1, &snapshot, &error));
  CHECK(snapshot.device_count == 3);
  const struct gpu_info *device = &snapshot.devices[0];
  CHECK(!GPUINFO_STATIC_FIELD_VALID(&device->static_info, device_name));
  CHECK(!GPUINFO_STATIC_FIELD_VALID(&device->static_info, nvlink_link_count));
  CHECK(!device->static_info.integrated_graphics && device->pdev[0] == '\0');
  CHECK(!device->imported->has_default_plots);
  // Only the key itself chooses the HVX and HMX meters, not an HVX reading
  CHECK(device->static_info.auxiliary_utilization == gpuinfo_auxiliary_utilization_encode_decode);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, gpu_util_rate));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, gpu_temp));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, total_memory));
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, extra_clocks));
  CHECK(!device->sriov_functions && device->sriov_function_count == 0);
  CHECK(device->processes_query_succeeded && device->processes_count == 1);
  const struct gpu_process *process = &device->processes[0];
  CHECK(process->pid == 7 && process->type == gpu_process_unknown);
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(process, cmdline) && !GPUINFO_PROCESS_FIELD_VALID(process, user_name));
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(process, gpu_usage));
  CHECK(snapshot.devices[1].static_info.auxiliary_utilization == gpuinfo_auxiliary_utilization_encode_decode);
  CHECK(!snapshot.devices[1].processes_query_succeeded);
  CHECK(snapshot.devices[2].static_info.auxiliary_utilization == gpuinfo_auxiliary_utilization_hvx_hmx);
  snapshot_free(&snapshot);
  return EXIT_SUCCESS;
}

// CPU and elapsed times are read in milliseconds, left invalid when negative,
// malformed or past the supported range
static int test_parse_cpu_time(void) {
  static const char document[] =
      SNAPSHOT("[{\"processes\": ["
               "{\"pid\": 1, \"cpu_time_ms\": 12345, \"elapsed_ms\": 67890},"
               "{\"pid\": 2, \"cpu_time_ms\": 0},"
               "{\"pid\": 3, \"cpu_time_ms\": -1, \"elapsed_ms\": -1},"
               "{\"pid\": 4, \"cpu_time_ms\": 1e999},"
               "{\"pid\": 5, \"cpu_time_ms\": 1e300},"
               "{\"pid\": 6, \"cpu_time_ms\": 1000000000000001},"
               "{\"pid\": 7, \"cpu_time_ms\": \"5\"},"
               "{\"pid\": 8, \"cpu_time_ms\": 1000000000000000, \"elapsed_ms\": 1000000000000001}]}]");
  struct snapshot snapshot;
  const char *error = NULL;
  CHECK(snapshot_parse(document, sizeof(document) - 1, &snapshot, &error));
  CHECK(snapshot.device_count == 1);
  const struct gpu_info *device = &snapshot.devices[0];
  CHECK(device->processes_query_succeeded && device->processes_count == 8);
  const struct gpu_process *process = &device->processes[0];
  CHECK(GPUINFO_PROCESS_FIELD_VALID(process, cpu_time) && process->cpu_time == 12.345);
  CHECK(GPUINFO_PROCESS_FIELD_VALID(process, elapsed_time) && process->elapsed_time == 67.89);
  process = &device->processes[1];
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(process, elapsed_time));
  CHECK(GPUINFO_PROCESS_FIELD_VALID(process, cpu_time) && process->cpu_time == 0.);
  for (unsigned i = 2; i < 7; ++i)
    CHECK(!GPUINFO_PROCESS_FIELD_VALID(&device->processes[i], cpu_time));
  process = &device->processes[7];
  CHECK(GPUINFO_PROCESS_FIELD_VALID(process, cpu_time) && process->cpu_time == 1e12);
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(&device->processes[2], elapsed_time));
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(process, elapsed_time));
  snapshot_free(&snapshot);
  return EXIT_SUCCESS;
}

// The writer keeps CPU and elapsed times finite, nonnegative, rounded to
// milliseconds and within the supported range
static int test_write_cpu_time(void) {
  LIST_HEAD(devices);
  fill_roundtrip_devices(&devices);
  struct gpu_process processes[6] = {0};
  const double times[] = {-5., NAN, INFINITY, NVTOP_PROCESS_TIME_MAX_SECONDS * 2., 0.0006, 12.3456};
  for (unsigned i = 0; i < sizeof(times) / sizeof(*times); ++i) {
    processes[i].pid = 100 + i;
    processes[i].type = gpu_process_compute;
    SET_GPUINFO_PROCESS(&processes[i], cpu_time, times[i]);
    SET_GPUINFO_PROCESS(&processes[i], elapsed_time, times[i]);
  }
  roundtrip_devices[0].processes = processes;
  roundtrip_devices[0].processes_count = sizeof(processes) / sizeof(*processes);
  char *text = NULL;
  size_t text_length = 0;
  FILE *output = open_memstream(&text, &text_length);
  CHECK(output);
  print_snapshot_record(output, NULL, NULL, &devices, false, NULL);
  CHECK(fclose(output) == 0);
  // Each process object is checked on its own, so a missing field cannot be
  // covered by the value of another process
  struct snapshot_framer framer;
  snapshot_framer_init(&framer, 1 << 20);
  CHECK(snapshot_framer_append(&framer, text, text_length));
  const char *document;
  size_t length;
  CHECK(snapshot_framer_next(&framer, &document, &length) == snapshot_frame_ready);
  cJSON *root = cJSON_ParseWithLength(document, length);
  snapshot_framer_free(&framer);
  CHECK(root);
  const cJSON *written = cJSON_GetObjectItemCaseSensitive(
      cJSON_GetArrayItem(cJSON_GetObjectItemCaseSensitive(root, "devices"), 0), "processes");
  const double expected[] = {0., 0., 0., (double)NVTOP_PROCESS_TIME_MAX_MILLISECONDS, 1., 12346.};
  CHECK(cJSON_GetArraySize(written) == (int)(sizeof(expected) / sizeof(*expected)));
  bool seen[sizeof(expected) / sizeof(*expected)] = {false};
  const cJSON *object;
  cJSON_ArrayForEach(object, written) {
    const cJSON *pid = cJSON_GetObjectItemCaseSensitive(object, "pid");
    const cJSON *cpu_time = cJSON_GetObjectItemCaseSensitive(object, "cpu_time_ms");
    const cJSON *elapsed = cJSON_GetObjectItemCaseSensitive(object, "elapsed_ms");
    CHECK(cJSON_IsNumber(pid) && pid->valuedouble >= 100. &&
          pid->valuedouble < 100. + sizeof(expected) / sizeof(*expected));
    unsigned index = (unsigned)pid->valuedouble - 100;
    CHECK(!seen[index]);
    seen[index] = true;
    CHECK(cJSON_IsNumber(cpu_time) && cpu_time->valuedouble == expected[index]);
    CHECK(cJSON_IsNumber(elapsed) && elapsed->valuedouble == expected[index]);
  }
  cJSON_Delete(root);
  free(text);
  return EXIT_SUCCESS;
}

// The default charts keep the known metrics once, in their order, an empty
// list chooses no chart, and one without a known metric leaves those of nvtop
static int test_parse_default_charts(void) {
  static const char document[] =
      SNAPSHOT("[{\"default_charts\": [\"temperature\", \"bogus\", 3, \"temperature\", \"gpuRate\"]},"
               " {\"default_charts\": []}, {\"default_charts\": \"gpuRate\"},"
               " {\"default_charts\": [\"npuRate\", null]}]");
  struct snapshot snapshot;
  const char *error = NULL;
  CHECK(snapshot_parse(document, sizeof(document) - 1, &snapshot, &error));
  CHECK(snapshot.device_count == 4);
  unsigned count;
  const enum plot_information *plots = gpuinfo_default_plots(&snapshot.devices[0], &count);
  CHECK(plots && count == 2 && plots[0] == plot_gpu_temperature && plots[1] == plot_gpu_rate);
  plots = gpuinfo_default_plots(&snapshot.devices[1], &count);
  CHECK(plots && count == 0);
  CHECK(!gpuinfo_default_plots(&snapshot.devices[2], &count) && count == 0);
  CHECK(!gpuinfo_default_plots(&snapshot.devices[3], &count) && count == 0);
  snapshot_free(&snapshot);
  return EXIT_SUCCESS;
}

// Every process type is written and read back as itself
static int test_roundtrip_types(void) {
  const enum gpu_process_type types[] = {gpu_process_unknown,
                                         gpu_process_idle,
                                         gpu_process_graphical,
                                         gpu_process_compute,
                                         gpu_process_video,
                                         gpu_process_graphical_compute,
                                         (enum gpu_process_type)(gpu_process_graphical | gpu_process_video),
                                         (enum gpu_process_type)(gpu_process_compute | gpu_process_video),
                                         gpu_process_all_work};
  for (size_t i = 0; i < sizeof(types) / sizeof(*types); ++i) {
    LIST_HEAD(devices);
    fill_roundtrip_devices(&devices);
    roundtrip_processes[0].type = types[i];
    char *text = NULL;
    size_t text_length = 0;
    FILE *output = open_memstream(&text, &text_length);
    CHECK(output);
    // Without filter, every process is written
    print_snapshot_record(output, NULL, NULL, &devices, false, NULL);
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
    CHECK(snapshot.devices[0].processes_count == 3 && snapshot.devices[0].processes[0].type == types[i]);
    snapshot_free(&snapshot);
  }
  return EXIT_SUCCESS;
}

static int test_roundtrip(void) { return check_roundtrip("server \"a\""); }
static int test_roundtrip_no_host(void) { return check_roundtrip(NULL); }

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
    {"framer_updates", test_framer_updates},
    {"framer_too_large", test_framer_too_large},
    {"parse_limits", test_parse_limits},
    {"parse_invalid", test_parse_invalid},
    {"parse_format", test_parse_format},
    {"parse_time", test_parse_time},
    {"parse_unexpected", test_parse_unexpected},
    {"parse_nulls", test_parse_nulls},
    {"parse_default_charts", test_parse_default_charts},
    {"parse_units", test_parse_units},
    {"parse_no_processes", test_parse_no_processes},
    {"parse_control_characters", test_parse_control_characters},
    {"parse_cpu_time", test_parse_cpu_time},
    {"write_cpu_time", test_write_cpu_time},
    {"roundtrip", test_roundtrip},
    {"roundtrip_no_host", test_roundtrip_no_host},
    {"roundtrip_types", test_roundtrip_types},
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
