/* SPDX-License-Identifier: GPL-3.0-or-later */
// The replay mode of nvtop.c, without a terminal: matching the devices of the
// updates, and taking the updates from a pipe or a file
#define main nvtop_main
#include "../src/nvtop.c"
#undef main

#include "nvtop/interface_internal_common.h"
#include "nvtop/interface_ring_buffer.h"

#define CHECK(condition)                                                                                               \
  do {                                                                                                                 \
    if (!(condition)) {                                                                                                \
      fprintf(stderr, "%s:%d: %s\n", __FILE__, __LINE__, #condition);                                                  \
      return EXIT_FAILURE;                                                                                             \
    }                                                                                                                  \
  } while (0)

// The label of the shortcut bar last set, and how many times it was
static char shortcut_bar_label[512];
static unsigned shortcut_bar_label_sets;
void __wrap_interface_set_shortcut_bar_label(const char *label);
void __wrap_interface_set_shortcut_bar_label(const char *label) {
  snprintf(shortcut_bar_label, sizeof(shortcut_bar_label), "%s", label);
  shortcut_bar_label_sets++;
}

// An update holding the given list of devices
#define SNAPSHOT(devices) "{\"nvtop_snapshot_format_version\": 1, \"devices\": " devices "}"
// The record separator around each update of nvtop -l
#define RS "\x1e"

// Parses an update holding the given list of devices
static bool parse(const char *devices, struct snapshot *update) {
  static const char format[] = SNAPSHOT("%s");
  size_t size = strlen(devices) + sizeof(format);
  char *document = malloc(size);
  if (!document)
    return false;
  snprintf(document, size, format, devices);
  const char *error;
  bool parsed = snapshot_parse(document, strlen(document), update, &error);
  free(document);
  return parsed;
}

static unsigned gpu_util(const struct gpu_info *device) {
  return GPUINFO_DYNAMIC_FIELD_VALID(&device->dynamic_info, gpu_util_rate) ? device->dynamic_info.gpu_util_rate : 1000;
}

// The devices of the first update, as run_replay_mode sets them
static bool first_devices(const char *document, struct gpu_info devices[], unsigned count) {
  struct snapshot update;
  if (!parse(document, &update) || update.device_count != count)
    return false;
  for (unsigned i = 0; i < count; ++i)
    replay_take_device(&devices[i], &update.devices[i]);
  snapshot_free(&update);
  return true;
}

static bool apply(const char *document, struct gpu_info devices[], unsigned count, struct replay_input *input) {
  struct snapshot update;
  if (!parse(document, &update))
    return false;
  // The devices that match none are left out
  replay_apply_update(devices, &count, false, &update, input);
  snapshot_free(&update);
  return true;
}

static void clear_devices(struct gpu_info devices[], unsigned count) {
  for (unsigned i = 0; i < count; ++i)
    snapshot_clear_device(&devices[i]);
}

// Same PCI address and name, whatever their order in the update
static int test_match_order(void) {
  struct gpu_info devices[2] = {0};
  struct replay_input input = {0};
  CHECK(first_devices("[{\"device_name\": \"A\", \"pci\": \"0000:01:00.0\", \"gpu_util\": 10},"
                      " {\"device_name\": \"B\", \"pci\": \"0000:02:00.0\", \"gpu_util\": 20}]",
                      devices, 2));
  CHECK(apply("[{\"device_name\": \"B\", \"pci\": \"0000:02:00.0\", \"gpu_util\": 21},"
              " {\"device_name\": \"A\", \"pci\": \"0000:01:00.0\", \"gpu_util\": 11}]",
              devices, 2, &input));
  CHECK(gpu_util(&devices[0]) == 11 && gpu_util(&devices[1]) == 21);
  CHECK(strcmp(devices[0].static_info.device_name, "A") == 0 && input.unmatched_devices == 0);
  clear_devices(devices, 2);
  return EXIT_SUCCESS;
}

// The GPU% samples a device has in the charts
static unsigned gpu_samples(const struct nvtop_interface *interface, unsigned device) {
  return interface_ring_buffer_data_stored(&interface->saved_data_ring, device, 0);
}

// A device missing from an update has no readings, NVLink ones included, and
// records no sample, and is back with the next update listing it.
static int test_missing_and_extra(void) {
  struct gpu_info devices[2] = {0};
  struct replay_input input = {0};
  CHECK(first_devices("[{\"device_name\": \"A\", \"pci\": \"0000:01:00.0\", \"gpu_util\": 10},"
                      " {\"device_name\": \"B\", \"pci\": \"0000:02:00.0\", \"gpu_util\": 20,"
                      " \"nvlink_link_count\": 18, \"nvlink_version\": 4,"
                      " \"nvlink_rx\": 2097152, \"nvlink_tx\": 1048576,"
                      " \"nvlink_flit_errors\": 5, \"nvlink_crc_errors\": 6, \"nvlink_ecc_errors\": 7,"
                      " \"processes\": [{\"pid\": 7, \"cmdline\": \"job\"}]}]",
                      devices, 2));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&devices[1].dynamic_info, nvlink_rx) &&
        GPUINFO_DYNAMIC_FIELD_VALID(&devices[1].dynamic_info, nvlink_flit_errors));
  // Charts drawing the GPU% of both devices
  LIST_HEAD(shown);
  for (unsigned i = 0; i < 2; ++i)
    list_add_tail(&devices[i].list, &shown);
  nvtop_interface_gpu_opts gpu_opts[2] = {{.to_draw = 1 << plot_gpu_rate}, {.to_draw = 1 << plot_gpu_rate}};
  struct nvtop_interface interface = {.options = {.gpu_specific_opts = gpu_opts}};
  interface_alloc_ring_buffer(2, 1, 8, &interface.saved_data_ring);
  save_current_data_to_ring(&shown, &interface);
  CHECK(gpu_samples(&interface, 0) == 1 && gpu_samples(&interface, 1) == 1);

  CHECK(apply("[{\"device_name\": \"A\", \"pci\": \"0000:01:00.0\", \"gpu_util\": 11}]", devices, 2, &input));
  CHECK(gpu_util(&devices[0]) == 11 && !devices[0].imported->missing);
  CHECK(devices[1].imported && devices[1].imported->missing && gpu_util(&devices[1]) == 1000);
  CHECK(devices[1].processes_count == 0 && strcmp(devices[1].static_info.device_name, "B") == 0);
  // What describes its NVLink stays, not its readings
  const struct gpuinfo_static_info *static_info = &devices[1].static_info;
  CHECK(GPUINFO_STATIC_FIELD_VALID(static_info, nvlink_link_count) && static_info->nvlink_link_count == 18);
  CHECK(GPUINFO_STATIC_FIELD_VALID(static_info, nvlink_version) && static_info->nvlink_version == 4);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&devices[1].dynamic_info, nvlink_rx) &&
        !GPUINFO_DYNAMIC_FIELD_VALID(&devices[1].dynamic_info, nvlink_flit_errors));
  save_current_data_to_ring(&shown, &interface);
  CHECK(gpu_samples(&interface, 0) == 2 && gpu_samples(&interface, 1) == 1);

  CHECK(apply("[{\"device_name\": \"A\", \"pci\": \"0000:01:00.0\", \"processes\": []},"
              " {\"device_name\": \"C\", \"pci\": \"0000:03:00.0\"},"
              " {\"device_name\": \"B\", \"pci\": \"0000:02:00.0\", \"gpu_util\": 22}]",
              devices, 2, &input));
  // Left out, C is not counted: it joins once devices can be added
  CHECK(!devices[1].imported->missing && gpu_util(&devices[1]) == 22 && input.unmatched_devices == 0);
  // Listed without a single reading, as the aggregator writes a source it
  // lost, A is shown like a missing device and records no sample, even with
  // its empty process list
  CHECK(devices[0].imported->missing && strcmp(devices[0].static_info.device_name, "A") == 0);
  save_current_data_to_ring(&shown, &interface);
  CHECK(gpu_samples(&interface, 0) == 2 && gpu_samples(&interface, 1) == 2);
  interface_free_ring_buffer(&interface.saved_data_ring);
  clear_devices(devices, 2);
  return EXIT_SUCCESS;
}

// Devices without a PCI address are matched by position, and a device at the
// same position with another PCI address is not taken for it
static int test_match_position(void) {
  struct gpu_info devices[2] = {0};
  struct replay_input input = {0};
  CHECK(first_devices("[{\"device_name\": \"NPU\", \"gpu_util\": 1},"
                      " {\"device_name\": \"A\", \"pci\": \"0000:01:00.0\", \"gpu_util\": 2}]",
                      devices, 2));
  CHECK(apply("[{\"device_name\": \"NPU renamed\", \"gpu_util\": 3},"
              " {\"device_name\": \"A\", \"pci\": \"0000:09:00.0\", \"gpu_util\": 4}]",
              devices, 2, &input));
  CHECK(gpu_util(&devices[0]) == 3 && devices[1].imported->missing);
  clear_devices(devices, 2);
  return EXIT_SUCCESS;
}

// A pipe holding stream, whose writer stays open while *writer is >= 0
static bool open_pipe_input(const char *stream, struct replay_input *input, int *writer) {
  int fds[2];
  if (pipe(fds) != 0)
    return false;
  size_t length = strlen(stream);
  bool written = write(fds[1], stream, length) == (ssize_t)length;
  if (writer)
    *writer = fds[1];
  else
    close(fds[1]);
  *input = (struct replay_input){.fd = fds[0], .path = "-"};
  snapshot_framer_init(&input->framer, REPLAY_MAX_UPDATE_LENGTH);
  return written;
}

// The first update listing devices sets them, even with an update without
// devices right after it in the same read. What comes broken is counted. The
// latest update that came with it is pending, without waiting for more input.
static int test_wait_first_update(void) {
  struct replay_input input;
  struct snapshot first;
  int writer;
  static const char stream[] = RS SNAPSHOT("[]") "\n" RS        // No device
      RS "{\n \"devices\": [\n  {\"cmdline\": \"cut"            // Cut in a string
      RS SNAPSHOT("[{\"device_name\": \"X\"}]") "\n" RS         // The first one
          RS SNAPSHOT("[]") "\n" RS RS SNAPSHOT("[{}]") "\n" RS // Others
              RS SNAPSHOT("[{\"gpu_util\": 5}]") "\n" RS;  // Then the latest
  CHECK(open_pipe_input(stream, &input, &writer));
  CHECK(replay_wait_first_update(&input, &first));
  CHECK(first.device_count == 1 && strcmp(first.devices[0].static_info.device_name, "X") == 0);
  CHECK(input.invalid_updates == 1);
  snapshot_free(&first);
  CHECK(input.has_pending && input.pending.device_count == 1 && gpu_util(&input.pending.devices[0]) == 5);
  CHECK(!input.ended);
  // A writer killed in the middle of an update: the end of the input ends it
  static const char cut[] = RS "{\"nvtop_snapshot_format_version\": 1, \"dev";
  CHECK(write(writer, cut, sizeof(cut) - 1) == (ssize_t)(sizeof(cut) - 1));
  close(writer);
  replay_read(&input);
  replay_take_updates(&input, false);
  CHECK(!input.ended && input.invalid_updates == 1);
  replay_read(&input);
  replay_take_updates(&input, false);
  CHECK(input.ended && !input.read_errno && input.invalid_updates == 2);
  replay_close(&input);
  // After a read error, the partial update is dropped rather than read
  CHECK(open_pipe_input(cut, &input, NULL));
  replay_read(&input);
  replay_take_updates(&input, false);
  replay_end(&input, EIO);
  replay_take_updates(&input, false);
  CHECK(input.ended && input.read_errno == EIO && input.invalid_updates == 0 && !input.has_pending);
  replay_close(&input);
  // Without a device, the input ends without a first update
  CHECK(open_pipe_input(RS SNAPSHOT("[]") "\n" RS RS SNAPSHOT("[]") "\n" RS, &input, NULL));
  CHECK(!replay_wait_first_update(&input, &first) && input.ended && !input.framer.not_sequence);
  replay_close(&input);
  // The output of nvtop -s is refused, without waiting for its end
  CHECK(open_pipe_input(SNAPSHOT("[{\"device_name\": \"X\"}]") "\n", &input, &writer));
  CHECK(!replay_wait_first_update(&input, &first) && input.ended && input.framer.not_sequence);
  close(writer);
  replay_close(&input);
  return EXIT_SUCCESS;
}

// A file is read one update at a time
static int test_file_updates(void) {
  char path[] = "/tmp/nvtop-replay-test-XXXXXX";
  int fd = mkstemp(path);
  CHECK(fd >= 0);
  // The last one without the RS after it, which the end of the file closes
  static const char stream[] = RS SNAPSHOT("[{\"gpu_util\": 1}]") "\n" RS RS SNAPSHOT(
      "[{\"gpu_util\": 2}]") "\n" RS RS SNAPSHOT("[{\"gpu_util\": 3}]") "\n";
  CHECK(write(fd, stream, sizeof(stream) - 1) == (ssize_t)(sizeof(stream) - 1));
  close(fd);
  struct replay_input input = {.fd = open(path, O_RDONLY), .path = path, .regular_file = true};
  unlink(path);
  CHECK(input.fd >= 0);
  snapshot_framer_init(&input.framer, REPLAY_MAX_UPDATE_LENGTH);
  for (unsigned expected = 1; expected <= 3; ++expected) {
    replay_next_file_update(&input);
    CHECK(input.has_pending && gpu_util(&input.pending.devices[0]) == expected);
    snapshot_free(&input.pending);
    input.has_pending = false;
  }
  replay_next_file_update(&input);
  CHECK(!input.has_pending && input.ended);
  replay_close(&input);
  return EXIT_SUCCESS;
}

// Local monitoring starts with processes it may signal, whatever the memory
// of its options held before
static int test_local_options(void) {
  struct gpu_info device = {0};
  LIST_HEAD(devices);
  list_add_tail(&device.list, &devices);
  nvtop_interface_option options;
  memset(&options, 0xff, sizeof(options));
  alloc_interface_options_internals(NULL, 1, &devices, &options);
  bool imported = options.imported_processes;
  free(options.gpu_specific_opts);
  free(options.config_file_location);
  CHECK(!imported);
  return EXIT_SUCCESS;
}

// The devices that match none join those shown, in their order of the update,
// and those past REPLAY_MAX_DEVICES are counted
static int test_join(void) {
  static struct gpu_info devices[REPLAY_MAX_DEVICES];
  struct replay_input input = {0};
  CHECK(first_devices("[{\"device_name\": \"A @a\", \"pci\": \"0000:01:00.0\", \"gpu_util\": 10}]", devices, 1));
  unsigned count = 1;
  struct snapshot update;
  // The same GPU at the same address on another host is another device
  CHECK(parse("[{\"device_name\": \"A @b\", \"pci\": \"0000:01:00.0\", \"gpu_util\": 30},"
              " {\"device_name\": \"A @a\", \"pci\": \"0000:01:00.0\", \"gpu_util\": 11},"
              " {\"device_name\": \"C @a\", \"pci\": \"0000:03:00.0\", \"gpu_util\": 40}]",
              &update));
  CHECK(replay_apply_update(devices, &count, true, &update, &input) == 2 && count == 3);
  snapshot_free(&update);
  CHECK(strcmp(devices[0].static_info.device_name, "A @a") == 0 && gpu_util(&devices[0]) == 11);
  CHECK(strcmp(devices[1].static_info.device_name, "A @b") == 0 && gpu_util(&devices[1]) == 30);
  CHECK(strcmp(devices[2].static_info.device_name, "C @a") == 0 && gpu_util(&devices[2]) == 40);
  CHECK(devices[1].imported && !devices[1].imported->missing && input.unmatched_devices == 0);

  // Up to the limit: an update of 64 new devices has room for 61 of them
  char document[REPLAY_MAX_DEVICES * 64 + 16] = "[";
  for (unsigned i = 0; i < REPLAY_MAX_DEVICES; ++i)
    snprintf(document + strlen(document), sizeof(document) - strlen(document), "%s{\"device_name\": \"N%u\"}",
             i ? ", " : "", i);
  strcat(document, "]");
  CHECK(parse(document, &update) && update.device_count == REPLAY_MAX_DEVICES);
  CHECK(replay_apply_update(devices, &count, true, &update, &input) == REPLAY_MAX_DEVICES - 3);
  snapshot_free(&update);
  CHECK(count == REPLAY_MAX_DEVICES && input.unmatched_devices == 3);
  // The devices shown before are missing from it
  CHECK(devices[0].imported->missing && devices[2].imported->missing);
  CHECK(strcmp(devices[3].static_info.device_name, "N0") == 0);
  // Past the limit, the new ones are counted also while none may be added,
  // as while the setup window is open. At a PCI address, they cannot take
  // the place of the device shown that left.
  strcpy(document, "[");
  for (unsigned i = 0; i < REPLAY_MAX_DEVICES; ++i)
    snprintf(document + strlen(document), sizeof(document) - strlen(document), "%s{\"device_name\": \"%s%u\"%s}",
             i ? ", " : "", i < REPLAY_MAX_DEVICES - 4 ? "N" : "X", i,
             i < REPLAY_MAX_DEVICES - 4 ? "" : ", \"pci\": \"0000:09:00.0\"");
  strcat(document, "]");
  CHECK(parse(document, &update) && update.device_count == REPLAY_MAX_DEVICES);
  CHECK(replay_apply_update(devices, &count, false, &update, &input) == 0);
  snapshot_free(&update);
  CHECK(count == REPLAY_MAX_DEVICES && input.unmatched_devices == 4);
  clear_devices(devices, count);

  // Also with room left: of 64 new devices, those past the room are counted
  struct replay_input room_input = {0};
  CHECK(first_devices("[{\"device_name\": \"A\"}, {\"device_name\": \"B\"}, {\"device_name\": \"C\"}]", devices, 3));
  count = 3;
  strcpy(document, "[");
  for (unsigned i = 0; i < REPLAY_MAX_DEVICES; ++i)
    snprintf(document + strlen(document), sizeof(document) - strlen(document),
             "%s{\"device_name\": \"X%u\", \"pci\": \"0000:09:00.0\"}", i ? ", " : "", i);
  strcat(document, "]");
  CHECK(parse(document, &update) && update.device_count == REPLAY_MAX_DEVICES);
  CHECK(replay_apply_update(devices, &count, false, &update, &room_input) == 0);
  snapshot_free(&update);
  CHECK(count == 3 && room_input.unmatched_devices == 3);
  clear_devices(devices, count);
  return EXIT_SUCCESS;
}

// Devices without a PCI address keep their machine when another joins ahead
// of theirs in the update: they are matched by name before position
static int test_join_without_pci(void) {
  struct gpu_info devices[3] = {0};
  struct replay_input input = {0};
  CHECK(first_devices("[{\"device_name\": \"GPU @b\", \"gpu_util\": 20}]", devices, 1));
  unsigned count = 1;
  struct snapshot update;
  CHECK(parse("[{\"device_name\": \"GPU @a\", \"gpu_util\": 10},"
              " {\"device_name\": \"GPU @b\", \"gpu_util\": 21}]",
              &update));
  CHECK(replay_apply_update(devices, &count, true, &update, &input) == 1 && count == 2);
  snapshot_free(&update);
  CHECK(strcmp(devices[0].static_info.device_name, "GPU @b") == 0 && gpu_util(&devices[0]) == 21);
  CHECK(strcmp(devices[1].static_info.device_name, "GPU @a") == 0 && gpu_util(&devices[1]) == 10);
  clear_devices(devices, count);
  return EXIT_SUCCESS;
}

// A device of another machine does not take the place of one missing from
// the update, even at its position with the same PCI address
static int test_join_other_machine(void) {
  struct gpu_info devices[2] = {0};
  struct replay_input input = {0};
  CHECK(first_devices("[{\"device_name\": \"GPU @a\", \"pci\": \"0000:01:00.0\", \"gpu_util\": 10}]", devices, 1));
  unsigned count = 1;
  struct snapshot update;
  CHECK(parse("[{\"device_name\": \"GPU @b\", \"pci\": \"0000:01:00.0\", \"gpu_util\": 30}]", &update));
  CHECK(replay_apply_update(devices, &count, true, &update, &input) == 1 && count == 2);
  snapshot_free(&update);
  CHECK(strcmp(devices[0].static_info.device_name, "GPU @a") == 0 && devices[0].imported->missing);
  CHECK(strcmp(devices[1].static_info.device_name, "GPU @b") == 0 && gpu_util(&devices[1]) == 30);
  clear_devices(devices, count);
  return EXIT_SUCCESS;
}

// The shortcut bar names the host of the updates, or else the input
static int test_label(void) {
  struct replay_input input = {.path = "rec.json"};
  struct snapshot update;
  const char *error;
  static const char server_a[] = "{\"nvtop_snapshot_format_version\": 1, \"host\": \"server-a\", \"devices\": []}";
  CHECK(snapshot_parse(server_a, sizeof(server_a) - 1, &update, &error));
  replay_set_label(&input, &update, true);
  CHECK(strcmp(shortcut_bar_label, "replaying @server-a") == 0 && shortcut_bar_label_sets == 1);
  // Only a change of host sets it again
  replay_set_label(&input, &update, false);
  CHECK(shortcut_bar_label_sets == 1);
  snapshot_free(&update);
  static const char no_host[] = "{\"nvtop_snapshot_format_version\": 1, \"host\": null, \"devices\": []}";
  CHECK(snapshot_parse(no_host, sizeof(no_host) - 1, &update, &error));
  replay_set_label(&input, &update, false);
  CHECK(strcmp(shortcut_bar_label, "replay rec.json") == 0 && shortcut_bar_label_sets == 2);
  snapshot_free(&update);
  // Without a host from the start, as from the aggregator, and from stdin
  input = (struct replay_input){.path = "-"};
  CHECK(parse("[]", &update));
  replay_set_label(&input, &update, true);
  CHECK(strcmp(shortcut_bar_label, "replay stdin") == 0 && shortcut_bar_label_sets == 3);
  snapshot_free(&update);
  return EXIT_SUCCESS;
}

static const struct {
  const char *name;
  int (*run)(void);
} tests[] = {
    {"match_order", test_match_order},
    {"missing_and_extra", test_missing_and_extra},
    {"match_position", test_match_position},
    {"wait_first_update", test_wait_first_update},
    {"file_updates", test_file_updates},
    {"local_options", test_local_options},
    {"join", test_join},
    {"join_without_pci", test_join_without_pci},
    {"join_other_machine", test_join_other_machine},
    {"label", test_label},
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
