/* SPDX-License-Identifier: GPL-3.0-or-later */
// The replay mode of nvtop, without a terminal: matching the devices of the
// updates, and taking the updates from a pipe or a file
#define main nvtop_main
#include "../src/nvtop.c"
#include "../src/nvtop_monitor.c"
#include "../src/nvtop_replay.c"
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
  snapshot_framer_init(&input->framer, SNAPSHOT_MAX_UPDATE_LENGTH);
  return written;
}

// The first update listing devices sets them, even with an update without
// devices right after it in the same read. What comes broken is counted.
// Without a time, the latest update that came with it is due at once, without
// waiting for more input.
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
  nvtop_time now;
  nvtop_get_current_time(&now);
  replay_advance(&input, now);
  CHECK(input.has_pending && input.pending.device_count == 1 && gpu_util(&input.pending.devices[0]) == 5);
  CHECK(!input.ended && !input.has_held);
  // A writer killed in the middle of an update: the end of the input ends it
  static const char cut[] = RS "{\"nvtop_snapshot_format_version\": 1, \"dev";
  CHECK(write(writer, cut, sizeof(cut) - 1) == (ssize_t)(sizeof(cut) - 1));
  close(writer);
  // A pipe is read once per call: the end comes with the next one
  replay_advance(&input, now);
  CHECK(!input.ended);
  replay_advance(&input, now);
  CHECK(input.ended && !input.read_errno && input.invalid_updates == 2);
  replay_close(&input);
  // After a read error, the partial update is dropped rather than read
  CHECK(open_pipe_input(cut, &input, NULL));
  replay_read(&input);
  replay_end(&input, EIO);
  replay_advance(&input, now);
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

// A pipe always readable, of updates without a time, is read once per call:
// the interface still refreshes and reads the keys between the reads
static int test_busy_pipe(void) {
#ifdef F_SETPIPE_SZ
  int fds[2];
  CHECK(pipe(fds) == 0);
  // More than one read takes, without the writer waiting
  CHECK(fcntl(fds[1], F_SETPIPE_SZ, 1 << 20) >= (1 << 18));
  static const char update[] = RS SNAPSHOT("[{\"gpu_util\": 7}]") "\n" RS;
  size_t written = 0;
  while (written < (1 << 17)) {
    CHECK(write(fds[1], update, sizeof(update) - 1) == (ssize_t)(sizeof(update) - 1));
    written += sizeof(update) - 1;
  }
  struct replay_input input = {.fd = fds[0], .path = "-"};
  snapshot_framer_init(&input.framer, SNAPSHOT_MAX_UPDATE_LENGTH);
  nvtop_time now;
  nvtop_get_current_time(&now);
  replay_advance(&input, now);
  CHECK(input.has_pending && gpu_util(&input.pending.devices[0]) == 7);
  CHECK(replay_readable_now(&input) && !input.starved);
  // The next calls read the rest, then wait for the writer
  unsigned calls = 1;
  while (replay_readable_now(&input) && calls < 100) {
    replay_advance(&input, now);
    calls++;
  }
  CHECK(!replay_readable_now(&input) && calls >= 2);
  replay_advance(&input, now);
  CHECK(input.starved && !input.ended);
  close(fds[1]);
  replay_close(&input);
#endif
  return EXIT_SUCCESS;
}

// A file without times is read one update per interval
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
  snapshot_framer_init(&input.framer, SNAPSHOT_MAX_UPDATE_LENGTH);
  nvtop_time now;
  nvtop_get_current_time(&now);
  for (unsigned expected = 1; expected <= 3; ++expected) {
    replay_advance(&input, now);
    CHECK(input.has_pending && gpu_util(&input.pending.devices[0]) == expected);
    snapshot_free(&input.pending);
    input.has_pending = false;
  }
  replay_advance(&input, now);
  CHECK(!input.has_pending && !input.has_held && input.ended);
  replay_close(&input);
  return EXIT_SUCCESS;
}

// An update of the given time, in milliseconds, and GPU%
#define TIMED(time, util)                                                                                              \
  RS "{\"nvtop_snapshot_format_version\": 1, \"time\": " #time ", \"devices\": [{\"gpu_util\": " #util "}]}" RS

// The same, from a writer telling it writes every 0.1 s
#define TIMED_EVERY_100(time, util)                                                                                    \
  RS "{\"nvtop_snapshot_format_version\": 1, \"time\": " #time ", \"update_interval\": 100, \"devices\": "             \
     "[{\"gpu_util\": " #util "}]}" RS

// A file holding stream
static bool open_file_input(const char *stream, struct replay_input *input) {
  char path[] = "/tmp/nvtop-replay-test-XXXXXX";
  int fd = mkstemp(path);
  if (fd < 0)
    return false;
  size_t length = strlen(stream);
  bool written = write(fd, stream, length) == (ssize_t)length;
  close(fd);
  *input = (struct replay_input){.fd = open(path, O_RDONLY), .path = "file", .regular_file = true};
  unlink(path);
  snapshot_framer_init(&input->framer, SNAPSHOT_MAX_UPDATE_LENGTH);
  return written && input->fd >= 0;
}

// t0 + milliseconds
static nvtop_time at(nvtop_time t0, unsigned milliseconds) {
  long nanoseconds = t0.tv_nsec + (long)(milliseconds % 1000) * 1000000;
  return (nvtop_time){t0.tv_sec + milliseconds / 1000 + nanoseconds / 1000000000l, nanoseconds % 1000000000l};
}

static unsigned pending_util(struct replay_input *input) {
  unsigned util = input->has_pending ? gpu_util(&input->pending.devices[0]) : 0;
  if (input->has_pending)
    snapshot_free(&input->pending);
  input->has_pending = false;
  return util;
}

// The updates are due when the local time since the first advanced as much as
// theirs: the latest due is pending, those late are due at once, the last of
// them being the one shown, and the pace starts again from an update whose
// time went back. From a file too.
static int test_pace(void) {
  static const char stream[] =
      TIMED(1000, 1) TIMED(1500, 2) TIMED(2000, 3) TIMED(2500, 4) TIMED(3000, 5) TIMED(900, 6) TIMED(1000, 7);
  for (unsigned file = 0; file < 2; ++file) {
    struct replay_input input;
    char path[] = "/tmp/nvtop-replay-test-XXXXXX";
    if (file) {
      int fd = mkstemp(path);
      CHECK(fd >= 0);
      CHECK(write(fd, stream, sizeof(stream) - 1) == (ssize_t)(sizeof(stream) - 1));
      close(fd);
      input = (struct replay_input){.fd = open(path, O_RDONLY), .path = path, .regular_file = true};
      unlink(path);
      CHECK(input.fd >= 0);
      snapshot_framer_init(&input.framer, SNAPSHOT_MAX_UPDATE_LENGTH);
    } else {
      CHECK(open_pipe_input(stream, &input, NULL));
    }
    struct snapshot first;
    CHECK(replay_wait_first_update(&input, &first) && first.has_time && first.time == 1000);
    snapshot_free(&first);
    nvtop_time t0 = input.local_start;
    replay_advance(&input, at(t0, 499));
    CHECK(pending_util(&input) == 0 && input.has_held);
    replay_advance(&input, at(t0, 500));
    CHECK(pending_util(&input) == 2);
    // Late, after a stall: 2000 and 2500 are due, only the last is shown,
    // and 3000 is not due yet
    replay_advance(&input, at(t0, 1700));
    CHECK(pending_util(&input) == 4 && input.has_held && input.held.time == 3000);
    // 3000 is due, and 900 at once, its time going back, but not 1000
    replay_advance(&input, at(t0, 2000));
    CHECK(pending_util(&input) == 6 && input.has_held);
    replay_advance(&input, at(t0, 2099));
    CHECK(pending_util(&input) == 0);
    replay_advance(&input, at(t0, 2100));
    CHECK(pending_util(&input) == 7 && !input.has_held);
    replay_close(&input);
  }
  return EXIT_SUCCESS;
}

// The pace starts again from an update long after the previous one, more
// than 10 update_interval of its writer or 5 s without one, as when a
// recording follows another after a reboot
static int test_pace_gap(void) {
  struct replay_input input;
  struct snapshot first;
  CHECK(open_file_input(
      TIMED_EVERY_100(1000, 1) TIMED_EVERY_100(1100, 2) TIMED_EVERY_100(2100, 3) TIMED_EVERY_100(90000, 4), &input));
  CHECK(replay_wait_first_update(&input, &first) && input.update_interval == 100);
  snapshot_free(&first);
  nvtop_time t0 = input.local_start;
  // A gap of 10 intervals is waited
  replay_advance(&input, at(t0, 100));
  CHECK(pending_util(&input) == 2 && input.has_held && input.held.time == 2100);
  // More: due at once
  replay_advance(&input, at(t0, 1100));
  CHECK(pending_util(&input) == 4 && !input.has_held && input.stream_start == 90000);
  replay_close(&input);
  // Without an update_interval
  CHECK(open_file_input(TIMED(1000, 1) TIMED(5000, 2) TIMED(10001, 3), &input));
  CHECK(replay_wait_first_update(&input, &first) && input.update_interval == 0);
  snapshot_free(&first);
  t0 = input.local_start;
  replay_advance(&input, at(t0, 3999));
  CHECK(pending_util(&input) == 0 && input.has_held);
  replay_advance(&input, at(t0, 4000));
  CHECK(pending_util(&input) == 3 && input.stream_start == 10001);
  replay_close(&input);
  return EXIT_SUCCESS;
}

// An update that arrives early while the reader waited for the input starts
// the pace again, so that a writer whose clock runs fast does not fall
// behind more and more. One that arrives late keeps the pace, so that the
// updates after it catch up.
static int test_pace_live(void) {
  struct replay_input input;
  struct snapshot first;
  int writer;
  CHECK(open_pipe_input(TIMED_EVERY_100(1000, 1), &input, &writer));
  CHECK(replay_wait_first_update(&input, &first));
  snapshot_free(&first);
  nvtop_time t0 = input.local_start;
  replay_advance(&input, at(t0, 50));
  CHECK(pending_util(&input) == 0 && input.starved);
  static const char early[] = TIMED_EVERY_100(1200, 2);
  CHECK(write(writer, early, sizeof(early) - 1) == (ssize_t)(sizeof(early) - 1));
  replay_advance(&input, at(t0, 150));
  CHECK(pending_util(&input) == 2 && input.stream_start == 1200 && input.starved);
  // Due at 250 and 350: late, with the second one already there
  static const char late[] = TIMED_EVERY_100(1300, 3) TIMED_EVERY_100(1400, 4);
  CHECK(write(writer, late, sizeof(late) - 1) == (ssize_t)(sizeof(late) - 1));
  replay_advance(&input, at(t0, 600));
  CHECK(pending_util(&input) == 4 && input.stream_start == 1200);
  close(writer);
  replay_close(&input);
  return EXIT_SUCCESS;
}

// Local monitoring starts with processes it may signal, and saves the interval
// it shows, whatever the memory of its options held before
static int test_local_options(void) {
  struct gpu_info device = {0};
  LIST_HEAD(devices);
  list_add_tail(&device.list, &devices);
  nvtop_interface_option options;
  memset(&options, 0xff, sizeof(options));
  alloc_interface_options_internals(NULL, 1, &devices, &options);
  bool imported = options.imported_processes;
  // F12 saves the interval shown
  int saved_interval = options.saved_update_interval;
  free(options.gpu_specific_opts);
  free(options.config_file_location);
  CHECK(!imported && saved_interval == 0);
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

// A stream that gets faster is followed once its update is read, before it
// is shown, also past a -d that is not reached; one that gets slower once
// shown
static int test_faster_stream(void) {
  struct nvtop_cli_options cli = {0};
  struct nvtop_interface interface = {.options = {.update_interval = 3000, .stream_update_interval = 3000}};
  struct replay_input input;
  CHECK(open_pipe_input(RS "{\"nvtop_snapshot_format_version\": 1, \"update_interval\": 100, \"devices\": []}\n" RS,
                        &input, NULL));
  nvtop_time now;
  nvtop_get_current_time(&now);
  replay_advance(&input, now);
  CHECK(input.has_pending && input.update_interval == 100);
  replay_follow_faster(&cli, &interface, &input);
  CHECK(interface_update_interval(&interface) == 100 && interface.options.stream_update_interval == 100);
  input.update_interval = 5000;
  replay_follow_faster(&cli, &interface, &input);
  CHECK(interface_update_interval(&interface) == 100);
  // -d 1 is kept, the stream's interval of 3 s is not
  cli.update_interval_set = true;
  interface.options.update_interval = 1000;
  interface.options.stream_update_interval = 3000;
  input.update_interval = 100;
  replay_follow_faster(&cli, &interface, &input);
  CHECK(interface_update_interval(&interface) == 1000 && interface.options.update_interval == 1000);
  replay_close(&input);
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
    {"busy_pipe", test_busy_pipe},
    {"file_updates", test_file_updates},
    {"pace", test_pace},
    {"pace_gap", test_pace_gap},
    {"pace_live", test_pace_live},
    {"local_options", test_local_options},
    {"join", test_join},
    {"join_without_pci", test_join_without_pci},
    {"join_other_machine", test_join_other_machine},
    {"label", test_label},
    {"faster_stream", test_faster_stream},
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
