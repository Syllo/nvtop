/*
 * Copyright (C) 2026 NVTOP contributors
 *
 * This file is part of Nvtop.
 *
 * Nvtop is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * Nvtop is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with nvtop. If not, see <http://www.gnu.org/licenses/>.
 */

#include "nvtop/extract_gpuinfo.h"
#include "nvtop/interface.h"
#include "nvtop/interface_common.h"
#include "nvtop/interface_layout_selection.h"
#include "nvtop/interface_options.h"
#include "nvtop/json/nvtop_json.h"
#include "nvtop/nvtop_modes.h"
#include "nvtop/time.h"

#include <errno.h>
#include <fcntl.h>
#include <ncurses.h>
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/select.h>
#include <sys/stat.h>
#include <unistd.h>

/*
 * Replay mode: the interface shows the snapshots written by nvtop -l,
 * read from a file, a named pipe or stdin, instead of the local devices.
 */

// Updates longer than SNAPSHOT_MAX_UPDATE_LENGTH are skipped

// The layout has room for that many devices, the most an update can hold.
// They are the most shown over the whole replay, as devices join it.
#define REPLAY_MAX_DEVICES SNAPSHOT_MAX_DEVICES
_Static_assert(REPLAY_MAX_DEVICES <= MAX_CHARTS, "replayed devices must fit the layout");

// The name of the vendor of the replayed devices, which have no backend to
// call. It matches none of the backends, which some helpers test before
// handling a device. The name of the vendor in the snapshot is in
// gpu_info.imported.
static char replay_vendor_name[] = "Replay";

// The updates are shown at the pace their writer wrote them: the local time
// since the first update shown advances as much as the time of the updates
// since that of the first. At each interval, the latest update whose time has
// come is shown. One that comes late, after the writer or the network
// stalled, is due at once, so that the replay catches up rather than falls
// behind. An update without a time is due at once, or, from a file, which
// holds all of its updates already, at the next interval.
//
// The pace starts again from an update:
// - whose time went back, e.g. for two recordings one after the other;
// - that comes long after the previous one, more than SNAPSHOT_GAP_INTERVALS
//   times the update_interval of the writer, e.g. a recording appended to
//   another after a reboot, which would otherwise wait out the gap;
// - that arrives early while the reader waited for the input: the writer
//   cannot be ahead of the live stream it sends, so its clock runs faster
//   than the local one, and the pace would fall behind more and more.
//   A file never makes the reader wait: it is paced from its times.
struct replay_input {
  int fd;
  const char *path;
  bool regular_file;
  // End of input, read error, or an input that is no JSON text sequence
  // (framer.not_sequence): nothing more will arrive
  bool ended;
  int read_errno;
  struct snapshot_framer framer;
  // Latest update due and not yet shown
  struct snapshot pending;
  bool has_pending;
  // The next update, not due yet. While there is one, no more input is read:
  // a writer that is ahead waits, and a file is not read whole into memory.
  struct snapshot held;
  bool has_held;
  // The local time and the time of the update the pace starts from: the first
  // with a time, or the first whose time went back, e.g. for two recordings
  // one after the other
  bool paced;
  nvtop_time local_start;
  unsigned long long stream_start, last_time;
  // The update_interval of the writer, 0 until an update tells it
  unsigned update_interval;
  // What was received is used up: the next update arrives live
  bool starved;
  // Problems reported once the terminal is restored
  unsigned invalid_updates, oversized_updates, unmatched_devices;
  const char *last_error;
  // The most left out of one update past the limits of snapshot_parse
  unsigned dropped_devices, dropped_processes, dropped_functions;
  // The newest nvtop_snapshot_format_version received
  unsigned newest_format_version;
  // The host of the latest update shown, empty for none
  char shown_host[sizeof(((struct snapshot *)0)->host)];
};

// Reads the keys from the terminal when stdin is something else, e.g. the
// pipe the updates come from, as less does
static bool replay_keyboard_from_terminal(void) {
  if (isatty(STDIN_FILENO))
    return true;
  int tty = open("/dev/tty", O_RDWR | O_CLOEXEC);
  if (tty < 0 || dup2(tty, STDIN_FILENO) < 0) {
    fprintf(stderr, "Error: cannot open the terminal to read the keyboard (/dev/tty): %s\n", strerror(errno));
    if (tty >= 0)
      close(tty);
    return false;
  }
  close(tty);
  return true;
}

// Returns false on error, or when interrupted (signal_exit set) while waiting
// for the writer of a named pipe
static bool replay_open(const char *path, struct replay_input *input) {
  *input = (struct replay_input){.fd = -1, .path = path};
  snapshot_framer_init(&input->framer, SNAPSHOT_MAX_UPDATE_LENGTH);
  if (strcmp(path, "-") == 0) {
    if (isatty(STDIN_FILENO)) {
      fprintf(stderr, "Error: stdin is a terminal, pipe the output of nvtop -l into nvtop --replay -\n");
      return false;
    }
    input->fd = fcntl(STDIN_FILENO, F_DUPFD_CLOEXEC, 0);
    if (input->fd < 0) {
      perror("Cannot read stdin");
      return false;
    }
  } else {
    // Opening a named pipe waits for its writer. A resize or SIGCONT meanwhile
    // interrupts it: only an exit request stops waiting.
    do
      input->fd = open(path, O_RDONLY | O_CLOEXEC);
    while (input->fd < 0 && errno == EINTR && !signal_exit);
    if (input->fd < 0) {
      if (!(errno == EINTR && signal_exit))
        fprintf(stderr, "Error: cannot open %s: %s\n", path, strerror(errno));
      return false;
    }
    // E.g. /dev/stdin or /dev/tty from a terminal: the keys would be taken for
    // updates
    if (isatty(input->fd)) {
      fprintf(stderr, "Error: %s is a terminal, give nvtop --replay the output of nvtop -l\n", path);
      close(input->fd);
      input->fd = -1;
      return false;
    }
  }
  // Also when the path names stdin another way, e.g. /dev/stdin
  if (!replay_keyboard_from_terminal()) {
    close(input->fd);
    input->fd = -1;
    return false;
  }
  struct stat status;
  input->regular_file = fstat(input->fd, &status) == 0 && S_ISREG(status.st_mode);
  return true;
}

static void replay_close(struct replay_input *input) {
  if (input->has_pending)
    snapshot_free(&input->pending);
  input->has_pending = false;
  if (input->has_held)
    snapshot_free(&input->held);
  input->has_held = false;
  snapshot_framer_free(&input->framer);
  if (input->fd >= 0)
    close(input->fd);
  input->fd = -1;
}

// Nothing more will arrive. A clean end of the input ends the last update
// like an RS, for a writer that put none after it. After an error, reading or
// waiting for the input, the last update may be partial: it is dropped.
static void replay_end(struct replay_input *input, int read_errno) {
  static const char separator = NVTOP_SNAPSHOT_RECORD_SEPARATOR;
  input->read_errno = read_errno;
  input->ended = true;
  if (!read_errno && !snapshot_framer_append(&input->framer, &separator, 1))
    input->read_errno = ENOMEM;
}

// Reads what is available, which does not wait once select reported the
// input readable, nor ever for a file
static void replay_read(struct replay_input *input) {
  char chunk[65536];
  ssize_t size = read(input->fd, chunk, sizeof(chunk));
  if (size > 0) {
    if (!snapshot_framer_append(&input->framer, chunk, (size_t)size))
      replay_end(input, ENOMEM);
    return;
  }
  if (size < 0 && (errno == EINTR || errno == EAGAIN))
    return;
  replay_end(input, size < 0 ? errno : 0);
}

static void replay_keep_most(unsigned *most, unsigned value) {
  if (value > *most)
    *most = value;
}

// The next valid update received, into *update. An input that is no JSON
// text sequence ends the input.
static bool replay_next_update(struct replay_input *input, struct snapshot *update) {
  const char *document;
  size_t length;
  enum snapshot_frame_result result;
  while ((result = snapshot_framer_next(&input->framer, &document, &length)) != snapshot_frame_none) {
    if (result == snapshot_frame_not_sequence) {
      // Nothing of it can be shown: stop reading
      input->ended = true;
      return false;
    }
    if (result == snapshot_frame_too_large) {
      input->oversized_updates++;
      continue;
    }
    const char *error;
    if (!snapshot_parse(document, length, update, &error)) {
      input->invalid_updates++;
      input->last_error = error;
      continue;
    }
    replay_keep_most(&input->dropped_devices, update->dropped_devices);
    replay_keep_most(&input->dropped_processes, update->dropped_processes);
    replay_keep_most(&input->dropped_functions, update->dropped_functions);
    replay_keep_most(&input->newest_format_version, update->format_version);
    return true;
  }
  return false;
}

// Whether an update of that time is due at now
static bool replay_due(const struct replay_input *input, unsigned long long time, nvtop_time now) {
  // In integers: an exact due time is not missed by a rounding
  if (now.tv_sec < input->local_start.tv_sec ||
      (now.tv_sec == input->local_start.tv_sec && now.tv_nsec < input->local_start.tv_nsec))
    return false;
  uint64_t local_elapsed = nvtop_difftime_u64(input->local_start, now);
  return local_elapsed / UINT64_C(1000000) >= time - input->stream_start;
}

// Starts the pace again from the update, received at now, when it is the
// first with a time, or for the reasons told with struct replay_input
static void replay_pace_from(struct replay_input *input, const struct snapshot *update, nvtop_time now,
                             bool arrived_after_wait) {
  if (update->has_update_interval)
    input->update_interval = update->update_interval;
  if (!update->has_time)
    return;
  unsigned long long longest_gap = input->update_interval
                                       ? (unsigned long long)SNAPSHOT_GAP_INTERVALS * input->update_interval
                                       : SNAPSHOT_LONGEST_GAP_WITHOUT_INTERVAL;
  bool restart = !input->paced || update->time < input->last_time || update->time - input->last_time > longest_gap ||
                 (arrived_after_wait && !replay_due(input, update->time, now));
  if (restart) {
    input->paced = true;
    input->local_start = now;
    input->stream_start = update->time;
  }
  input->last_time = update->time;
}

static bool replay_held_due(const struct replay_input *input, nvtop_time now) {
  if (!input->held.has_time)
    return !(input->regular_file && input->has_pending);
  return replay_due(input, input->held.time, now);
}

// Whether a read would not wait: always for a file
static bool replay_readable_now(const struct replay_input *input) {
  if (input->regular_file)
    return true;
  fd_set readable;
  FD_ZERO(&readable);
  FD_SET(input->fd, &readable);
  struct timeval no_wait = {0};
  return select(input->fd + 1, &readable, NULL, NULL, &no_wait) > 0;
}

// Makes the latest update due at now pending, reading as much of the input as
// that takes, without waiting for it. A pipe is read once per call at most:
// one that is always readable, e.g. of updates without a time, would keep the
// interface from refreshing and from reading the keys.
static void replay_advance(struct replay_input *input, nvtop_time now) {
  bool read_once = false;
  while (!signal_exit) {
    if (input->has_held) {
      if (!replay_held_due(input, now))
        return;
      if (input->has_pending)
        snapshot_free(&input->pending);
      input->pending = input->held;
      input->has_pending = true;
      input->held = (struct snapshot){0};
      input->has_held = false;
      continue;
    }
    struct snapshot update;
    if (replay_next_update(input, &update)) {
      replay_pace_from(input, &update, now, input->starved);
      input->starved = false;
      input->held = update;
      input->has_held = true;
      continue;
    }
    if (input->ended)
      return;
    bool readable = replay_readable_now(input);
    if (!readable)
      input->starved = true;
    if (!readable || (read_once && !input->regular_file))
      return;
    replay_read(input);
    read_once = true;
  }
}

// Never more often than the stream, which would bring nothing new, and as
// often while the user chose none: with -d, or in the setup window
static void replay_follow_interval(const struct nvtop_cli_options *cli, struct nvtop_interface *interface,
                                   unsigned update_interval) {
  interface_set_stream_update_interval(interface, (int)update_interval);
  if (!cli->update_interval_set && !interface_update_interval_edited(interface))
    interface_set_update_interval(interface, (int)update_interval);
}

// A stream that got faster is followed once its updates are read, before
// they are shown: they do not wait for the longer interval of the previous
// ones. One that got slower is followed once shown.
static void replay_follow_faster(const struct nvtop_cli_options *cli, struct nvtop_interface *interface,
                                 const struct replay_input *input) {
  if (input->update_interval && (int)input->update_interval < interface_update_interval(interface))
    replay_follow_interval(cli, interface, input->update_interval);
}

// Waits until the input is readable, or a signal arrives
static void replay_wait_readable(struct replay_input *input) {
  fd_set readable;
  FD_ZERO(&readable);
  FD_SET(input->fd, &readable);
  int ready = select(input->fd + 1, &readable, NULL, NULL, NULL);
  if (ready > 0) {
    replay_read(input);
  } else if (ready < 0 && errno != EINTR) {
    replay_end(input, errno);
  }
}

// Waits for the first update listing devices, which sets the devices shown
// and starts the pace, and moves it to *first. Returns false if the input
// ended without one, or on exit request.
static bool replay_wait_first_update(struct replay_input *input, struct snapshot *first) {
  while (!signal_exit) {
    if (replay_next_update(input, first)) {
      if (first->device_count > 0) {
        nvtop_time now;
        nvtop_get_current_time(&now);
        replay_pace_from(input, first, now, false);
        return true;
      }
      snapshot_free(first);
      continue;
    }
    if (input->ended)
      return false;
    if (input->regular_file)
      replay_read(input);
    else
      replay_wait_readable(input);
  }
  return false;
}

// A device of an update is the same as a device shown when both have the same
// PCI address and name. Devices without a PCI address need a name: the
// aggregator lists those of each machine in turn, so once one joins, their
// position in the update is no longer the one they are shown at.
static bool replay_same_device(const struct gpu_info *shown, const struct gpu_info *update) {
  if (strcmp(shown->pdev, update->pdev) != 0)
    return false;
  bool shown_named = GPUINFO_STATIC_FIELD_VALID(&shown->static_info, device_name);
  bool update_named = GPUINFO_STATIC_FIELD_VALID(&update->static_info, device_name);
  if (!shown->pdev[0] && !shown_named)
    return false;
  return shown_named == update_named &&
         (!shown_named || strcmp(shown->static_info.device_name, update->static_info.device_name) == 0);
}

// The label the aggregator names a device with, after its last " @", or NULL
static const char *replay_label(const struct gpu_info *device) {
  if (!GPUINFO_STATIC_FIELD_VALID(&device->static_info, device_name))
    return NULL;
  const char *name = device->static_info.device_name;
  const char *label = NULL;
  for (const char *at = strstr(name, " @"); at; at = strstr(at + 1, " @"))
    label = at + 2;
  // A device without a name is named "@label"
  if (!label && name[0] == '@')
    label = name + 1;
  return label;
}

// Both devices come from the same machine of an aggregated replay, or neither
// is aggregated: a device of another machine never takes the place of one
// shown, even at the same position with the same PCI address
static bool replay_same_label(const struct gpu_info *shown, const struct gpu_info *update) {
  const char *shown_label = replay_label(shown), *update_label = replay_label(update);
  if (!shown_label || !update_label)
    return shown_label == update_label;
  return strcmp(shown_label, update_label) == 0;
}

// A device of an update without a single reading, such as one of a source
// the aggregator lost, is shown like a device missing from it: its charts
// wait rather than record zeros. The charts only draw readings: its process
// list, which the snapshot holds even when empty, does not count.
static void replay_take_device(struct gpu_info *destination, struct gpu_info *source) {
  snapshot_move_device(destination, source);
  bool has_readings = false;
  for (size_t i = 0; !has_readings && i < sizeof(destination->dynamic_info.valid); ++i)
    has_readings = destination->dynamic_info.valid[i] != 0;
  destination->imported->missing = !has_readings;
}

// Gives the devices shown the data of their device in the update: the one
// with the same PCI address and name, or else the one at the same position
// with the same PCI address (or none either) and from the same machine, for
// the devices without a match, such as one renamed.
// A device missing from the update shows no readings rather than old ones.
//
// The devices of the update that match none join those shown, in their order
// of the update, when may_add allows it: devices[] has room for
// REPLAY_MAX_DEVICES. They are added at its end, and *count grows. Those past
// the limit are counted, not shown. Returns the number of devices added.
static unsigned replay_apply_update(struct gpu_info *devices, unsigned *shown_count, bool may_add,
                                    struct snapshot *update, struct replay_input *input) {
  unsigned count = *shown_count;
  unsigned update_count = update->device_count;
  bool *taken = calloc(update_count ? update_count : 1, sizeof(*taken));
  unsigned *source = malloc(count * sizeof(*source));
  if (!taken || !source) {
    free(taken);
    free(source);
    return 0;
  }
  for (unsigned i = 0; i < count; ++i) {
    source[i] = update_count;
    for (unsigned j = 0; j < update_count; ++j) {
      if (!taken[j] && replay_same_device(&devices[i], &update->devices[j])) {
        source[i] = j;
        taken[j] = true;
        break;
      }
    }
  }
  for (unsigned i = 0; i < count; ++i) {
    if (source[i] == update_count && i < update_count && !taken[i] &&
        strcmp(devices[i].pdev, update->devices[i].pdev) == 0 && replay_same_label(&devices[i], &update->devices[i])) {
      source[i] = i;
      taken[i] = true;
    }
  }
  for (unsigned i = 0; i < count; ++i) {
    if (source[i] < update_count) {
      replay_take_device(&devices[i], &update->devices[source[i]]);
    } else {
      // What the vendor answered describes the device: keep it
      struct gpuinfo_imported *imported = devices[i].imported;
      devices[i].imported = NULL;
      snapshot_clear_device(&devices[i]);
      devices[i].imported = imported;
      if (imported)
        imported->missing = true;
      RESET_ALL(devices[i].dynamic_info.valid);
      devices[i].processes_query_succeeded = false;
    }
  }
  // Past the limit, the new devices are counted, also while may_add puts
  // off the others: they would join first
  unsigned added = 0, unmatched = 0, joining = 0;
  for (unsigned j = 0; j < update_count; ++j) {
    if (taken[j])
      continue;
    if (count + joining == REPLAY_MAX_DEVICES) {
      unmatched++;
      continue;
    }
    joining++;
    if (!may_add)
      continue;
    devices[count + added] = (struct gpu_info){0};
    replay_take_device(&devices[count + added], &update->devices[j]);
    added++;
  }
  if (unmatched > input->unmatched_devices)
    input->unmatched_devices = unmatched;
  *shown_count = count + added;
  free(taken);
  free(source);
  return added;
}

static const char *replay_source_name(const struct replay_input *input) {
  return strcmp(input->path, "-") == 0 ? "stdin" : input->path;
}

// The shortcut bar shows the host of the devices, or else where they are read
// from. An aggregated snapshot has no host: its devices name theirs.
static void replay_set_label(struct replay_input *input, const struct snapshot *update, bool force) {
  if (!force && strcmp(input->shown_host, update->host) == 0)
    return;
  snprintf(input->shown_host, sizeof(input->shown_host), "%s", update->host);
  char label[sizeof(input->shown_host) + 32];
  if (input->shown_host[0])
    snprintf(label, sizeof(label), "replaying @%s", input->shown_host);
  else
    snprintf(label, sizeof(label), "replay %s", replay_source_name(input));
  interface_set_shortcut_bar_label(label);
}

static void replay_report(const struct replay_input *input) {
  if (input->framer.not_sequence)
    fprintf(stderr,
            "Error: %s is not the output of nvtop -l, a JSON text sequence (RFC 7464) starting with an RS (0x1E)\n",
            replay_source_name(input));
  if (input->invalid_updates)
    fprintf(stderr, "%u update(s) of the replay could not be read: %s\n", input->invalid_updates, input->last_error);
  if (input->oversized_updates)
    fprintf(stderr, "%u update(s) of the replay longer than %u MiB were skipped\n", input->oversized_updates,
            SNAPSHOT_MAX_UPDATE_LENGTH >> 20);
  if (input->unmatched_devices)
    fprintf(stderr, "%u device(s) past the first %u shown in the replay were not shown\n", input->unmatched_devices,
            REPLAY_MAX_DEVICES);
  if (input->dropped_devices)
    fprintf(stderr, "%u device(s) past the first %u of an update were not shown\n", input->dropped_devices,
            SNAPSHOT_MAX_DEVICES);
  if (input->dropped_processes)
    fprintf(stderr, "%u process(es) past the first %u of a device were not shown\n", input->dropped_processes,
            SNAPSHOT_MAX_PROCESSES);
  if (input->dropped_functions)
    fprintf(stderr, "%u SR-IOV function(s) past the first %u of a device were not shown\n", input->dropped_functions,
            SNAPSHOT_MAX_SRIOV_FUNCTIONS);
  if (input->newest_format_version > NVTOP_SNAPSHOT_FORMAT_VERSION)
    fprintf(
        stderr,
        "The replay was written by a newer nvtop (snapshot format %u, this one reads %d): some of it may not show\n",
        input->newest_format_version, NVTOP_SNAPSHOT_FORMAT_VERSION);
  if (input->read_errno)
    fprintf(stderr, "Reading the replay failed: %s\n", strerror(input->read_errno));
}

// The options of a device that joins the replay: those of the devices shown
// from the start, with the command line applied as to them
static nvtop_interface_gpu_opts replay_default_gpu_opts(const struct nvtop_cli_options *cli,
                                                        const nvtop_interface_option *options,
                                                        struct gpu_info *device) {
  nvtop_interface_gpu_opts gpu_opts = interface_options_device_defaults(options, device);
  gpu_opts.show_system_memory =
      device->static_info.memory_shared_with_host && (gpu_opts.show_system_memory || cli->show_system_memory);
  return gpu_opts;
}

// Shows the devices from first to count, which joined the replay. They are
// monitored after those already monitored, so that these keep their charts,
// and get their options as the devices of options did.
static bool replay_add_devices(const struct nvtop_cli_options *cli, const nvtop_interface_option *options,
                               struct gpu_info *devices, struct gpu_vendor *vendors, unsigned first, unsigned count,
                               struct nvtop_interface **interface, unsigned *numMonitoredGpus,
                               struct list_head *monitoredGpus, struct list_head *nonMonitoredGpus) {
  nvtop_interface_gpu_opts added_opts[REPLAY_MAX_DEVICES];
  for (unsigned i = first; i < count; ++i) {
    vendors[i] =
        (struct gpu_vendor){.name = replay_vendor_name, .processing_unit = devices[i].imported->processing_unit};
    devices[i].vendor = &vendors[i];
    added_opts[i - first] = replay_default_gpu_opts(cli, options, &devices[i]);
  }
  return interface_add_monitored_devices(interface, added_opts, count - first, numMonitoredGpus, monitoredGpus,
                                         nonMonitoredGpus);
}

// The interface, showing the devices of the snapshots read from a file, a
// named pipe or stdin
int run_replay_mode(const struct nvtop_cli_options *cli) {
  struct replay_input input;
  struct snapshot first;
  if (!replay_open(cli->replay_path, &input)) {
    snapshot_framer_free(&input.framer);
    return signal_exit ? EXIT_SUCCESS : EXIT_FAILURE;
  }
  if (!replay_wait_first_update(&input, &first)) {
    int status = signal_exit ? EXIT_SUCCESS : EXIT_FAILURE;
    if (!signal_exit && !input.framer.not_sequence)
      fprintf(stderr, "No device to show in %s\n", replay_source_name(&input));
    replay_report(&input);
    replay_close(&input);
    return status;
  }

  // The first update sets the devices shown, and the others join them. Each
  // has a vendor of its own, for the kind of processing unit the interface
  // reads from it. The room for all of them keeps their place in memory, which
  // the lists and options point to.
  unsigned allDevCount = first.device_count;
  struct gpu_info *devices = calloc(REPLAY_MAX_DEVICES, sizeof(*devices));
  struct gpu_vendor *vendors = calloc(REPLAY_MAX_DEVICES, sizeof(*vendors));
  if (!devices || !vendors) {
    perror("Cannot allocate the replayed devices");
    free(devices);
    free(vendors);
    snapshot_free(&first);
    replay_close(&input);
    return EXIT_FAILURE;
  }
  LIST_HEAD(monitoredGpus);
  LIST_HEAD(nonMonitoredGpus);
  for (unsigned i = 0; i < allDevCount; ++i) {
    replay_take_device(&devices[i], &first.devices[i]);
    vendors[i] =
        (struct gpu_vendor){.name = replay_vendor_name, .processing_unit = devices[i].imported->processing_unit};
    devices[i].vendor = &vendors[i];
    list_add_tail(&devices[i].list, &monitoredGpus);
  }

  nvtop_interface_option allDevicesOptions;
  setup_interface_options(cli, allDevCount, &monitoredGpus, &allDevicesOptions);
  allDevicesOptions.imported_processes = true;
  // The interface refreshes as often as the writer of the replay writes,
  // or less often if given a longer -d. The configuration keeps its own
  // interval.
  if (first.has_update_interval) {
    allDevicesOptions.stream_update_interval = (int)first.update_interval;
    if (!cli->update_interval_set)
      allDevicesOptions.update_interval = (int)first.update_interval;
  }
  apply_system_memory_option(cli, allDevCount, &allDevicesOptions);
  interface_options_keep_command_line(allDevCount, &allDevicesOptions);
  unsigned numMonitoredGpus =
      interface_check_and_fix_monitored_gpus(allDevCount, &monitoredGpus, &nonMonitoredGpus, &allDevicesOptions);
  nvtop_probe_ecc_list(&monitoredGpus);
  nvtop_probe_nvlink_list(&monitoredGpus);
  nvtop_probe_mem_temp_list(&monitoredGpus);

  struct nvtop_interface *interface =
      initialize_curses(allDevCount, numMonitoredGpus, interface_largest_gpu_name(&monitoredGpus), allDevicesOptions);
  replay_set_label(&input, &first, true);
  snapshot_free(&first);
  save_current_data_to_ring(&monitoredGpus, interface);

  nvtop_time last_update;
  nvtop_get_current_time(&last_update);
  bool ended = false, out_of_memory = false;
  bool redraw = true, key_handled = false;
  while (!signal_exit) {
    if (signal_resize_win || signal_cont_received)
      redraw = true;
    handle_pending_resize(interface);
    struct nvtop_interface *previous_interface = interface;
    interface_check_monitored_gpu_change(&interface, allDevCount, &numMonitoredGpus, &monitoredGpus, &nonMonitoredGpus);
    // The new windows were laid out after probing the new monitored set
    if (interface != previous_interface)
      redraw = true;

    // At each interval, show the latest update due. Without one, the charts
    // wait rather than repeat old values. Once the input ended and its last
    // update was shown for an interval, exit.
    nvtop_time now;
    nvtop_get_current_time(&now);
    int interval = interface_update_interval(interface);
    double elapsed = nvtop_difftime(last_update, now) * 1000.;
    if (elapsed >= interval) {
      replay_advance(&input, now);
      bool updated = input.has_pending;
      if (updated) {
        unsigned shown = allDevCount;
        bool may_add = interface_can_add_devices(interface);
        if (replay_apply_update(devices, &allDevCount, may_add, &input.pending, &input) &&
            !replay_add_devices(cli, &allDevicesOptions, devices, vendors, shown, allDevCount, &interface,
                                &numMonitoredGpus, &monitoredGpus, &nonMonitoredGpus)) {
          out_of_memory = true;
          break;
        }
        replay_set_label(&input, &input.pending, false);
        if (input.pending.has_update_interval)
          replay_follow_interval(cli, interface, input.pending.update_interval);
        snapshot_free(&input.pending);
        input.has_pending = false;
        save_current_data_to_ring(&monitoredGpus, interface);
      }
      if (!updated && input.ended && !input.has_held) {
        ended = true;
        break;
      }
      last_update = now;
      elapsed = 0.;
      redraw = true;
    }
    if (redraw)
      draw_gpu_info_ncurses(numMonitoredGpus, &monitoredGpus, interface);
    redraw = false;

    replay_follow_faster(cli, interface, &input);

    // Wait for the next interval, a key or more input
    int remaining = interface_update_interval(interface) - (int)elapsed;
    // The next key may be waiting already
    if (remaining < 0 || key_handled)
      remaining = 0;
    fd_set readable;
    FD_ZERO(&readable);
    FD_SET(STDIN_FILENO, &readable);
    int max_fd = STDIN_FILENO;
    // An update held waits for its time: the next ones can wait to be read
    bool watch_input = !input.regular_file && !input.ended && !input.has_held;
    if (watch_input) {
      FD_SET(input.fd, &readable);
      if (input.fd > max_fd)
        max_fd = input.fd;
    }
    struct timeval wait = {.tv_sec = remaining / 1000, .tv_usec = (remaining % 1000) * 1000};
    int ready = select(max_fd + 1, &readable, NULL, NULL, &wait);
    if (ready > 0 && watch_input && FD_ISSET(input.fd, &readable)) {
      nvtop_get_current_time(&now);
      replay_advance(&input, now);
    }
    // ncurses may hold keys it already read from the terminal: always ask it.
    // One key at a time, with the interface drawn in between: a click lands on
    // what the screen shows after the keys before it.
    timeout(0);
    int input_char = signal_exit ? ERR : getch();
    key_handled = input_char != ERR;
    if (key_handled) {
      handle_input_key(input_char, interface);
      redraw = true;
    }
  }

  int status = input.read_errno || out_of_memory ? EXIT_FAILURE : EXIT_SUCCESS;
  clean_ncurses(interface, status == EXIT_SUCCESS);
  if (ended)
    fprintf(stderr, "The replay of %s ended\n", replay_source_name(&input));
  if (out_of_memory)
    fprintf(stderr, "Cannot allocate the devices that joined the replay\n");
  replay_report(&input);
  for (unsigned i = 0; i < allDevCount; ++i)
    snapshot_clear_device(&devices[i]);
  free(devices);
  free(vendors);
  replay_close(&input);
  return status;
}
