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

// nvtop-aggregate: merges the snapshots of nvtop -l, JSON text sequences
// (RFC 7464), from several sources into one sequence, for nvtop --replay.

#include "nvtop/aggregator_config.hpp"
#include "nvtop/aggregator_core.h"
#include "nvtop/aggregator_source.hpp"
#include "nvtop/version.h"

#include <algorithm>
#include <atomic>
#include <cerrno>
#include <chrono>
#include <cmath>
#include <condition_variable>
#include <csignal>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <fcntl.h>
#include <getopt.h>
#include <memory>
#include <mutex>
#include <string>
#include <system_error>
#include <thread>
#include <unistd.h>
#include <vector>

namespace {

volatile sig_atomic_t stop_signal = 0;
// Ends the wait of the main thread, for a signal that comes after it checked
// stop_signal, and before it waits
std::atomic<wakeup *> stop_wakeup{nullptr};
static_assert(std::atomic<wakeup *>::is_always_lock_free, "a signal handler reads stop_wakeup");

void handle_stop_signal(int signal) {
  int saved_errno = errno;
  stop_signal = signal;
  if (wakeup *wake = stop_wakeup.load())
    wake->notify();
  errno = saved_errno;
}

const char help_text[] =
    "Usage: nvtop-aggregate [options] [SOURCE...] | nvtop -R -\n"
    "Merge the streams of nvtop -l from several machines into one.\n"
    "\n"
    "Sources:\n"
    "  COMMAND                     Run with sh -c, such as 'ssh host nvtop -l';\n"
    "                              started again when it exits\n"
    "  @PATH                       A file or named pipe written by nvtop -l\n"
    "\n"
    "Options:\n"
    "  -t, --timeout=SECONDS       Show a source without readings after SECONDS\n"
    "                              without data (default 5)\n"
    "      --retry-for=SECONDS     Stop restarting a command after SECONDS without\n"
    "                              valid data; 0 retries forever (default 300)\n"
    "      --max-failures=N        Stop reading a source after N invalid snapshots\n"
    "                              in a row (default 5)\n"
    "      --log=FILE              Write messages to FILE instead of the terminal\n"
    "  -c, --config=FILE           Use this configuration file\n"
    "      --save-config           Save the sources and options, then run\n"
    "  -h, --help                  Print this help and exit\n"
    "  -v, --version               Print the version and exit\n"
    "\n"
    "Sources and options are read from $XDG_CONFIG_HOME/nvtop/aggregate.ini, or\n"
    "~/.config/nvtop/aggregate.ini, when present.\n"
    "\n"
    "Example: nvtop-aggregate --log aggregate.log \\\n"
    "           'ssh a nvtop -l' 'ssh b nvtop -l' | nvtop -R -\n"
    "\n"
    "See 'man nvtop-aggregate' for more information.\n";

enum long_only_option { retry_for_option = 256, max_failures_option, log_option, save_config_option };

const struct option long_options[] = {
    {"timeout", required_argument, nullptr, 't'},
    {"retry-for", required_argument, nullptr, retry_for_option},
    {"max-failures", required_argument, nullptr, max_failures_option},
    {"log", required_argument, nullptr, log_option},
    {"config", required_argument, nullptr, 'c'},
    {"save-config", no_argument, nullptr, save_config_option},
    {"help", no_argument, nullptr, 'h'},
    {"version", no_argument, nullptr, 'v'},
    {nullptr, 0, nullptr, 0},
};

[[noreturn]] void usage_error(const char *format, const char *argument) {
  std::fprintf(stderr, "nvtop-aggregate: ");
  std::fprintf(stderr, format, argument);
  std::fprintf(stderr, "\nTry nvtop-aggregate --help\n");
  std::exit(EXIT_FAILURE);
}

// Rounded up: a duration above 0, such as --retry-for 0.0001, does not
// become 0, which --retry-for takes for forever
std::chrono::milliseconds milliseconds(double seconds) {
  return std::chrono::milliseconds(static_cast<long long>(std::ceil(seconds * 1000.)));
}

// Writes the merged snapshots to stdout in a thread of its own. The main
// thread is then never held by a reader that does not read: a stop signal
// always reaches it, which a write interrupted after writing part of a
// snapshot would not tell, the C library writing the rest. A reader slower
// than the aggregator gets the latest snapshot, those in between are dropped.
// The snapshots are numbered from 1 as they are submitted: the main thread
// tells from the number of the last one written whether one it submitted was
// written, or replaced by a later one that was.
class output_writer {
public:
  explicit output_writer(wakeup &wake_main) : wake_main_(wake_main) {}
  output_writer(const output_writer &) = delete;
  output_writer &operator=(const output_writer &) = delete;

  // With the stop signals blocked: they go to the main thread. Left to end
  // with the program, maybe blocked writing.
  void start() { std::thread(&output_writer::run, this).detach(); }
  // Takes the record, malloc'd, to write next, in place of one not written
  // yet. Returns its number. From the main thread only.
  unsigned long long submit(char *record, size_t length) {
    std::lock_guard<std::mutex> lock(mutex_);
    std::free(pending_);
    pending_ = record;
    pending_length_ = length;
    pending_number_ = ++submitted_;
    wake_.notify_one();
    return submitted_;
  }
  // The number of the last snapshot written whole, 0 before the first
  unsigned long long last_written() const { return last_written_.load(std::memory_order_acquire); }
  // All submitted was written, or a write failed. From the main thread only.
  bool idle() { return error() || last_written() == submitted_; }
  // The errno of a write that failed, 0 while none did
  int error() {
    std::lock_guard<std::mutex> lock(mutex_);
    return error_;
  }

private:
  void run() {
    std::unique_lock<std::mutex> lock(mutex_);
    for (;;) {
      wake_.wait(lock, [this] { return pending_ != nullptr; });
      char *record = pending_;
      size_t length = pending_length_;
      unsigned long long number = pending_number_;
      pending_ = nullptr;
      lock.unlock();
      bool written = std::fwrite(record, 1, length, stdout) == length && std::fflush(stdout) == 0;
      int error = errno;
      std::free(record);
      lock.lock();
      if (!written) {
        error_ = error ? error : EIO;
        wake_main_.notify();
        return;
      }
      last_written_.store(number, std::memory_order_release);
      wake_main_.notify();
    }
  }

  wakeup &wake_main_;
  std::mutex mutex_;
  std::condition_variable wake_;
  char *pending_ = nullptr;
  size_t pending_length_ = 0;
  unsigned long long pending_number_ = 0;
  unsigned long long submitted_ = 0;
  std::atomic<unsigned long long> last_written_{0};
  int error_ = 0;
};

struct output_deleter {
  void operator()(aggregator_output *output) const { aggregator_output_delete(output); }
};
using aggregator_output_ptr = std::unique_ptr<aggregator_output, output_deleter>;

// A source, as the main thread sees it
struct merged_source {
  std::unique_ptr<source> input;
  bool has_update = false; // Its read_buffer() holds an update
  bool labeled = false;    // The devices of the update are named with the label
  bool cleared = false;    // The readings of the update were cleared
  bool written = false;    // The update was written at least once
  // The number of the first snapshot submitted to the writer with the
  // update, 0 for none yet
  unsigned long long submitted = 0;
  std::string base_label; // Its host, shortened, or "aggregator N"
  std::string label;      // What its devices are named with: base_label, maybe with "#N"
};

// The host of the devices of a source, shortened so that the names of the
// devices stay readable
std::string base_label_of(const merged_source &merged) {
  constexpr size_t longest = 24;
  std::string host = aggregator_snapshot_host(merged.input->updates().read_buffer().snapshot);
  if (host.empty())
    return "aggregator " + std::to_string(merged.input->index());
  if (host.size() > longest)
    host = host.substr(0, aggregator_utf8_cut(host.c_str(), longest - 1)) + "~";
  return host;
}

bool label_taken(const std::vector<merged_source> &sources, const std::string &label) {
  for (const merged_source &other : sources)
    if (!other.label.empty() && other.label == label)
      return true;
  return false;
}

// The label a source names its devices with, once it is known. Sources of the
// same host get the index of the source added. The labels of the first output
// are chosen together, and those of the sources that come later do not change
// a label already given, which would show its devices as new ones.
void choose_labels(std::vector<merged_source> &sources) {
  for (merged_source &merged : sources)
    if (merged.has_update && merged.base_label.empty())
      merged.base_label = base_label_of(merged);
  for (merged_source &merged : sources) {
    if (!merged.has_update || !merged.label.empty())
      continue;
    bool shared = false;
    for (const merged_source &other : sources)
      shared |= &other != &merged && !other.base_label.empty() && other.base_label == merged.base_label;
    std::string label = merged.base_label;
    // A host can be named like the label of another, such as "h#3": the
    // index is added until the label is free
    const std::string suffix = "#" + std::to_string(merged.input->index());
    if (shared)
      label += suffix;
    while (label_taken(sources, label))
      label += suffix;
    merged.label = label;
  }
}

// How long a source can go without an update before its readings are
// cleared
std::chrono::milliseconds silent_after(merged_source &merged, std::chrono::milliseconds timeout) {
  unsigned interval;
  if (!merged.has_update ||
      !aggregator_snapshot_update_interval(merged.input->updates().read_buffer().snapshot, &interval))
    return timeout;
  return std::max(timeout, std::chrono::milliseconds(3 * static_cast<long long>(interval)));
}

} // namespace

int main(int argc, char **argv) {
  // A line per message, from all the threads: set before any output, as it
  // must be
  setvbuf(stderr, nullptr, _IOLBF, 0);
  if (getuid() != geteuid() || getgid() != getegid()) {
    std::fprintf(stderr, "nvtop-aggregate: refusing to run setuid or setgid: it runs the commands it is given\n");
    return EXIT_FAILURE;
  }

  // The command line, laid over the configuration file
  aggregator_config command_line;
  const char *config_path = nullptr;
  bool save_config = false;
  int option;
  double number;
  unsigned count;
  // Its messages are told below, like those of nvtop
  opterr = 0;
  const char short_options[] = "+t:c:hv";
  while ((option = getopt_long(argc, argv, short_options, long_options, nullptr)) != -1) {
    switch (option) {
    case 't':
      if (!aggregator_parse_timeout(optarg, &number))
        usage_error("invalid timeout \"%s\"", optarg);
      command_line.timeout = optarg;
      break;
    case retry_for_option:
      if (!aggregator_parse_retry_for(optarg, &number))
        usage_error("invalid retry time \"%s\"", optarg);
      command_line.retry_for = optarg;
      break;
    case max_failures_option:
      if (!aggregator_parse_max_failures(optarg, &count))
        usage_error("invalid number of failures \"%s\"", optarg);
      command_line.max_failures = optarg;
      break;
    case log_option:
      if (!*optarg)
        usage_error("%s", "no log file");
      command_line.log = optarg;
      break;
    case 'c':
      if (!*optarg)
        usage_error("%s", "no configuration file");
      config_path = optarg;
      break;
    case save_config_option:
      save_config = true;
      break;
    case 'h':
      std::fputs("nvtop-aggregate " NVTOP_VERSION_STRING " - " NVTOP_COPYRIGHT "\n" NVTOP_LICENSE "\n\n", stdout);
      std::fputs(help_text, stdout);
      return EXIT_SUCCESS;
    case 'v':
      std::puts("nvtop-aggregate version " NVTOP_VERSION_STRING);
      return EXIT_SUCCESS;
    default: {
      // getopt went past the option: a long one is named there, a letter by optopt
      const char *argument = argv[optind - 1];
      bool is_long = std::strncmp(argument, "--", 2) == 0;
      bool missing = false;
      if (is_long) {
        const char *equal = std::strchr(argument, '=');
        size_t name_length = equal ? static_cast<size_t>(equal - argument - 2) : std::strlen(argument + 2);
        for (const struct option &known : long_options) {
          if (!known.name || std::strlen(known.name) != name_length ||
              std::strncmp(argument + 2, known.name, name_length) != 0)
            continue;
          if (equal && known.has_arg == no_argument)
            usage_error("option '%s' takes no argument", std::string(argument, equal).c_str());
          missing = known.has_arg == required_argument;
        }
      } else if (optopt > 0 && optopt < 256) {
        const char *listed = std::strchr(short_options + 1, optopt);
        missing = listed && listed[1] == ':';
      }
      if (missing)
        usage_error("option '%s' requires an argument", argument);
      if (is_long || optopt <= 0 || optopt >= 256)
        usage_error("unrecognized option '%s'", argument);
      // Also a letter among others, such as the z of -vz
      const char letter[] = {'-', static_cast<char>(optopt), '\0'};
      usage_error("unrecognized option '%s'", letter);
    }
    }
  }
  for (int i = optind; i < argc; ++i)
    command_line.sources.push_back(argv[i]);

  // The default file may not exist, nor one that --save-config writes
  aggregator_config config;
  std::string path = config_path ? config_path : aggregator_default_config_path();
  std::string config_error;
  if (!path.empty() && !aggregator_read_config(path, !config_path || save_config, config, config_error)) {
    std::fprintf(stderr, "nvtop-aggregate: %s\n", config_error.c_str());
    return EXIT_FAILURE;
  }
  config.override_with(command_line);
  // Before saving: a file that holds more could not be run
  if (config.sources.size() > aggregator_max_sources)
    usage_error("%s", "too many sources, the most is 64");
  if (save_config) {
    if (path.empty())
      usage_error("%s", "no configuration file to save to: HOME is not set, give one with --config");
    if (!aggregator_write_config(path, !config_path, config, config_error)) {
      std::fprintf(stderr, "nvtop-aggregate: %s\n", config_error.c_str());
      return EXIT_FAILURE;
    }
    std::fprintf(stderr, "nvtop-aggregate: saved the configuration to %s\n", path.c_str());
    if (config.sources.empty())
      return EXIT_SUCCESS;
  }

  aggregator_settings settings;
  // Checked as they were read
  if (config.timeout && aggregator_parse_timeout(*config.timeout, &number))
    settings.timeout = milliseconds(number);
  if (config.retry_for && aggregator_parse_retry_for(*config.retry_for, &number))
    settings.retry_for = milliseconds(number);
  if (config.max_failures && aggregator_parse_max_failures(*config.max_failures, &count))
    settings.max_failures = count;
  const char *log_path = config.log ? config.log->c_str() : nullptr;
  if (config.sources.empty())
    usage_error("%s", "no source to read, on the command line or in the configuration file");

  // The messages of the commands, which inherit stderr, go there too
  if (log_path) {
    int log = open(log_path, O_WRONLY | O_CREAT | O_APPEND | O_CLOEXEC, 0600);
    if (log < 0 || dup2(log, STDERR_FILENO) < 0) {
      std::fprintf(stderr, "nvtop-aggregate: cannot open %s: %s\n", log_path, std::strerror(errno));
      return EXIT_FAILURE;
    }
    close(log);
  } else if (isatty(STDERR_FILENO)) {
    std::fprintf(stderr, "nvtop-aggregate: messages go to the terminal, where nvtop draws: use --log <file>\n");
  }

  // nvtop exiting closes stdout: writing then fails with EPIPE, which ends
  // the aggregator
  std::signal(SIGPIPE, SIG_IGN);
  struct sigaction stop_action = {};
  stop_action.sa_handler = handle_stop_signal;
  sigemptyset(&stop_action.sa_mask);
  sigaction(SIGINT, &stop_action, nullptr);
  sigaction(SIGTERM, &stop_action, nullptr);
  sigaction(SIGHUP, &stop_action, nullptr);

  std::unique_ptr<wakeup> wake;
  try {
    wake = std::make_unique<wakeup>();
  } catch (const std::system_error &error) {
    std::fprintf(stderr, "nvtop-aggregate: cannot wait for the sources: %s\n", error.what());
    return EXIT_FAILURE;
  }
  std::vector<merged_source> sources;
  sources.reserve(config.sources.size());
  for (size_t i = 0; i < config.sources.size(); ++i) {
    merged_source merged;
    merged.input = std::make_unique<source>(static_cast<unsigned>(i + 1), config.sources[i], settings, *wake);
    sources.push_back(std::move(merged));
  }
  // Before the threads of the sources start: returning once they run would
  // destroy the sources they use
  aggregator_output_ptr output(aggregator_output_new());
  if (!output) {
    std::fprintf(stderr, "nvtop-aggregate: out of memory\n");
    return EXIT_FAILURE;
  }
  output_writer writer(*wake);
  // Once main can no longer return, which would destroy the wakeup
  stop_wakeup.store(wake.get());
  // The signals go to the main thread, whose wait they interrupt: the
  // threads of the sources and the writer start with them blocked
  sigset_t stop_signals, previous;
  sigemptyset(&stop_signals);
  sigaddset(&stop_signals, SIGINT);
  sigaddset(&stop_signals, SIGTERM);
  sigaddset(&stop_signals, SIGHUP);
  pthread_sigmask(SIG_BLOCK, &stop_signals, &previous);
  for (merged_source &merged : sources)
    merged.input->start();
  writer.start();
  pthread_sigmask(SIG_SETMASK, &previous, nullptr);

  const auto start = std::chrono::steady_clock::now();
  bool started = false, changed = false;
  // Writes are an interval apart at least
  bool has_written = false;
  std::chrono::steady_clock::time_point last_write;
  aggregator_write last_written = aggregator_write_done;
  bool too_many_devices = false;
  int status = EXIT_SUCCESS;
  // nvtop exiting closes stdout: EPIPE, which ends the aggregator without
  // an error
  bool write_failure_told = false;
  auto write_failed = [&writer, &status, &write_failure_told] {
    int error = writer.error();
    if (error && error != EPIPE && !write_failure_told) {
      write_failure_told = true;
      std::fprintf(stderr, "nvtop-aggregate: cannot write the snapshots: %s\n", std::strerror(error));
      status = EXIT_FAILURE;
    }
    return error != 0;
  };
  // nvtop exiting is also told by stdout while nothing is written: all the
  // sources silent, or none heard from yet
  bool reader_gone = false;
  // The sources ended, and any of them sent a valid update
  bool sources_ended = false, any_update = false;
  while (!stop_signal && !reader_gone) {
    if (write_failed())
      break;
    auto now = std::chrono::steady_clock::now();
    bool all_finished = true, all_heard = true;
    for (merged_source &merged : sources) {
      // Read before take(): the source publishes its last update before it
      // finishes, so a source seen finished has no update left to take
      bool finished = merged.input->finished();
      // An update taken holds the names its source wrote: it is labeled
      // once, before it is first written
      if (merged.input->updates().take()) {
        merged.has_update = any_update = true;
        merged.labeled = merged.cleared = merged.written = false;
        merged.submitted = 0;
        changed = true;
      }
      // That snapshot, or a later one with the same readings, which are only
      // cleared once written
      if (merged.submitted && writer.last_written() >= merged.submitted)
        merged.written = true;
      all_finished &= finished;
      all_heard &= merged.has_update || finished;
      // Stale values must not pass for fresh ones. The last update of a
      // source that finished is written once with its readings first, so
      // that a recording of the output keeps them, also when the next write
      // is not due yet or the reader is slower than the timeout. A source that
      // writes less often than the timeout is silent after three of its
      // intervals.
      bool last_to_write = finished && !merged.written;
      if (merged.has_update && !merged.cleared &&
          ((finished && merged.written) || (!last_to_write && now - merged.input->updates().read_buffer().received >
                                                                  silent_after(merged, settings.timeout)))) {
        aggregator_snapshot_clear_readings(merged.input->updates().read_buffer().snapshot);
        merged.cleared = true;
        changed = true;
      }
    }
    // As often as the fastest source writes, which tells it. The updates of
    // the slower sources wait for the next write, so that the snapshots come
    // as often as they tell. Only the sources still updating count: the
    // others change nothing to write. Once none is, that of the fastest of
    // all, also one that ended before it was seen updating, so that the last
    // readings of the sources that ended, then the snapshot without them, do
    // not wait longer. Every second when no source tells it. The interval of
    // a source is in the range of nvtop -d, from 0.1 s: one cannot make the
    // aggregator write without end.
    unsigned fastest_updating = 0, fastest = 0;
    for (merged_source &merged : sources) {
      unsigned source_interval;
      if (!merged.has_update ||
          !aggregator_snapshot_update_interval(merged.input->updates().read_buffer().snapshot, &source_interval))
        continue;
      if (!fastest || source_interval < fastest)
        fastest = source_interval;
      if (!merged.cleared && !merged.input->finished() && (!fastest_updating || source_interval < fastest_updating))
        fastest_updating = source_interval;
    }
    // Also what the merged snapshots tell, which nvtop paces a recording of
    // them with
    const std::chrono::milliseconds interval{fastest_updating ? fastest_updating : fastest ? fastest : 1000};
    // The first output waits for all sources, for a while, so that it holds
    // all the devices and their names are chosen together
    if (!started && (all_heard || now - start >= settings.timeout))
      started = true;
    if (started && changed && (!has_written || now - last_write >= interval)) {
      choose_labels(sources);
      unsigned device_count = 0;
      for (merged_source &merged : sources) {
        if (!merged.has_update)
          continue;
        device_count += aggregator_snapshot_device_count(merged.input->updates().read_buffer().snapshot);
        source_update &update = merged.input->updates().read_buffer();
        if (!merged.labeled) {
          aggregator_snapshot_label_devices(update.snapshot, merged.label.c_str());
          merged.labeled = true;
        }
        aggregator_output_add(output.get(), update.snapshot);
      }
      // nvtop shows the first devices of an update only. Told when it starts
      // and when it ends.
      bool too_many = device_count > aggregator_max_devices();
      if (too_many != too_many_devices) {
        if (too_many)
          std::fprintf(stderr,
                       "nvtop-aggregate: the sources have %u devices, nvtop shows the first %u: those of the last "
                       "sources are not shown\n",
                       device_count, aggregator_max_devices());
        else
          std::fprintf(stderr, "nvtop-aggregate: all the devices of the sources are shown again\n");
        too_many_devices = too_many;
      }
      has_written = true;
      last_write = now;
      char *record;
      size_t length;
      aggregator_write written =
          aggregator_output_record(output.get(), static_cast<unsigned>(interval.count()), &record, &length);
      if (written == aggregator_write_failed) {
        std::fprintf(stderr, "nvtop-aggregate: out of memory\n");
        status = EXIT_FAILURE;
        break;
      }
      if (written != aggregator_write_too_large) {
        unsigned long long submitted = writer.submit(record, length);
        for (merged_source &merged : sources)
          if (merged.has_update && !merged.submitted)
            merged.submitted = submitted;
      } else {
        // Never written: the last update of a finished source is cleared
        // all the same
        for (merged_source &merged : sources)
          if (merged.has_update && !merged.submitted)
            merged.written = true;
      }
      // Told when it starts and when it ends, not for each update
      if (written != last_written) {
        const unsigned limit = static_cast<unsigned>(aggregator_max_update_length() >> 20);
        if (written == aggregator_write_without_processes)
          std::fprintf(stderr,
                       "nvtop-aggregate: the snapshots are longer than the %u MiB nvtop reads: written "
                       "without the processes\n",
                       limit);
        else if (written == aggregator_write_too_large)
          std::fprintf(stderr,
                       "nvtop-aggregate: the snapshots are longer than the %u MiB nvtop reads, even "
                       "without the processes: not written\n",
                       limit);
        else
          std::fprintf(stderr, "nvtop-aggregate: the snapshots are written whole again\n");
        last_written = written;
      }
      changed = false;
    }
    // Once the last snapshot, without the readings of the sources, is written
    bool all_cleared = true;
    for (const merged_source &merged : sources)
      all_cleared &= !merged.has_update || merged.cleared;
    if (all_finished && all_cleared && !changed) {
      sources_ended = true;
      break;
    }
    // Until a source updates or finishes, or the next thing due: the first
    // output, the next write, a source going silent. A slow source does not
    // hold back the start, nor the faster sources that join later.
    auto next = now + interval;
    if (!started)
      next = std::min(next, start + settings.timeout);
    if (started && changed && has_written)
      next = std::min(next, last_write + interval);
    for (merged_source &merged : sources) {
      if (!merged.has_update || merged.cleared)
        continue;
      if (merged.input->finished() && merged.written)
        next = now;
      // Written at the next write, then woken by the writer once written
      else if (merged.input->finished())
        continue;
      else
        next = std::min(next, merged.input->updates().read_buffer().received + silent_after(merged, settings.timeout) +
                                  std::chrono::milliseconds(1));
    }
    // Merging took a while
    now = std::chrono::steady_clock::now();
    if (next > now)
      reader_gone = wake->wait(std::chrono::ceil<std::chrono::milliseconds>(next - now), STDOUT_FILENO);
  }
  // At the end of the sources, the last snapshot is written first. A stop
  // signal does not wait for a reader that does not read.
  if (!stop_signal && status == EXIT_SUCCESS)
    while (!stop_signal && !reader_gone && !writer.idle())
      reader_gone = wake->wait(std::chrono::seconds(1), STDOUT_FILENO);
  // Also a write that failed after the last check of the loop
  write_failed();
  // Nothing to show: told by the status too, for a script
  if (sources_ended && !any_update && status == EXIT_SUCCESS) {
    std::fprintf(stderr, "nvtop-aggregate: no source sent a valid snapshot\n");
    status = EXIT_FAILURE;
  }
  // The commands that do not stop are killed: they are not left running
  // once the aggregator exits
  for (merged_source &merged : sources)
    merged.input->stop();
  const auto stop_deadline = std::chrono::steady_clock::now() + source::stop_grace;
  for (;;) {
    bool running = false;
    for (merged_source &merged : sources)
      running |= merged.input->running();
    auto now = std::chrono::steady_clock::now();
    if (!running || now >= stop_deadline)
      break;
    // Woken by a source that ends
    wake->wait(std::chrono::ceil<std::chrono::milliseconds>(stop_deadline - now));
  }
  for (merged_source &merged : sources)
    merged.input->kill_command();
  std::fflush(stderr);
  // The threads of the sources may be blocked reading: end without them
  std::_Exit(status);
}
