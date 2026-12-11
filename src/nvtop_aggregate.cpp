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

// nvtop-aggregate: merges the snapshots of nvtop -s and -l from several
// sources into one stream, for nvtop --replay.

#include "nvtop/aggregator_core.h"
#include "nvtop/aggregator_source.hpp"
#include "nvtop/version.h"

#include <cerrno>
#include <chrono>
#include <csignal>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <fcntl.h>
#include <getopt.h>
#include <memory>
#include <string>
#include <time.h>
#include <unistd.h>
#include <vector>

namespace {

// The layout of nvtop has room for that many devices: more sources than that
// cannot all be shown
constexpr unsigned max_sources = 64;

volatile sig_atomic_t stop_signal = 0;

void handle_stop_signal(int signal) { stop_signal = signal; }

const char help_text[] =
    "Usage: nvtop-aggregate [options] SOURCE...\n"
    "Merges the snapshots of nvtop -s and -l from several sources into one stream, for nvtop --replay.\n"
    "\n"
    "A SOURCE is a command, run with sh -c and started again when it exits, such as\n"
    "'ssh host nvtop -l', or @PATH for a file or named pipe holding snapshots.\n"
    "\n"
    "Options:\n"
    "  -d --delay <tenths>       Write the merged snapshot at most every <tenths> of a second\n"
    "                            when a source updates. Default: 10.\n"
    "  -t --timeout <seconds>    Show the devices of a source without readings once it sent no\n"
    "                            valid snapshot for <seconds>. Default: 5.\n"
    "     --retry-for <seconds>  Start a command that exits again until it went <seconds>\n"
    "                            without a valid snapshot. 0 retries forever. Default: 300.\n"
    "     --max-failures <n>     Stop reading a source after it sends <n> invalid snapshots in a\n"
    "                            row (not JSON, not an nvtop snapshot, or too large), stopping its\n"
    "                            command if it still runs. A source that is slow or silent is never\n"
    "                            stopped for it. Default: 5.\n"
    "     --log <file>           Write the messages of the aggregator and of the commands to <file>\n"
    "                            rather than to stderr, which nvtop would draw over.\n"
    "  -h --help                 Print this help and exit\n"
    "  -v --version              Print the version and exit\n"
    "\n"
    "Example: nvtop-aggregate --log aggregate.log 'ssh a nvtop -l' 'ssh b nvtop -l' | nvtop -R -\n";

enum long_only_option { retry_for_option = 256, max_failures_option, log_option };

const struct option long_options[] = {
    {"delay", required_argument, nullptr, 'd'},
    {"timeout", required_argument, nullptr, 't'},
    {"retry-for", required_argument, nullptr, retry_for_option},
    {"max-failures", required_argument, nullptr, max_failures_option},
    {"log", required_argument, nullptr, log_option},
    {"help", no_argument, nullptr, 'h'},
    {"version", no_argument, nullptr, 'v'},
    {nullptr, 0, nullptr, 0},
};

bool parse_number(const char *text, double max, double *value) {
  char *end;
  errno = 0;
  double parsed = std::strtod(text, &end);
  if (errno || end == text || *end || !(parsed >= 0.) || parsed > max)
    return false;
  *value = parsed;
  return true;
}

[[noreturn]] void usage_error(const char *format, const char *argument) {
  std::fprintf(stderr, "nvtop-aggregate: ");
  std::fprintf(stderr, format, argument);
  std::fprintf(stderr, "\nTry nvtop-aggregate --help\n");
  std::exit(EXIT_FAILURE);
}

std::chrono::milliseconds milliseconds(double seconds) {
  return std::chrono::milliseconds(static_cast<long long>(seconds * 1000.));
}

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
  std::string base_label;  // Its host, shortened, or "aggregator N"
  std::string label;       // What its devices are named with: base_label, maybe with "#N"
};

// The host of the devices of a source, shortened so that the names of the
// devices stay readable
std::string base_label_of(const merged_source &merged) {
  constexpr size_t longest = 24;
  std::string host = aggregator_snapshot_host(merged.input->updates().read_buffer().snapshot);
  if (host.empty())
    return "aggregator " + std::to_string(merged.input->index());
  if (host.size() > longest)
    host = host.substr(0, longest - 1) + "~";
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
    if (shared || label_taken(sources, label))
      label += "#" + std::to_string(merged.input->index());
    merged.label = label;
  }
}

} // namespace

int main(int argc, char **argv) {
  if (getuid() != geteuid() || getgid() != getegid()) {
    std::fprintf(stderr, "nvtop-aggregate: refusing to run setuid or setgid: it runs the commands it is given\n");
    return EXIT_FAILURE;
  }

  aggregator_settings settings;
  std::chrono::milliseconds delay{1000};
  const char *log_path = nullptr;
  int option;
  double number;
  while ((option = getopt_long(argc, argv, "+d:t:hv", long_options, nullptr)) != -1) {
    switch (option) {
    case 'd':
      if (!parse_number(optarg, 1e6, &number) || number < 1.)
        usage_error("invalid delay \"%s\"", optarg);
      delay = milliseconds(number / 10.);
      break;
    case 't':
      if (!parse_number(optarg, 1e6, &number) || number <= 0.)
        usage_error("invalid timeout \"%s\"", optarg);
      settings.timeout = milliseconds(number);
      break;
    case retry_for_option:
      if (!parse_number(optarg, 1e9, &number))
        usage_error("invalid retry time \"%s\"", optarg);
      settings.retry_for = milliseconds(number);
      break;
    case max_failures_option:
      if (!parse_number(optarg, 1e6, &number) || number < 1. || number != static_cast<unsigned>(number))
        usage_error("invalid number of failures \"%s\"", optarg);
      settings.max_failures = static_cast<unsigned>(number);
      break;
    case log_option:
      log_path = optarg;
      break;
    case 'h':
      std::fputs(help_text, stdout);
      return EXIT_SUCCESS;
    case 'v':
      std::puts("nvtop-aggregate version " NVTOP_VERSION_STRING);
      return EXIT_SUCCESS;
    default:
      std::fprintf(stderr, "Try nvtop-aggregate --help\n");
      return EXIT_FAILURE;
    }
  }
  if (optind == argc)
    usage_error("%s", "no source to read");
  if (static_cast<unsigned>(argc - optind) > max_sources)
    usage_error("%s", "too many sources, the most is 64");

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
  setvbuf(stderr, nullptr, _IOLBF, 0);

  // nvtop exiting closes stdout: writing then fails with EPIPE, which ends
  // the aggregator
  std::signal(SIGPIPE, SIG_IGN);
  struct sigaction stop_action = {};
  stop_action.sa_handler = handle_stop_signal;
  sigemptyset(&stop_action.sa_mask);
  sigaction(SIGINT, &stop_action, nullptr);
  sigaction(SIGTERM, &stop_action, nullptr);
  sigaction(SIGHUP, &stop_action, nullptr);

  std::vector<merged_source> sources;
  sources.reserve(static_cast<size_t>(argc - optind));
  for (int i = optind; i < argc; ++i) {
    merged_source merged;
    merged.input = std::make_unique<source>(static_cast<unsigned>(i - optind + 1), argv[i], settings);
    sources.push_back(std::move(merged));
  }
  // The signals go to the main thread, whose sleep they interrupt: the
  // threads of the sources start with them blocked
  sigset_t stop_signals, previous;
  sigemptyset(&stop_signals);
  sigaddset(&stop_signals, SIGINT);
  sigaddset(&stop_signals, SIGTERM);
  sigaddset(&stop_signals, SIGHUP);
  pthread_sigmask(SIG_BLOCK, &stop_signals, &previous);
  for (merged_source &merged : sources)
    merged.input->start();
  pthread_sigmask(SIG_SETMASK, &previous, nullptr);

  aggregator_output_ptr output(aggregator_output_new());
  if (!output) {
    std::fprintf(stderr, "nvtop-aggregate: out of memory\n");
    return EXIT_FAILURE;
  }
  const auto start = std::chrono::steady_clock::now();
  bool started = false, changed = false;
  int status = EXIT_SUCCESS;
  while (!stop_signal) {
    auto now = std::chrono::steady_clock::now();
    bool all_finished = true, all_heard = true;
    for (merged_source &merged : sources) {
      // An update taken holds the names its source wrote: it is labeled
      // once, before it is first written
      if (merged.input->updates().take()) {
        merged.has_update = true;
        merged.labeled = merged.cleared = false;
        changed = true;
      }
      bool finished = merged.input->finished();
      all_finished &= finished;
      all_heard &= merged.has_update || finished;
      // Stale values must not pass for fresh ones
      if (merged.has_update && !merged.cleared &&
          (finished || now - merged.input->updates().read_buffer().received > settings.timeout)) {
        aggregator_snapshot_clear_readings(merged.input->updates().read_buffer().snapshot);
        merged.cleared = true;
        changed = true;
      }
    }
    // The first output waits for all sources, for a while, so that it holds
    // all the devices and their names are chosen together
    if (!started && (all_heard || now - start >= settings.timeout))
      started = true;
    if (started && changed) {
      choose_labels(sources);
      for (merged_source &merged : sources) {
        if (!merged.has_update)
          continue;
        source_update &update = merged.input->updates().read_buffer();
        if (!merged.labeled) {
          aggregator_snapshot_label_devices(update.snapshot, merged.label.c_str());
          merged.labeled = true;
        }
        aggregator_output_add(output.get(), update.snapshot);
      }
      if (!aggregator_output_write(output.get(), stdout)) {
        if (errno != EPIPE) {
          std::fprintf(stderr, "nvtop-aggregate: cannot write the snapshots: %s\n", std::strerror(errno));
          status = EXIT_FAILURE;
        }
        break;
      }
      changed = false;
    }
    if (all_finished)
      break;
    struct timespec pause = {static_cast<time_t>(delay.count() / 1000),
                             static_cast<long>(delay.count() % 1000) * 1000000};
    nanosleep(&pause, nullptr);
  }
  for (merged_source &merged : sources)
    merged.input->stop();
  std::fflush(stderr);
  // The threads of the sources may be blocked reading: end without them
  std::_Exit(status);
}
