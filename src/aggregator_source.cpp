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

#include "nvtop/aggregator_source.hpp"

#include <algorithm>
#include <cerrno>
#include <csignal>
#include <cstdio>
#include <cstring>
#include <fcntl.h>
#include <new>
#include <spawn.h>
#include <sys/wait.h>
#include <unistd.h>

extern char **environ;

namespace {

// Largest update kept, as in nvtop --replay
constexpr size_t max_update_length = 4u << 20;
constexpr std::chrono::seconds first_backoff{1}, longest_backoff{30};

} // namespace

source_update::source_update() : snapshot(aggregator_snapshot_new()) {
  if (!snapshot)
    throw std::bad_alloc();
}

source_update::~source_update() { aggregator_snapshot_delete(snapshot); }

source::source(unsigned index, std::string spec, const aggregator_settings &settings)
    : index_(index), spec_(spec), is_path_(!spec.empty() && spec[0] == '@'), settings_(settings) {}

// One message per call, so that the lines of the threads do not mix
template <typename... Args> void source::report(const char *format, Args... args) const {
  char message[1024];
  std::snprintf(message, sizeof(message), format, args...);
  std::fprintf(stderr, "nvtop-aggregate: source %u (%s): %s\n", index_, spec_.c_str(), message);
}

void source::start() {
  thread_ = std::thread(&source::run, this);
  thread_.detach();
}

void source::stop() {
  std::lock_guard<std::mutex> lock(mutex_);
  stopping_ = true;
  if (child_ > 0)
    kill(-child_, SIGTERM);
  wake_.notify_all();
}

void source::kill_child() {
  std::lock_guard<std::mutex> lock(mutex_);
  if (child_ > 0)
    kill(-child_, SIGTERM);
}

void source::run() {
  last_valid_ = std::chrono::steady_clock::now();
  if (is_path_) {
    int fd = open(spec_.c_str() + 1, O_RDONLY | O_CLOEXEC);
    if (fd < 0) {
      report("cannot open it: %s", std::strerror(errno));
    } else {
      read_updates(fd);
      close(fd);
    }
  } else {
    run_commands();
  }
  finished_.store(true, std::memory_order_release);
}

void source::run_commands() {
  auto backoff = std::chrono::duration_cast<std::chrono::milliseconds>(first_backoff);
  for (;;) {
    int fd;
    {
      std::lock_guard<std::mutex> lock(mutex_);
      if (stopping_)
        return;
      if (!spawn(&fd)) {
        report("cannot run it: %s", std::strerror(errno));
        return;
      }
    }
    run_had_valid_ = false;
    outcome result = read_updates(fd);
    close(fd);
    if (result == outcome::stopped_reading)
      kill_child();
    int status = 0;
    pid_t child;
    {
      std::lock_guard<std::mutex> lock(mutex_);
      child = child_;
    }
    while (waitpid(child, &status, 0) < 0 && errno == EINTR)
      ;
    {
      std::lock_guard<std::mutex> lock(mutex_);
      child_ = 0;
      if (stopping_)
        return;
    }
    if (result == outcome::stopped_reading)
      return;

    // A run that sent a valid update starts the backoff over
    if (run_had_valid_)
      backoff = std::chrono::duration_cast<std::chrono::milliseconds>(first_backoff);
    auto now = std::chrono::steady_clock::now();
    if (settings_.retry_for.count() > 0 && now - last_valid_ >= settings_.retry_for) {
      report("no valid update for %llds, giving up",
             static_cast<long long>(std::chrono::duration_cast<std::chrono::seconds>(settings_.retry_for).count()));
      return;
    }
    if (!failing_) {
      if (WIFEXITED(status))
        report("exited with status %d, retrying", WEXITSTATUS(status));
      else if (WIFSIGNALED(status))
        report("killed by signal %d, retrying", WTERMSIG(status));
      else
        report("%s", "ended, retrying");
      failing_ = true;
    }
    std::unique_lock<std::mutex> lock(mutex_);
    if (wake_.wait_for(lock, backoff, [this] { return stopping_; }))
      return;
    backoff = std::min(backoff * 2, std::chrono::duration_cast<std::chrono::milliseconds>(longest_backoff));
  }
}

// Runs the command with sh -c, in a process group of its own so that it can
// be stopped with all it started, reading /dev/null rather than the keys of
// the terminal. Called with mutex_ held. Returns the read end of its stdout.
bool source::spawn(int *fd) {
  int fds[2];
  // Close-on-exec, so that the commands of the other sources do not keep the
  // pipe open past the end of this one
  if (pipe2(fds, O_CLOEXEC) != 0)
    return false;
  posix_spawn_file_actions_t actions;
  posix_spawnattr_t attributes;
  posix_spawn_file_actions_init(&actions);
  posix_spawn_file_actions_adddup2(&actions, fds[1], STDOUT_FILENO);
  posix_spawn_file_actions_addopen(&actions, STDIN_FILENO, "/dev/null", O_RDONLY, 0);
  posix_spawnattr_init(&attributes);
  // The aggregator ignores SIGPIPE, which the command would inherit
  sigset_t defaults, none;
  sigemptyset(&defaults);
  sigaddset(&defaults, SIGPIPE);
  sigaddset(&defaults, SIGINT);
  sigaddset(&defaults, SIGTERM);
  sigemptyset(&none);
  posix_spawnattr_setsigdefault(&attributes, &defaults);
  posix_spawnattr_setsigmask(&attributes, &none);
  posix_spawnattr_setpgroup(&attributes, 0);
  posix_spawnattr_setflags(&attributes, POSIX_SPAWN_SETPGROUP | POSIX_SPAWN_SETSIGDEF | POSIX_SPAWN_SETSIGMASK);
  char sh[] = "sh", dash_c[] = "-c";
  std::string command = spec_;
  char *argv[] = {sh, dash_c, &command[0], nullptr};
  pid_t child;
  int error = posix_spawn(&child, "/bin/sh", &actions, &attributes, argv, environ);
  posix_spawn_file_actions_destroy(&actions);
  posix_spawnattr_destroy(&attributes);
  close(fds[1]);
  if (error != 0) {
    close(fds[0]);
    errno = error;
    return false;
  }
  child_ = child;
  *fd = fds[0];
  return true;
}

// Counts a document that is not a snapshot. Returns true once there were too
// many in a row.
bool source::count_failure(const char *what) {
  if (!failing_ || failures_ == 0)
    report("%s", what);
  failing_ = true;
  if (++failures_ < settings_.max_failures)
    return false;
  report("%u invalid updates in a row, giving up", failures_);
  return true;
}

source::outcome source::read_updates(int fd) {
  aggregator_framer *framer = aggregator_framer_new(max_update_length);
  if (!framer) {
    report("%s", "out of memory");
    return outcome::stopped_reading;
  }
  outcome result = outcome::ended;
  char data[65536];
  for (;;) {
    ssize_t got = read(fd, data, sizeof(data));
    if (got < 0 && errno == EINTR)
      continue;
    if (got <= 0)
      break;
    size_t skipped = aggregator_framer_skipped(framer);
    if (!aggregator_framer_append(framer, data, static_cast<size_t>(got))) {
      report("%s", "out of memory");
      result = outcome::stopped_reading;
      break;
    }
    const char *document;
    size_t length;
    bool stop_reading = false;
    for (enum aggregator_frame frame;
         !stop_reading && (frame = aggregator_framer_next(framer, &document, &length)) != aggregator_frame_none;) {
      if (frame == aggregator_frame_too_large) {
        stop_reading = count_failure("an update is too large");
        continue;
      }
      // A writer stopped in the middle of an update: what follows is fine
      if (frame == aggregator_frame_cut_short)
        continue;
      source_update &update = updates_.write_buffer();
      const char *error = nullptr;
      if (!aggregator_snapshot_parse(update.snapshot, document, length, &error)) {
        char what[256];
        std::snprintf(what, sizeof(what), "invalid update: %s", error);
        stop_reading = count_failure(what);
        continue;
      }
      unsigned version = aggregator_snapshot_format_version(update.snapshot);
      if (version != aggregator_format_version()) {
        report("snapshot format version %u, this aggregator reads version %u: giving up", version,
               aggregator_format_version());
        stop_reading = true;
        continue;
      }
      unsigned dropped_devices, dropped_processes, dropped_functions;
      aggregator_snapshot_dropped(update.snapshot, &dropped_devices, &dropped_processes, &dropped_functions);
      if (!dropped_reported_ && (dropped_devices || dropped_processes || dropped_functions)) {
        report("an update was past the limits: %u device(s), %u process(es), %u SR-IOV function(s) left out",
               dropped_devices, dropped_processes, dropped_functions);
        dropped_reported_ = true;
      }
      // The buffer is the main thread's once published: not touched after
      auto now = std::chrono::steady_clock::now();
      update.received = now;
      updates_.publish();
      last_valid_ = now;
      run_had_valid_ = true;
      failures_ = 0;
      if (failing_) {
        report("%s", "back");
        failing_ = false;
      }
    }
    // Bytes outside of any document, e.g. a message instead of the snapshots
    if (!stop_reading && aggregator_framer_skipped(framer) > skipped)
      stop_reading = count_failure("sent something else than snapshots");
    if (stop_reading) {
      result = outcome::stopped_reading;
      break;
    }
  }
  aggregator_framer_delete(framer);
  return result;
}
