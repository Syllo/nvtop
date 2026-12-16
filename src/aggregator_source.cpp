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
#include <poll.h>
#include <spawn.h>
#include <sys/wait.h>
#include <system_error>
#include <unistd.h>

extern char **environ;

namespace {

constexpr std::chrono::seconds first_backoff{1}, longest_backoff{30};
// A command whose output ended has that long to exit before it is stopped,
// and one stopped that long to exit before it is killed
constexpr std::chrono::seconds exit_grace{1};

} // namespace

source_update::source_update() : snapshot(aggregator_snapshot_new()) {
  if (!snapshot)
    throw std::bad_alloc();
}

source_update::~source_update() { aggregator_snapshot_delete(snapshot); }

// Made before the threads start, so no command is spawned before the pipe is
// close-on-exec
wakeup::wakeup() {
  if (pipe(fds_) != 0)
    throw std::system_error(errno, std::generic_category(), "pipe");
  for (int fd : fds_) {
    if (fcntl(fd, F_SETFD, FD_CLOEXEC) != 0 || fcntl(fd, F_SETFL, fcntl(fd, F_GETFL) | O_NONBLOCK) != 0) {
      int error = errno;
      close(fds_[0]);
      close(fds_[1]);
      throw std::system_error(error, std::generic_category(), "fcntl");
    }
  }
}

wakeup::~wakeup() {
  close(fds_[0]);
  close(fds_[1]);
}

// A full pipe already wakes the main thread: the byte is not needed
void wakeup::notify() {
  ssize_t written;
  do
    written = write(fds_[1], "", 1);
  while (written < 0 && errno == EINTR);
}

bool wakeup::wait(std::chrono::milliseconds timeout, int hangup_fd) {
  // Checked once the wait is over, not during it: on macOS, poll tells the
  // hangup of a pipe only with POLLOUT asked, which a writable pipe answers at
  // once. The wait is a second at most, so that the hangup is seen that soon.
  if (hangup_fd >= 0)
    timeout = std::min(timeout, std::chrono::milliseconds(1000));
  struct pollfd woken = {fds_[0], POLLIN, 0};
  if (poll(&woken, 1, static_cast<int>(std::min<long long>(timeout.count(), 1 << 30))) > 0 &&
      (woken.revents & POLLIN)) {
    char drained[64];
    while (read(fds_[0], drained, sizeof(drained)) > 0)
      ;
  }
  if (hangup_fd < 0)
    return false;
  struct pollfd hangup = {hangup_fd, POLLOUT, 0};
  return poll(&hangup, 1, 0) > 0 && (hangup.revents & (POLLERR | POLLHUP));
}

source::source(unsigned index, std::string spec, const aggregator_settings &settings, wakeup &wake_main)
    : index_(index), spec_(spec), is_path_(!spec.empty() && spec[0] == '@'), settings_(settings),
      wake_main_(wake_main) {}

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

bool source::running() {
  std::lock_guard<std::mutex> lock(mutex_);
  return child_ > 0;
}

void source::kill_command() { kill_child(SIGKILL); }

void source::kill_child(int signal) {
  std::lock_guard<std::mutex> lock(mutex_);
  if (child_ > 0)
    kill(-child_, signal);
}

// Waits for the command to exit, without reaping it: until then its process
// group cannot be another one, which kill_child() and stop() would signal.
// Its output ended, so one that goes on can send nothing more and would
// keep the source from starting it again or from ending: it is stopped,
// then killed if it does not stop.
void source::wait_for_exit(pid_t child, bool stopped) {
  auto deadline = std::chrono::steady_clock::now() + (stopped ? stop_grace : exit_grace);
  bool killed = false;
  for (;;) {
    siginfo_t info;
    info.si_pid = 0;
    if (waitid(P_PID, static_cast<id_t>(child), &info, WEXITED | WNOWAIT | WNOHANG) == 0 ? info.si_pid == child
                                                                                         : errno != EINTR)
      return;
    if (!killed && std::chrono::steady_clock::now() >= deadline) {
      if (!stopped) {
        report("%s", "its output ended, but it goes on: stopping it");
        kill_child(SIGTERM);
        stopped = true;
        deadline = std::chrono::steady_clock::now() + stop_grace;
      } else {
        report("%s", "it does not stop: killing it");
        kill_child(SIGKILL);
        killed = true;
      }
    }
    // stop() wakes it, having stopped the command
    std::unique_lock<std::mutex> lock(mutex_);
    wake_.wait_for(lock, std::chrono::milliseconds(50));
    if (stopping_ && !stopped) {
      stopped = true;
      deadline = std::chrono::steady_clock::now() + stop_grace;
    }
  }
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
  wake_main_.notify();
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
      kill_child(SIGTERM);
    int status = 0;
    pid_t child;
    {
      std::lock_guard<std::mutex> lock(mutex_);
      child = child_;
    }
    // Then reaped with child_ cleared at once
    wait_for_exit(child, result == outcome::stopped_reading);
    {
      std::lock_guard<std::mutex> lock(mutex_);
      // Stopped or exited, the command may leave running what it started,
      // e.g. in the background: they are killed while the command is not
      // reaped yet, so that its process group cannot be another one
      kill(-child, SIGKILL);
      while (waitpid(child, &status, 0) < 0 && errno == EINTR)
        ;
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

// Runs the command with sh -c, in a session of its own, without a terminal: a
// command that would ask for a password, e.g. ssh, fails rather than waits
// stopped for the terminal, and its prompt does not draw over nvtop. It leads
// a process group too, so that it can be stopped with all it started. It
// reads /dev/null. Called with mutex_ held. Returns the read end of its
// stdout.
bool source::spawn(int *fd) {
  // The commands of the other sources must not keep this pipe open past the
  // end of this one. On Linux, the pipe is close-on-exec. macOS has no pipe2:
  // the command is spawned with POSIX_SPAWN_CLOEXEC_DEFAULT instead, which
  // closes in it every descriptor the file actions below do not set up.
  int fds[2];
#ifdef __APPLE__
  if (pipe(fds) != 0)
    return false;
#else
  if (pipe2(fds, O_CLOEXEC) != 0)
    return false;
#endif
  posix_spawn_file_actions_t actions;
  posix_spawnattr_t attributes;
  posix_spawn_file_actions_init(&actions);
  posix_spawn_file_actions_adddup2(&actions, fds[1], STDOUT_FILENO);
  posix_spawn_file_actions_addopen(&actions, STDIN_FILENO, "/dev/null", O_RDONLY, 0);
#ifdef __APPLE__
  // Its messages go where those of the aggregator go
  posix_spawn_file_actions_addinherit_np(&actions, STDERR_FILENO);
#endif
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
  short flags = POSIX_SPAWN_SETSIGDEF | POSIX_SPAWN_SETSIGMASK;
#ifdef POSIX_SPAWN_SETSID
  // Not POSIX_SPAWN_SETPGROUP as well: setpgid fails for a session leader
  flags |= POSIX_SPAWN_SETSID;
#else
  // Older C libraries, e.g. glibc before 2.26: in the session of the
  // aggregator, where a command that asks for a password waits stopped
  posix_spawnattr_setpgroup(&attributes, 0);
  flags |= POSIX_SPAWN_SETPGROUP;
#endif
#ifdef __APPLE__
  flags |= POSIX_SPAWN_CLOEXEC_DEFAULT;
#endif
  posix_spawnattr_setflags(&attributes, flags);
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

// The updates are handed over at the pace their writer wrote them: the local
// time since the first update advances as much as the time of the updates
// since that of the first. One that comes late, after the writer or the
// network stalled, is due at once, so that the source catches up rather than
// shows old values next to the recent ones of the others. An update without a
// time is due at once. While waiting, nothing more is read: a writer that is
// ahead waits, and a file is not read whole. As in nvtop --replay, the pace
// starts again from an update:
// - of a new run of a command;
// - whose time goes back;
// - that comes long after the previous one (aggregator_longest_gap), e.g. a
//   recording appended to another after a reboot;
// - that arrives early while the thread waited for the input: the writer
//   cannot be ahead of the live stream it sends, so its clock runs faster
//   than the local one, and the source would fall behind more and more. A
//   file never makes the thread wait: it is paced by its times.
bool source::wait_until_due(const aggregator_snapshot *snapshot, bool arrived_after_wait) {
  unsigned interval;
  if (aggregator_snapshot_update_interval(snapshot, &interval))
    update_interval_ = interval;
  unsigned long long time;
  if (!aggregator_snapshot_time(snapshot, &time))
    return true;
  auto now = std::chrono::steady_clock::now();
  // Far from the nanoseconds of steady_clock overflowing, whatever the times
  // read: some 35 years
  constexpr unsigned long long longest_wait = 1ull << 40;
  auto due_from = [&](unsigned long long start_time) {
    unsigned long long ahead = std::min(time - start_time, longest_wait);
    return local_start_ + std::chrono::milliseconds(static_cast<long long>(ahead));
  };
  bool restart = !paced_ || time < last_time_ || time - last_time_ > aggregator_longest_gap(update_interval_) ||
                 (arrived_after_wait && due_from(stream_start_) > now);
  if (restart) {
    paced_ = true;
    local_start_ = now;
    stream_start_ = time;
  }
  last_time_ = time;
  auto due = due_from(stream_start_);
  std::unique_lock<std::mutex> lock(mutex_);
  return !wake_.wait_until(lock, due, [this] { return stopping_; });
}

// Takes the updates the framer has. At the end of a clean run, the last one
// is closed by the end: if it does not parse, the writer was stopped in the
// middle of it, which is no failure. Returns true to stop reading.
bool source::take_updates(aggregator_framer *framer, bool at_end) {
  const char *document;
  size_t length;
  for (enum aggregator_frame frame;
       (frame = aggregator_framer_next(framer, &document, &length)) != aggregator_frame_none;) {
    if (frame == aggregator_frame_not_sequence) {
      report("%s", "sends no JSON text sequence (RFC 7464), as nvtop -l writes: giving up");
      return true;
    }
    if (frame == aggregator_frame_too_large) {
      if (count_failure("an update is too large"))
        return true;
      continue;
    }
    source_update &update = updates_.write_buffer();
    const char *error = nullptr;
    if (!aggregator_snapshot_parse(update.snapshot, document, length, &error)) {
      if (at_end)
        continue;
      char what[256];
      std::snprintf(what, sizeof(what), "invalid update: %s", error);
      if (count_failure(what))
        return true;
      continue;
    }
    unsigned version = aggregator_snapshot_format_version(update.snapshot);
    if (version != aggregator_format_version()) {
      report("snapshot format version %u, this aggregator reads version %u: giving up", version,
             aggregator_format_version());
      return true;
    }
    unsigned dropped_devices, dropped_processes, dropped_functions;
    aggregator_snapshot_dropped(update.snapshot, &dropped_devices, &dropped_processes, &dropped_functions);
    if (!dropped_reported_ && (dropped_devices || dropped_processes || dropped_functions)) {
      report("an update was past the limits: %u device(s), %u process(es), %u SR-IOV function(s) left out",
             dropped_devices, dropped_processes, dropped_functions);
      dropped_reported_ = true;
    }
    bool arrived_after_wait = starved_;
    starved_ = false;
    if (!wait_until_due(update.snapshot, arrived_after_wait))
      return true;
    // The buffer is the main thread's once published: not touched after
    auto now = std::chrono::steady_clock::now();
    update.received = now;
    updates_.publish();
    wake_main_.notify();
    last_valid_ = now;
    run_had_valid_ = true;
    failures_ = 0;
    if (failing_) {
      report("%s", "back");
      failing_ = false;
    }
  }
  return false;
}

source::outcome source::read_updates(int fd) {
  paced_ = starved_ = false;
  aggregator_framer *framer = aggregator_framer_new(aggregator_max_update_length());
  if (!framer) {
    report("%s", "out of memory");
    return outcome::stopped_reading;
  }
  outcome result = outcome::ended;
  char data[65536];
  for (;;) {
    // What was received is used up, and the next update has not arrived:
    // it will come live
    struct pollfd readable = {fd, POLLIN, 0};
    if (poll(&readable, 1, 0) == 0)
      starved_ = true;
    ssize_t got = read(fd, data, sizeof(data));
    if (got < 0 && errno == EINTR)
      continue;
    // After a read error, the last update may be partial: it is dropped
    bool clean_end = got == 0;
    if (got <= 0 && !clean_end)
      break;
    if (clean_end ? !aggregator_framer_end(framer)
                  : !aggregator_framer_append(framer, data, static_cast<size_t>(got))) {
      report("%s", "out of memory");
      result = outcome::stopped_reading;
      break;
    }
    if (take_updates(framer, clean_end)) {
      result = outcome::stopped_reading;
      break;
    }
    if (clean_end)
      break;
  }
  aggregator_framer_delete(framer);
  return result;
}
