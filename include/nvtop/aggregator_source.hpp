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

#ifndef NVTOP_AGGREGATOR_SOURCE_HPP__
#define NVTOP_AGGREGATOR_SOURCE_HPP__

#include "nvtop/aggregator_core.h"
#include "nvtop/triple_buffer.hpp"

#include <atomic>
#include <chrono>
#include <condition_variable>
#include <mutex>
#include <string>
#include <sys/types.h>
#include <thread>

struct aggregator_settings {
  // A source with no valid update for that long has its devices shown
  // without readings
  std::chrono::milliseconds timeout{5000};
  // A command that exits is started again until it went that long without a
  // valid update; zero retries forever
  std::chrono::milliseconds retry_for{300000};
  // Invalid documents in a row after which a source is stopped
  unsigned max_failures = 5;
};

// A valid update of a source, and when it was received
struct source_update {
  source_update();
  ~source_update();
  source_update(const source_update &) = delete;
  source_update &operator=(const source_update &) = delete;

  aggregator_snapshot *snapshot;
  std::chrono::steady_clock::time_point received;
};

// One input of the aggregator: a command, run with sh -c and started again
// when it exits, or a file or named pipe, written "@path" on the command
// line. A thread of its own reads it, and hands its updates to the main
// thread through updates().
class source {
public:
  source(unsigned index, std::string spec, const aggregator_settings &settings);
  source(const source &) = delete;
  source &operator=(const source &) = delete;

  void start();
  // From the main thread: stops the command and does not start it again. The
  // thread is left to end on its own.
  void stop();

  unsigned index() const { return index_; }
  const std::string &spec() const { return spec_; }
  // The main thread is the reader of the updates
  triple_buffer<source_update> &updates() { return updates_; }
  // Nothing more will come from the source
  bool finished() const { return finished_.load(std::memory_order_acquire); }

private:
  enum class outcome { ended, stopped_reading };

  void run();
  void run_commands();
  bool spawn(int *fd);
  // Reads the updates of one run until it ends, or the source is stopped for
  // what it sent
  outcome read_updates(int fd);
  bool count_failure(const char *what);
  void kill_child();
  template <typename... Args> void report(const char *format, Args... args) const;

  const unsigned index_;
  const std::string spec_;
  const bool is_path_;
  const aggregator_settings settings_;
  triple_buffer<source_update> updates_;
  std::atomic<bool> finished_{false};
  std::thread thread_;

  // Shared with stop(): no command starts once stopping_ is set
  std::mutex mutex_;
  std::condition_variable wake_;
  bool stopping_ = false;
  pid_t child_ = 0;

  // Only used by the thread of the source
  unsigned failures_ = 0;
  bool failing_ = false;       // A failure was reported, and no valid update since
  bool run_had_valid_ = false; // The current run sent a valid update
  std::chrono::steady_clock::time_point last_valid_;
  bool dropped_reported_ = false;
};

#endif // NVTOP_AGGREGATOR_SOURCE_HPP__
