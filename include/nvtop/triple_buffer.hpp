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

#ifndef NVTOP_TRIPLE_BUFFER_HPP__
#define NVTOP_TRIPLE_BUFFER_HPP__

#include <atomic>
#include <cstdint>

// Hands the latest value a writer thread produced to a reader thread without
// a lock and without copying: of three buffers, the writer fills one, the
// reader holds another, and the third waits in between. Each thread only ever
// touches its own buffer.
//
// The buffer in between is named by its index, with update_ready telling that
// the writer put it there since the reader last took one. Without that bit,
// the reader could not tell a new value from the buffer it handed back last
// time: the writer reuses the buffers, and can put back the very one the
// reader left, filled again.
template <typename T> class triple_buffer {
public:
  triple_buffer() : shared_(slot{2, 0}) {}
  triple_buffer(const triple_buffer &) = delete;
  triple_buffer &operator=(const triple_buffer &) = delete;

  // The writer's side

  T &write_buffer() { return buffers_[writing_]; }
  // Hands the buffer written over, and gives another one to write next. A
  // value the reader has not taken yet is replaced: it gets the newest.
  void publish() {
    slot previous = shared_.exchange(slot{writing_, 1}, std::memory_order_acq_rel);
    writing_ = previous.buffer;
  }

  // The reader's side

  T &read_buffer() { return buffers_[reading_]; }
  const T &read_buffer() const { return buffers_[reading_]; }
  // Takes the newest value published, if one came since the last call: true
  // when read_buffer() changed
  bool take() {
    if (!shared_.load(std::memory_order_acquire).update_ready)
      return false;
    // Only the writer sets update_ready: what is there now is at least as new
    slot previous = shared_.exchange(slot{reading_, 0}, std::memory_order_acq_rel);
    reading_ = previous.buffer;
    return true;
  }

private:
  struct slot {
    std::uint32_t buffer : 2;
    std::uint32_t update_ready : 1;
  };

  T buffers_[3];
  std::atomic<slot> shared_;
  std::uint32_t writing_ = 0; // Only used by the writer
  std::uint32_t reading_ = 1; // Only used by the reader
};

#endif // NVTOP_TRIPLE_BUFFER_HPP__
