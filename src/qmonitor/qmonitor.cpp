/* SPDX-License-Identifier: GPL-3.0-or-later */
#include "qmonitor_internal.h"

#include <climits>
#include <cmath>
#include <condition_variable>
#include <cstdio>
#include <memory>
#include <mutex>
#include <string>
#include <thread>

namespace nvtop {
bool monitor_sdk_compatible(qaicGetAicVersion_t version_query) {
  uint16_t major = 0, minor = 0;
  const char *patch = nullptr, *variant = nullptr;
  return version_query && version_query(&major, &minor, &patch, &variant) == QS_SUCCESS &&
         major == LRT_LIB_MAJOR_VERSION && minor == LRT_LIB_MINOR_VERSION;
}

void MonitorMetrics::configure(uint16_t mask, MonitorClock::time_point now) {
  processors_ = {};
  mask_ = mask;
  // Give every acknowledged NSP the full staleness delay to report.
  for (auto &processor : processors_)
    processor.last_event = now;
}

void MonitorMetrics::ingest(const qproto::QMonitorServiceEvent &message, int qid, MonitorClock::time_point now) {
  for (const auto &event : message.event()) {
    if (event.hdr().status() != qproto::QMonitorServiceEvent::SUCCESS ||
        event.hdr().qid() != static_cast<unsigned>(qid) || !event.has_qdss_event())
      continue;
    for (const auto &trace : event.qdss_event().trace()) {
      int id = trace.processor_id();
      // QAicMonitor.proto defines physical processor_id as 0..15, with -1
      // for QSM. processor_type is a display label; its suffix is not an ID.
      // Do not guess a numbering convention for producers omitting the ID.
      if (!trace.has_sysmon() || id < 0 || id >= static_cast<int>(monitor_processor_count) || !(mask_ & (1u << id)))
        continue;
      auto &processor = processors_[id];
      if (trace.time_stamp() && trace.time_stamp() <= processor.last_timestamp)
        continue;
      processor.last_timestamp = trace.time_stamp();
      const auto &sysmon = trace.sysmon();
      if (!sysmon.pcycles_diff()) {
        processor.hvx_valid = processor.hmx_valid = false;
        continue;
      }
      for (const auto &pmu : sysmon.pmu_data()) {
        if (pmu.event_id() == 0x100) {
          processor.hvx_valid = pmu.event_data() <= uint64_t(sysmon.pcycles_diff()) * 2;
          processor.hvx = 50.0 * pmu.event_data() / sysmon.pcycles_diff();
          processor.hvx_time = processor.last_event = now;
        } else if (pmu.event_id() == 0x200) {
          processor.hmx_valid = pmu.event_data() <= sysmon.pcycles_diff();
          processor.hmx = 100.0 * pmu.event_data() / sysmon.pcycles_diff();
          processor.hmx_time = processor.last_event = now;
        }
      }
    }
  }
}

nvtop_qmonitor_sample MonitorMetrics::read(MonitorClock::time_point now) const {
  nvtop_qmonitor_sample sample{};
  if (!mask_)
    return sample;
  double hvx = 0, hmx = 0;
  unsigned count = 0;
  sample.hvx_valid = sample.hmx_valid = true;
  const auto max_age = std::chrono::seconds(monitor_stale_seconds);
  for (unsigned i = 0; i < monitor_processor_count; ++i) {
    if (!(mask_ & (1u << i)))
      continue;
    ++count;
    const auto &processor = processors_[i];
    sample.hvx_valid = sample.hvx_valid && processor.hvx_valid && now - processor.hvx_time < max_age;
    sample.hmx_valid = sample.hmx_valid && processor.hmx_valid && now - processor.hmx_time < max_age;
    hvx += processor.hvx;
    hmx += processor.hmx;
  }
  if (sample.hvx_valid)
    sample.hvx_percent = static_cast<unsigned>(std::lround(hvx / count));
  if (sample.hmx_valid)
    sample.hmx_percent = static_cast<unsigned>(std::lround(hmx / count));
  return sample;
}

bool MonitorMetrics::stale(MonitorClock::time_point now) const {
  // read() needs fresh counters from every acknowledged NSP. Reconnect when
  // any of them stops reporting, not only when the whole stream stops.
  for (unsigned i = 0; i < monitor_processor_count; ++i)
    if ((mask_ & (1u << i)) && now - processors_[i].last_event >= std::chrono::seconds(monitor_stale_seconds))
      return true;
  return false;
}
} // namespace nvtop

struct nvtop_qmonitor {
  nvtop::MonitorApi api;
  unsigned domain, bus, device, function;
  int qid = -1;
  std::mutex mutex;
  std::condition_variable wake;
  bool stopping = false;
  bool first_read = true;
  const nvtop::MonitorClock::time_point initial_read_deadline = nvtop::MonitorClock::now() + std::chrono::seconds(3);
  nvtop::MonitorMetrics metrics;
  std::thread worker;

  explicit nvtop_qmonitor(const nvtop::MonitorApi &functions) : api(functions) {}
  bool stop_requested() {
    std::lock_guard<std::mutex> lock(mutex);
    return stopping;
  }
  bool wait(unsigned seconds) {
    std::unique_lock<std::mutex> lock(mutex);
    return wake.wait_for(lock, std::chrono::seconds(seconds), [this] { return stopping; });
  }
  void clear() {
    std::lock_guard<std::mutex> lock(mutex);
    metrics.configure(0, nvtop::MonitorClock::now());
  }
};

namespace {
constexpr size_t maximum_message_bytes = 4 * 1024 * 1024;

void monitor_callback(void *buffer, size_t size, void *user_data, QStatus status) {
  auto &monitor = *static_cast<nvtop_qmonitor *>(user_data);
  // Match the SDK's C++ MonitorClient wrapper: the callback owns the event
  // buffer, including malformed events and callbacks with an error status.
  std::unique_ptr<void, qaicMonitorReleaseBuffer_t> release(buffer, monitor.api.release_buffer);
  try {
    qproto::QMonitorServiceEvent message;
    const bool valid = status == QS_SUCCESS && buffer && size <= maximum_message_bytes &&
                       message.ParseFromArray(buffer, static_cast<int>(size));
    if (!valid)
      return;
    std::lock_guard<std::mutex> lock(monitor.mutex);
    if (!monitor.stopping) {
      monitor.metrics.ingest(message, monitor.qid, nvtop::MonitorClock::now());
      monitor.wake.notify_all();
    }
  } catch (...) {
    // No C++ exception may escape into the SDK's callback thread.
    // Discard this event. Fresh counters keep their timestamps; sustained
    // failures expire naturally and reconnect through the staleness check.
  }
}

class MonitorSession {
  nvtop_qmonitor &monitor_;
  QAicContext *context_ = nullptr;
  QAicMonitorClient *client_ = nullptr;
  bool callback_added_ = false;
  bool start_sent_ = false;
  uint16_t started_mask_ = 0;

  bool request(qproto::QMonitorServiceRequest &request, qproto::QMonitorServiceResponse &response) {
    std::string wire;
    if (!request.SerializeToString(&wire) || wire.empty())
      return false;
    void *buffer = nullptr;
    size_t size = 0;
    QStatus status = monitor_.api.request(client_, &wire[0], wire.size(), &buffer, &size);
    std::unique_ptr<void, qaicMonitorReleaseBuffer_t> release(buffer, monitor_.api.release_buffer);
    return status == QS_SUCCESS && buffer && size <= maximum_message_bytes &&
           response.ParseFromArray(buffer, static_cast<int>(size));
  }

public:
  explicit MonitorSession(nvtop_qmonitor &monitor) : monitor_(monitor) {}
  ~MonitorSession() {
    // The worker is the sole request issuer, so no request is pending here.
    // De-register before releasing the objects used by the SDK callback.
    if (callback_added_)
      monitor_.api.remove_callback(client_, monitor_callback, EVENT_CB_ALL);
    if (start_sent_) {
      try {
        qproto::QMonitorServiceRequest stop;
        qproto::QMonitorServiceResponse response;
        // The server may have started sampling even if its response was lost
        // or unusable. Stop every NSP then, as the start request addressed all.
        auto add_stop = [&](int id) {
          auto *entry = stop.add_request();
          entry->set_qid(monitor_.qid);
          auto *sysmon = entry->mutable_sysmon();
          sysmon->set_neural_processor_id(id);
          sysmon->set_user_mode_enable(false);
        };
        if (!started_mask_)
          add_stop(-1);
        for (unsigned i = 0; i < nvtop::monitor_processor_count; ++i)
          if (started_mask_ & (1u << i))
            add_stop(static_cast<int>(i));
        request(stop, response);
      } catch (...) {
      }
    }
    if (client_)
      monitor_.api.release_client(client_);
    if (context_)
      monitor_.api.release_context(context_);
  }

  bool start() {
    QID devices[256];
    uint32_t count = 0;
    if (monitor_.api.device_ids(QAIC_DEVICE_TYPE_DEFAULT, 256, devices, &count) != QS_SUCCESS || count > 256)
      return false;
    int matched = -1;
    for (unsigned i = 0; i < count && !monitor_.stop_requested(); ++i) {
      QDevInfo info{};
      // V2 leaves retrying a busy device to us, rather than blocking inside
      // the older query API until that device becomes available.
      if (monitor_.api.device_info(devices[i], &info) != QS_SUCCESS)
        continue;
      const auto &pci = info.pciInfo;
      if (pci.domain == monitor_.domain && pci.bus == monitor_.bus && pci.device == monitor_.device &&
          pci.function == monitor_.function) {
        matched = devices[i];
        break;
      }
    }
    if (matched < 0 || monitor_.stop_requested())
      return false;
    {
      std::lock_guard<std::mutex> lock(monitor_.mutex);
      monitor_.qid = matched;
    }
    QID qid = matched;
    if (monitor_.api.create_context(&context_, nullptr, 1, &qid, nullptr, nullptr, nullptr, nullptr) != QS_SUCCESS)
      return false;
    qaicMonitorConfig_t config{};
    config.serverType = MONITOR_SHARED;
    config.ipAddr = qmonInetLocal;
    config.serverPort = qmonDefaultPort;
    if (monitor_.stop_requested() || monitor_.api.create_client(context_, &client_, &config) != QS_SUCCESS)
      return false;
    if (monitor_.api.add_callback(client_, monitor_callback, EVENT_CB_ALL, &monitor_) != QS_SUCCESS)
      return false;
    callback_added_ = true;
    if (monitor_.stop_requested())
      return false;

    qproto::QMonitorServiceRequest start;
    qproto::QMonitorServiceResponse response;
    auto *entry = start.add_request();
    entry->set_qid(qid);
    auto *sysmon = entry->mutable_sysmon();
    sysmon->set_neural_processor_id(-1);
    sysmon->set_user_mode_enable(true);
    sysmon->set_sampling_period_ms(100);
    sysmon->set_samples_per_set(10);
    sysmon->set_total_samples(0);
    sysmon->set_sliding_window(qproto::SysmonRequest::WINDOW_SIZE_8);
    sysmon->set_pmu_profile(qproto::SysmonRequest::PMU_PROFILE_NEURAL_PROCESSOR_UTILIZATION);
    start_sent_ = true;
    if (!request(start, response))
      return false;
    for (const auto &result : response.response()) {
      if (result.qid() != qid || !result.has_sysmon())
        continue;
      for (const auto &processor : result.sysmon().neural_processor_response()) {
        int id = processor.neural_processor_id();
        if (processor.status_code() == qproto::SUCCESS && id >= 0 &&
            id < static_cast<int>(nvtop::monitor_processor_count))
          started_mask_ |= 1u << id;
      }
    }
    if (!started_mask_)
      return false;
    std::lock_guard<std::mutex> lock(monitor_.mutex);
    monitor_.metrics.configure(started_mask_, nvtop::MonitorClock::now());
    return true;
  }
};

void monitor_worker(nvtop_qmonitor *monitor) {
  while (!monitor->stop_requested()) {
    try {
      MonitorSession session(*monitor);
      if (session.start()) {
        while (!monitor->wait(1)) {
          std::lock_guard<std::mutex> lock(monitor->mutex);
          if (monitor->metrics.stale(nvtop::MonitorClock::now()))
            break;
        }
      }
      monitor->clear();
    } catch (...) {
      // SDK failures never escape into nvtop or terminate the worker thread.
      monitor->clear();
    }
    if (monitor->wait(5))
      break;
  }
}
} // namespace

namespace nvtop {
nvtop_qmonitor *monitor_create_with_api(const char *pci_address, const MonitorApi &api) {
  if (!pci_address)
    return nullptr;
  try {
    std::unique_ptr<nvtop_qmonitor> monitor(new nvtop_qmonitor(api));
    char trailing;
    if (std::sscanf(pci_address, "%x:%x:%x.%x%c", &monitor->domain, &monitor->bus, &monitor->device, &monitor->function,
                    &trailing) != 4 ||
        monitor->domain > 0xffff || monitor->bus > 0xff || monitor->device > 0x1f || monitor->function > 7)
      return nullptr;
    monitor->worker = std::thread(monitor_worker, monitor.get());
    return monitor.release();
  } catch (...) {
    return nullptr;
  }
}
} // namespace nvtop

extern "C" nvtop_qmonitor *nvtop_qmonitor_create(const char *pci_address) {
  const nvtop::MonitorApi api = {
      qaicGetDeviceIds,        qaicGetDeviceInfoV2,           qaicCreateContext,  qaicReleaseContext,
      qaicCreateMonitorClient, qaicReleaseMonitorClient,      qaicMonitorRequest, qaicMonitorReleaseBuffer,
      qaicMonitorAddCallback,  qaicMonitorRemoveEventCallback};
  return nvtop::monitor_create_with_api(pci_address, api);
}

extern "C" unsigned nvtop_qmonitor_abi_version(void) {
  try {
    return nvtop::monitor_sdk_compatible(qaicGetAicVersion) ? NVTOP_QMONITOR_ABI_VERSION : 0;
  } catch (...) {
    return 0;
  }
}

extern "C" void nvtop_qmonitor_read(nvtop_qmonitor *monitor, nvtop_qmonitor_sample *sample) {
  if (!sample)
    return;
  *sample = {};
  if (!monitor)
    return;
  try {
    std::unique_lock<std::mutex> lock(monitor->mutex);
    if (monitor->first_read) {
      monitor->first_read = false;
      // All devices start their workers before the core refreshes them. A
      // deadline measured from creation keeps their startup waits concurrent,
      // and a failed or recovering session cannot stall later refreshes.
      monitor->wake.wait_until(lock, monitor->initial_read_deadline, [monitor] {
        const auto current = monitor->metrics.read(nvtop::MonitorClock::now());
        return monitor->stopping || (current.hvx_valid && current.hmx_valid);
      });
    }
    *sample = monitor->metrics.read(nvtop::MonitorClock::now());
  } catch (...) {
    // Leave the counters invalid if synchronization fails; never unwind into C.
  }
}

extern "C" void nvtop_qmonitor_destroy(nvtop_qmonitor *monitor) {
  if (!monitor)
    return;
  {
    std::lock_guard<std::mutex> lock(monitor->mutex);
    monitor->stopping = true;
  }
  monitor->wake.notify_all();
  monitor->worker.join();
  delete monitor;
}
