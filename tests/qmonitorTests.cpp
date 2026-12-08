/* SPDX-License-Identifier: GPL-3.0-or-later */
#include "qmonitor_internal.h"

#include <atomic>
#include <condition_variable>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <functional>
#include <memory>
#include <mutex>
#include <thread>

#define CHECK(condition)                                                                                               \
  do {                                                                                                                 \
    if (!(condition)) {                                                                                                \
      std::fprintf(stderr, "%s:%d: %s\n", __FILE__, __LINE__, #condition);                                             \
      return false;                                                                                                    \
    }                                                                                                                  \
  } while (0)

using nvtop::MonitorClock;

static uint16_t mock_major, mock_minor;
static QStatus mock_version_status;
static QStatus fake_version(uint16_t *major, uint16_t *minor, const char **patch, const char **variant) {
  *major = mock_major;
  *minor = mock_minor;
  *patch = "test";
  *variant = "test";
  return mock_version_status;
}

static bool sdk_version_tests() {
  CHECK(!nvtop::monitor_sdk_compatible(nullptr));
  mock_major = LRT_LIB_MAJOR_VERSION;
  mock_minor = LRT_LIB_MINOR_VERSION;
  mock_version_status = QS_SUCCESS;
  CHECK(nvtop::monitor_sdk_compatible(fake_version));
  ++mock_major;
  CHECK(!nvtop::monitor_sdk_compatible(fake_version));
  mock_major = LRT_LIB_MAJOR_VERSION;
  ++mock_minor;
  CHECK(!nvtop::monitor_sdk_compatible(fake_version));
  mock_minor = LRT_LIB_MINOR_VERSION;
  mock_version_status = QS_ERROR;
  CHECK(!nvtop::monitor_sdk_compatible(fake_version));
  return true;
}

static qproto::QMonitorServiceEvent frame(int qid, int processor, uint64_t timestamp, uint64_t hvx, uint64_t hmx,
                                          uint32_t cycles = 100) {
  qproto::QMonitorServiceEvent message;
  auto *event = message.add_event();
  event->mutable_hdr()->set_qid(qid);
  event->mutable_hdr()->set_status(qproto::QMonitorServiceEvent::SUCCESS);
  auto *trace = event->mutable_qdss_event()->add_trace();
  trace->set_processor_id(processor);
  trace->set_time_stamp(timestamp);
  auto *sysmon = trace->mutable_sysmon();
  sysmon->set_pcycles_diff(cycles);
  auto *counter = sysmon->add_pmu_data();
  counter->set_event_id(0x100);
  counter->set_event_data(hvx);
  counter = sysmon->add_pmu_data();
  counter->set_event_id(0x200);
  counter->set_event_data(hmx);
  return message;
}

static bool metrics_tests() {
  nvtop::MonitorMetrics metrics;
  const auto now = MonitorClock::now();
  metrics.configure(3, now); // Two enabled NSPs.
  metrics.ingest(frame(7, 0, 1, 200, 100), 7, now);
  CHECK(!metrics.read(now).hvx_valid && !metrics.read(now).hmx_valid);
  metrics.ingest(frame(7, 1, 1, 0, 0), 7, now);
  auto sample = metrics.read(now);
  CHECK(sample.hvx_valid && sample.hmx_valid);
  CHECK(sample.hvx_percent == 50 && sample.hmx_percent == 50);

  // Other cards, the system processor and unavailable NSPs cannot alter it.
  metrics.ingest(frame(8, 0, 2, 0, 0), 7, now);
  metrics.ingest(frame(7, -1, 2, 0, 0), 7, now);
  metrics.ingest(frame(7, 16, 2, 0, 0), 7, now);
  metrics.ingest(frame(7, 2, 2, 0, 0), 7, now);
  auto error = frame(7, 0, 2, 0, 0);
  error.mutable_event(0)->mutable_hdr()->set_status(qproto::QMonitorServiceEvent::E_INVALID_DEVICE_ERROR);
  metrics.ingest(error, 7, now);
  CHECK(metrics.read(now).hmx_percent == 50);
  // Repeated and out-of-order packets are not new samples.
  metrics.ingest(frame(7, 0, 1, 0, 0), 7, now);
  CHECK(metrics.read(now).hmx_percent == 50);
  CHECK(!metrics.read(now + std::chrono::seconds(3)).hmx_valid);
  CHECK(metrics.stale(now + std::chrono::seconds(3)));

  // One quiet NSP makes the session stale even while another keeps reporting.
  metrics.configure(3, now);
  metrics.ingest(frame(7, 0, 10, 0, 0), 7, now + std::chrono::seconds(2));
  CHECK(!metrics.stale(now + std::chrono::seconds(2)));
  CHECK(metrics.stale(now + std::chrono::seconds(3)));

  metrics.configure(1, now);
  metrics.ingest(frame(7, 0, 2, 0, 0), 7, now);
  sample = metrics.read(now);
  CHECK(sample.hvx_valid && sample.hmx_valid && !sample.hvx_percent && !sample.hmx_percent);
  metrics.ingest(frame(7, 0, 3, 0, 0, 0), 7, now);
  CHECK(!metrics.read(now).hvx_valid && !metrics.read(now).hmx_valid);
  metrics.ingest(frame(7, 0, 4, UINT64_MAX, UINT64_MAX), 7, now);
  CHECK(!metrics.read(now).hvx_valid && !metrics.read(now).hmx_valid);
  metrics.ingest(frame(7, 0, 5, 100, 25), 7, now);
  sample = metrics.read(now);
  CHECK(sample.hvx_percent == 50 && sample.hmx_percent == 25);

  // Independently rotated counters expire independently, never become zero.
  auto hmx_only = frame(7, 0, 6, 0, 50);
  hmx_only.mutable_event(0)
      ->mutable_qdss_event()
      ->mutable_trace(0)
      ->mutable_sysmon()
      ->mutable_pmu_data()
      ->DeleteSubrange(0, 1);
  metrics.ingest(hmx_only, 7, now + std::chrono::seconds(2));
  sample = metrics.read(now + std::chrono::seconds(3));
  CHECK(!sample.hvx_valid && sample.hmx_valid && sample.hmx_percent == 50);
  metrics.configure(0, now);
  CHECK(!metrics.read(now).hmx_valid);

  // Physical IDs are authoritative even if display labels use another
  // numbering scheme. Names must not move samples to a different processor.
  metrics.configure(2, now);
  auto named = frame(7, 1, 1, 200, 100);
  named.mutable_event(0)->mutable_qdss_event()->mutable_trace(0)->set_processor_type("NSP_02");
  metrics.ingest(named, 7, now);
  CHECK(metrics.read(now).hmx_valid && metrics.read(now).hmx_percent == 100);
  metrics.configure(1, now);
  metrics.ingest(named, 7, now);
  CHECK(!metrics.read(now).hmx_valid);
  named.mutable_event(0)->mutable_qdss_event()->mutable_trace(0)->set_processor_type("QSM");
  named.mutable_event(0)->mutable_qdss_event()->mutable_trace(0)->set_processor_id(-1);
  metrics.ingest(named, 7, now);
  CHECK(!metrics.read(now).hmx_valid);
  return true;
}

struct MockSdk {
  std::mutex mutex;
  std::condition_variable changed;
  qaicMonitorServiceEventCallback callback = nullptr;
  void *user_data = nullptr;
  bool fail_client = false;
  bool fail_start = false;
  bool wrong_device_response = false;
  bool malformed_response = false;
  bool partial = false;
  bool stall_ids = false;
  bool release_ids = false;
  bool bad_request = false;
  unsigned ids_calls = 0, contexts = 0, clients = 0, starts = 0, stops = 0, all_stops = 0;
  unsigned released_contexts = 0, released_clients = 0, removed_callbacks = 0;
  std::atomic<unsigned> allocations{0}, releases{0};

  bool wait_for(std::function<bool()> ready, unsigned milliseconds = 2000) {
    std::unique_lock<std::mutex> lock(mutex);
    return changed.wait_for(lock, std::chrono::milliseconds(milliseconds), ready);
  }
  void emit_wire(const std::string &wire, QStatus status = QS_SUCCESS) {
    // The mock keeps callback removal synchronized with in-flight callbacks.
    std::lock_guard<std::mutex> lock(mutex);
    if (callback) {
      // The SDK transfers ownership of each event allocation to the callback.
      void *buffer = std::malloc(wire.empty() ? 1 : wire.size());
      if (!buffer)
        std::abort();
      std::memcpy(buffer, wire.data(), wire.size());
      ++allocations;
      callback(buffer, wire.size(), user_data, status);
    }
  }
  void emit(const qproto::QMonitorServiceEvent &event, QStatus status = QS_SUCCESS) {
    emit_wire(event.SerializeAsString(), status);
  }
};
static MockSdk *mock;

static QStatus fake_ids(QAicDeviceType, uint32_t capacity, QID *ids, uint32_t *count) {
  std::unique_lock<std::mutex> lock(mock->mutex);
  ++mock->ids_calls;
  mock->changed.notify_all();
  if (mock->stall_ids)
    mock->changed.wait(lock, [] { return mock->release_ids; });
  if (capacity < 2)
    return QS_ERROR;
  ids[0] = 3;
  ids[1] = 7;
  *count = 2;
  return QS_SUCCESS;
}

static QStatus fake_info(QID qid, QDevInfo *info) {
  *info = {};
  info->pciInfo.bus = qid == 7 ? 0xa1 : 0xa2;
  return QS_SUCCESS;
}

static QStatus fake_context(QAicContext **context, const QAicContextProperties_t *, uint32_t count, const QID *ids,
                            QAicLogCallback, void *, QAicErrorHandler, void *) {
  std::lock_guard<std::mutex> lock(mock->mutex);
  mock->bad_request |= count != 1 || ids[0] != 7;
  ++mock->contexts;
  *context = reinterpret_cast<QAicContext *>(mock);
  return QS_SUCCESS;
}
static QStatus fake_release_context(QAicContext *) {
  std::lock_guard<std::mutex> lock(mock->mutex);
  ++mock->released_contexts;
  mock->changed.notify_all();
  return QS_SUCCESS;
}
static QStatus fake_client(const QAicContext *, QAicMonitorClient **client, const qaicMonitorConfig_t *config) {
  std::lock_guard<std::mutex> lock(mock->mutex);
  mock->bad_request |=
      config->serverType != MONITOR_SHARED || std::strcmp(config->ipAddr, "127.0.0.1") || config->serverPort != 62472;
  ++mock->clients;
  mock->changed.notify_all();
  if (mock->fail_client)
    return QS_ERROR;
  *client = reinterpret_cast<QAicMonitorClient *>(mock);
  return QS_SUCCESS;
}
static QStatus fake_release_client(const QAicMonitorClient *) {
  std::lock_guard<std::mutex> lock(mock->mutex);
  ++mock->released_clients;
  mock->changed.notify_all();
  return QS_SUCCESS;
}
static QStatus fake_add_callback(const QAicMonitorClient *, qaicMonitorServiceEventCallback callback,
                                 qaicMonitorCbEventTypes_t type, void *data) {
  std::lock_guard<std::mutex> lock(mock->mutex);
  mock->bad_request |= type != EVENT_CB_ALL;
  mock->callback = callback;
  mock->user_data = data;
  return QS_SUCCESS;
}
static QStatus fake_remove_callback(const QAicMonitorClient *, qaicMonitorServiceEventCallback callback,
                                    qaicMonitorCbEventTypes_t type) {
  std::lock_guard<std::mutex> lock(mock->mutex);
  mock->bad_request |= type != EVENT_CB_ALL || mock->callback != callback;
  mock->callback = nullptr;
  ++mock->removed_callbacks;
  mock->changed.notify_all();
  return QS_SUCCESS;
}
static void fake_release_buffer(void *buffer) {
  ++mock->releases;
  std::free(buffer);
}
static QStatus fake_request(const QAicMonitorClient *, void *data, size_t size, void **buffer, size_t *length) {
  qproto::QMonitorServiceRequest request;
  if (!request.ParseFromArray(data, static_cast<int>(size)))
    return QS_ERROR;
  std::lock_guard<std::mutex> lock(mock->mutex);
  qproto::QMonitorServiceResponse response;
  for (const auto &entry : request.request()) {
    mock->bad_request |= entry.qid() != 7 || !entry.has_sysmon();
    const auto &sysmon = entry.sysmon();
    if (sysmon.user_mode_enable()) {
      ++mock->starts;
      mock->changed.notify_all();
      mock->bad_request |= request.request_size() != 1 || sysmon.neural_processor_id() != -1 ||
                           sysmon.pmu_profile() != qproto::SysmonRequest::PMU_PROFILE_NEURAL_PROCESSOR_UTILIZATION ||
                           sysmon.sampling_period_ms() != 100 || sysmon.total_samples() != 0;
      if (mock->fail_start) {
        *length = 1;
        *buffer = std::malloc(1);
        ++mock->allocations;
        return QS_ERROR; // Even error responses must be released.
      }
      auto *result = response.add_response();
      result->set_qid(mock->wrong_device_response ? 8 : 7);
      for (int i = 0; i < 2; ++i) {
        auto *processor = result->mutable_sysmon()->add_neural_processor_response();
        processor->set_neural_processor_id(i);
        processor->set_status_code(mock->partial && i == 1 ? static_cast<qproto::CmdResponseStatusType>(1)
                                                           : qproto::SUCCESS);
      }
    } else if (sysmon.neural_processor_id() == -1) {
      // Sent when the start reached the server without a usable response.
      ++mock->all_stops;
      mock->bad_request |= request.request_size() != 1;
    } else {
      ++mock->stops;
      mock->bad_request |= sysmon.neural_processor_id() < 0 || sysmon.neural_processor_id() > (mock->partial ? 0 : 1);
    }
  }
  const auto wire = mock->malformed_response ? std::string(1, '\xff') : response.SerializeAsString();
  *length = wire.size();
  *buffer = std::malloc(wire.size() ? wire.size() : 1);
  std::memcpy(*buffer, wire.data(), wire.size());
  ++mock->allocations;
  return QS_SUCCESS;
}

static const nvtop::MonitorApi mock_api = {fake_ids,          fake_info,           fake_context, fake_release_context,
                                           fake_client,       fake_release_client, fake_request, fake_release_buffer,
                                           fake_add_callback, fake_remove_callback};
using MonitorPtr = std::unique_ptr<nvtop_qmonitor, decltype(&nvtop_qmonitor_destroy)>;

static bool feed_samples(nvtop_qmonitor *monitor, MockSdk &sdk, bool partial = false) {
  std::atomic<bool> done{false};
  std::thread producer([&] {
    for (unsigned i = 1; i <= 200 && !done; ++i) {
      sdk.emit(frame(7, 0, i, 200, 100));
      if (!partial)
        sdk.emit(frame(7, 1, i, 0, 0));
      std::this_thread::sleep_for(std::chrono::milliseconds(5));
    }
  });
  bool valid = false;
  for (unsigned i = 1; i <= 200; ++i) {
    nvtop_qmonitor_sample sample{};
    nvtop_qmonitor_read(monitor, &sample);
    if (sample.hvx_valid && sample.hmx_valid) {
      valid = sample.hvx_percent == (partial ? 100u : 50u) && sample.hmx_percent == sample.hvx_percent;
      break;
    }
    std::this_thread::sleep_for(std::chrono::milliseconds(5));
  }
  done = true;
  producer.join();
  return valid;
}

static bool worker_tests() {
  MockSdk sdk;
  mock = &sdk;
  CHECK(!nvtop::monitor_create_with_api(nullptr, mock_api));
  CHECK(!nvtop::monitor_create_with_api("0000:a1:00.0junk", mock_api));
  CHECK(!nvtop::monitor_create_with_api("0000:a1:00.8", mock_api));
  MonitorPtr monitor(nvtop::monitor_create_with_api("0000:a1:00.0", mock_api), nvtop_qmonitor_destroy);
  CHECK(monitor);
  CHECK(sdk.wait_for([&] { return sdk.starts == 1; }));
  CHECK(feed_samples(monitor.get(), sdk));
  monitor.reset();
  CHECK(sdk.contexts == 1 && sdk.released_contexts == 1);
  CHECK(sdk.clients == 1 && sdk.released_clients == 1 && sdk.removed_callbacks == 1);
  CHECK(sdk.stops == 2 && !sdk.bad_request && sdk.allocations == sdk.releases);
  return true;
}

static bool failure_tests() {
  for (unsigned mode = 0; mode < 5; ++mode) {
    MockSdk sdk;
    mock = &sdk;
    sdk.fail_client = mode == 0;
    sdk.fail_start = mode == 1;
    sdk.wrong_device_response = mode == 2;
    sdk.partial = mode == 3;
    sdk.malformed_response = mode == 4;
    MonitorPtr monitor(nvtop::monitor_create_with_api("0000:a1:00.0", mock_api), nvtop_qmonitor_destroy);
    CHECK(monitor);
    if (mode == 3) {
      CHECK(sdk.wait_for([&] { return sdk.starts == 1; }));
      CHECK(feed_samples(monitor.get(), sdk, true));
    } else {
      CHECK(sdk.wait_for([&] { return sdk.released_contexts == 1; }));
      nvtop_qmonitor_sample sample{};
      nvtop_qmonitor_read(monitor.get(), &sample);
      CHECK(!sample.hvx_valid && !sample.hmx_valid);
    }
    monitor.reset();
    CHECK(!sdk.bad_request && sdk.allocations == sdk.releases);
    CHECK(sdk.stops == (mode == 3 ? 1u : 0u));
    // Without acknowledged NSPs, every start that was sent is still stopped.
    CHECK(sdk.all_stops == (mode == 0 || mode == 3 ? 0u : 1u));
  }

  // A slow SDK call is confined to the worker. Only the first read waits for
  // a sample; shutdown still waits for the SDK call to return.
  MockSdk sdk;
  mock = &sdk;
  sdk.stall_ids = true;
  MonitorPtr monitor(nvtop::monitor_create_with_api("0000:a1:00.0", mock_api), nvtop_qmonitor_destroy);
  CHECK(sdk.wait_for([&] { return sdk.ids_calls == 1; }));
  const auto before = MonitorClock::now();
  nvtop_qmonitor_sample sample{};
  nvtop_qmonitor_read(monitor.get(), &sample);
  const auto duration = MonitorClock::now() - before;
  const auto second_read = MonitorClock::now();
  nvtop_qmonitor_read(monitor.get(), &sample);
  const auto second_duration = MonitorClock::now() - second_read;
  {
    std::lock_guard<std::mutex> lock(sdk.mutex);
    sdk.release_ids = true;
    sdk.changed.notify_all();
  }
  monitor.reset();
  CHECK(!sample.hmx_valid && duration >= std::chrono::seconds(2) && duration < std::chrono::seconds(4));
  CHECK(second_duration < std::chrono::milliseconds(100));
  CHECK(!sdk.bad_request && sdk.allocations == sdk.releases);
  return true;
}

static bool initial_read_tests() {
  nvtop_qmonitor_sample sample{1, 1, true, true};
  const auto missing_read = MonitorClock::now();
  nvtop_qmonitor_read(nullptr, &sample);
  CHECK(!sample.hvx_valid && !sample.hmx_valid);
  CHECK(MonitorClock::now() - missing_read < std::chrono::milliseconds(100));

  MockSdk sdk;
  mock = &sdk;
  MonitorPtr monitor(nvtop::monitor_create_with_api("0000:a1:00.0", mock_api), nvtop_qmonitor_destroy);
  CHECK(sdk.wait_for([&] { return sdk.starts == 1; }));
  std::atomic<bool> returned{false}, returned_early{false};
  std::thread producer([&] {
    // Starting the worker is asynchronous. Deliver HVX alone first, then HMX
    // later; a partial reading must not finish the initial wait.
    std::this_thread::sleep_for(std::chrono::milliseconds(100));
    for (int id = 0; id < 2; ++id) {
      auto event = frame(7, id, 1, 200, 0);
      event.mutable_event(0)
          ->mutable_qdss_event()
          ->mutable_trace(0)
          ->mutable_sysmon()
          ->mutable_pmu_data()
          ->RemoveLast();
      sdk.emit(event);
    }
    std::this_thread::sleep_for(std::chrono::milliseconds(150));
    returned_early = returned.load();
    sdk.emit(frame(7, 0, 2, 200, 100));
    sdk.emit(frame(7, 1, 2, 0, 0));
  });
  const auto before = MonitorClock::now();
  nvtop_qmonitor_read(monitor.get(), &sample);
  const auto duration = MonitorClock::now() - before;
  returned = true;
  producer.join();
  CHECK(!returned_early && duration >= std::chrono::milliseconds(200) && duration < std::chrono::seconds(2));
  CHECK(sample.hvx_valid && sample.hmx_valid && sample.hvx_percent == 50 && sample.hmx_percent == 50);

  // Fresh idle counters release the wait too; zero is a valid measurement.
  monitor.reset();
  sdk.partial = true;
  MonitorPtr idle(nvtop::monitor_create_with_api("0000:a1:00.0", mock_api), nvtop_qmonitor_destroy);
  CHECK(sdk.wait_for([&] { return sdk.starts == 2; }));
  std::thread idle_producer([&] {
    std::this_thread::sleep_for(std::chrono::milliseconds(100));
    sdk.emit(frame(7, 0, 1, 0, 0));
  });
  nvtop_qmonitor_read(idle.get(), &sample);
  idle_producer.join();
  CHECK(sample.hvx_valid && sample.hmx_valid && sample.hvx_percent == 0 && sample.hmx_percent == 0);
  idle.reset();

  // Workers start together before their first refresh. Exhausting one card's
  // deadline must also exhaust the other's, rather than waiting 3 s per card.
  MonitorPtr first(nvtop::monitor_create_with_api("0000:a1:00.0", mock_api), nvtop_qmonitor_destroy);
  CHECK(sdk.wait_for([&] { return sdk.starts == 3; }));
  sdk.fail_client = true;
  MonitorPtr second(nvtop::monitor_create_with_api("0000:a1:00.0", mock_api), nvtop_qmonitor_destroy);
  std::thread partial_producer([&] {
    std::this_thread::sleep_for(std::chrono::milliseconds(100));
    auto event = frame(7, 0, 1, 200, 0);
    event.mutable_event(0)->mutable_qdss_event()->mutable_trace(0)->mutable_sysmon()->mutable_pmu_data()->RemoveLast();
    sdk.emit(event);
  });
  const auto two_reads = MonitorClock::now();
  nvtop_qmonitor_read(first.get(), &sample);
  partial_producer.join();
  CHECK(sample.hvx_valid && sample.hvx_percent == 100 && !sample.hmx_valid);
  const auto last_read = MonitorClock::now();
  nvtop_qmonitor_read(second.get(), &sample);
  CHECK(!sample.hvx_valid && !sample.hmx_valid);
  CHECK(MonitorClock::now() - last_read < std::chrono::milliseconds(100));
  CHECK(MonitorClock::now() - two_reads < std::chrono::seconds(4));
  sdk.emit(frame(7, 0, 2, 0, 0));
  const auto recovered_read = MonitorClock::now();
  nvtop_qmonitor_read(first.get(), &sample);
  CHECK(sample.hvx_valid && sample.hmx_valid && sample.hvx_percent == 0 && sample.hmx_percent == 0);
  CHECK(MonitorClock::now() - recovered_read < std::chrono::milliseconds(100));
  second.reset();
  first.reset();
  CHECK(!sdk.bad_request && sdk.allocations == sdk.releases);
  return true;
}

static bool reconnect_tests() {
  MockSdk sdk;
  mock = &sdk;
  MonitorPtr monitor(nvtop::monitor_create_with_api("0000:a1:00.0", mock_api), nvtop_qmonitor_destroy);
  CHECK(sdk.wait_for([&] { return sdk.starts == 1; }));
  CHECK(feed_samples(monitor.get(), sdk));
  sdk.emit(frame(7, 0, 1000, 200, 100), QS_ERROR);
  nvtop_qmonitor_sample sample{};
  nvtop_qmonitor_read(monitor.get(), &sample);
  CHECK(sample.hvx_valid && sample.hmx_valid);
  // A sustained absence of valid samples expires and reconnects naturally.
  CHECK(sdk.wait_for([&] { return sdk.released_contexts == 1; }, 5000));
  nvtop_qmonitor_read(monitor.get(), &sample);
  CHECK(!sample.hvx_valid && !sample.hmx_valid);
  CHECK(sdk.wait_for([&] { return sdk.starts == 2; }, 7000));
  CHECK(feed_samples(monitor.get(), sdk));
  monitor.reset();
  CHECK(sdk.removed_callbacks == 2 && sdk.released_clients == 2 && sdk.released_contexts == 2);
  CHECK(sdk.stops == 4 && !sdk.bad_request && sdk.allocations == sdk.releases);
  return true;
}

static bool callback_buffer_tests() {
  for (unsigned mode = 0; mode < 3; ++mode) {
    MockSdk sdk;
    mock = &sdk;
    MonitorPtr monitor(nvtop::monitor_create_with_api("0000:a1:00.0", mock_api), nvtop_qmonitor_destroy);
    CHECK(sdk.wait_for([&] { return sdk.starts == 1; }));
    CHECK(feed_samples(monitor.get(), sdk));
    if (mode == 0)
      sdk.emit(frame(7, 0, 1000, 200, 100), QS_ERROR);
    else if (mode == 1)
      sdk.emit_wire(std::string(1, '\xff'));
    else
      sdk.emit_wire(std::string(4 * 1024 * 1024 + 1, '\0'));
    nvtop_qmonitor_sample sample{};
    nvtop_qmonitor_read(monitor.get(), &sample);
    CHECK(sample.hvx_valid && sample.hmx_valid && sample.hvx_percent == 50 && sample.hmx_percent == 50);
    sdk.emit(frame(7, 0, 1001, 0, 0));
    sdk.emit(frame(7, 1, 1001, 0, 0));
    nvtop_qmonitor_read(monitor.get(), &sample);
    CHECK(sample.hvx_valid && sample.hmx_valid && sample.hvx_percent == 0 && sample.hmx_percent == 0);
    monitor.reset();
    CHECK(sdk.starts == 1 && sdk.stops == 2 && sdk.removed_callbacks == 1);
    CHECK(!sdk.bad_request && sdk.allocations == sdk.releases);
  }
  return true;
}

int main(int argc, char **argv) {
  if (argc != 2)
    return EXIT_FAILURE;
  const bool ok = !std::strcmp(argv[1], "metrics")            ? metrics_tests()
                  : !std::strcmp(argv[1], "worker")           ? worker_tests()
                  : !std::strcmp(argv[1], "failure")          ? failure_tests()
                  : !std::strcmp(argv[1], "reconnect")        ? reconnect_tests()
                  : !std::strcmp(argv[1], "sdk_version")      ? sdk_version_tests()
                  : !std::strcmp(argv[1], "callback_buffers") ? callback_buffer_tests()
                  : !std::strcmp(argv[1], "initial_read")     ? initial_read_tests()
                                                              : false;
  return ok ? EXIT_SUCCESS : EXIT_FAILURE;
}
