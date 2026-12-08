/* SPDX-License-Identifier: GPL-3.0-or-later */
#ifndef NVTOP_QMONITOR_INTERNAL_H
#define NVTOP_QMONITOR_INTERNAL_H

#include "nvtop/qmonitor.h"
#include <QAicApi.h>
#include <QAicMonitor.pb.h>
#include <array>
#include <chrono>
#include <cstdint>

namespace nvtop {
/* Only publicly obtainable Qualcomm files are used here. Reference for the
 * monitor API: QAicApi.h, QAicMonitor.proto and its generated header, libQAic
 * and QAicMonitorSysmonExample.cpp under /opt/qti-aic in the QMonitor
 * container image, pulled without credentials:
 *   ghcr.io/qualcomm/cloud_ai_mgmt_qmonitor:1.23.2.0
 *   @sha256:4191a44899610f61c2665fe1358fa6f5284785991df35b09bf2fe66b33b52da0
 *   https://github.com/qualcomm/cloud-ai-containers/pkgs/container/cloud_ai_mgmt_qmonitor
 * The QMonitor service and its Sysmon/PMU telemetry are described in
 * https://github.com/qualcomm/cloud-ai-sdk.
 *
 * Sysmon sampling follows QAicMonitorSysmonExample.cpp: 100 ms samples,
 * ten samples per set and an eight-sample sliding window. Average each PMU
 * counter over the physical NSPs acknowledging the start request, including
 * idle processors; require a fresh value from every NSP. HVX and HMX can
 * overlap; retain both readings for the backend's utilization display.
 *
 * SDK calls run in a worker. Shutdown unregisters callbacks, stops only
 * acknowledged NSPs, releases the client/context and joins pending SDK calls.
 * The first read primes the sampler with a bounded wait, so snapshots use
 * the core's ordinary refresh/sleep/refresh sequence. Later reads never wait.
 * The SDK exposes no RPC timeout or cancellation; teardown may wait longer. */
using MonitorClock = std::chrono::steady_clock;
constexpr unsigned monitor_processor_count = 16;
constexpr unsigned monitor_stale_seconds = 3;

/* The SDK callback and the refresh thread access this under the same mutex.
 * Keep separate timestamps: an absent counter is not a zero measurement. */
class MonitorMetrics {
  struct Processor {
    double hvx = 0, hmx = 0;
    bool hvx_valid = false, hmx_valid = false;
    MonitorClock::time_point hvx_time{}, hmx_time{};
    // Last counter of either kind; a session goes stale when any NSP is quiet.
    MonitorClock::time_point last_event{};
    uint64_t last_timestamp = 0;
  };
  std::array<Processor, monitor_processor_count> processors_{};
  uint16_t mask_ = 0;

public:
  void configure(uint16_t mask, MonitorClock::time_point now);
  void ingest(const qproto::QMonitorServiceEvent &event, int qid, MonitorClock::time_point now);
  nvtop_qmonitor_sample read(MonitorClock::time_point now) const;
  bool stale(MonitorClock::time_point now) const;
};

/* Explicit injection lets tests exercise the real worker and protobuf
 * messages without connecting to hardware or a running QMonitor service. */
struct MonitorApi {
  qaicGetDeviceIds_t device_ids;
  qaicGetDeviceInfoV2_t device_info;
  qaicCreateContext_t create_context;
  qaicReleaseContext_t release_context;
  qaicCreateMonitorClient_t create_client;
  qaicReleaseMonitorClient_t release_client;
  qaicMonitorRequest_t request;
  qaicMonitorReleaseBuffer_t release_buffer;
  qaicMonitorAddCallback_t add_callback;
  qaicMonitorRemoveEventCallback_t remove_callback;
};

nvtop_qmonitor *monitor_create_with_api(const char *pci_address, const MonitorApi &api);
bool monitor_sdk_compatible(qaicGetAicVersion_t version_query);
} // namespace nvtop
#endif
