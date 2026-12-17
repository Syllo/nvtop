/* SPDX-License-Identifier: GPL-3.0-or-later */
// The parts of nvtop-aggregate that need no source: the triple buffer
// between the threads, and the core naming, clearing and merging snapshots

#include "nvtop/aggregator_core.h"
#include "nvtop/triple_buffer.hpp"

#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <string>
#include <thread>

#define CHECK(condition)                                                                                               \
  do {                                                                                                                 \
    if (!(condition)) {                                                                                                \
      std::fprintf(stderr, "%s:%d: %s\n", __FILE__, __LINE__, #condition);                                             \
      return EXIT_FAILURE;                                                                                             \
    }                                                                                                                  \
  } while (0)

namespace {

// The update the reader takes is the newest, also when the writer published
// twice and put back the buffer the reader handed over
int test_triple_buffer() {
  triple_buffer<int> buffer;
  CHECK(!buffer.take());
  buffer.write_buffer() = 1;
  buffer.publish();
  CHECK(buffer.take() && buffer.read_buffer() == 1);
  CHECK(!buffer.take());
  // Two updates in a row: the second one fills the buffer the reader handed
  // back with its first take
  buffer.write_buffer() = 2;
  buffer.publish();
  buffer.write_buffer() = 3;
  buffer.publish();
  CHECK(buffer.take() && buffer.read_buffer() == 3);
  CHECK(!buffer.take() && buffer.read_buffer() == 3);
  return EXIT_SUCCESS;
}

// A writer and a reader at once: the reader only sees increasing values, and
// ends with the last one
int test_triple_buffer_threads() {
  constexpr int last = 200000;
  triple_buffer<int> buffer;
  std::thread writer([&buffer] {
    for (int i = 1; i <= last; ++i) {
      buffer.write_buffer() = i;
      buffer.publish();
    }
  });
  int seen = 0;
  bool increasing = true;
  while (seen != last) {
    if (buffer.take()) {
      increasing &= buffer.read_buffer() > seen;
      seen = buffer.read_buffer();
    }
  }
  writer.join();
  CHECK(increasing && !buffer.take());
  return EXIT_SUCCESS;
}

aggregator_snapshot *parse(const char *document) {
  aggregator_snapshot *snapshot = aggregator_snapshot_new();
  const char *error = nullptr;
  if (snapshot && aggregator_snapshot_parse(snapshot, document, std::strlen(document), &error))
    return snapshot;
  aggregator_snapshot_delete(snapshot);
  return nullptr;
}

// The merged snapshot as written, empty when it was not, and how
std::string merged(aggregator_snapshot *first, aggregator_snapshot *second, aggregator_write *how = nullptr) {
  aggregator_output *output = aggregator_output_new();
  char *text = nullptr;
  size_t length = 0;
  FILE *stream = open_memstream(&text, &length);
  if (!output || !stream)
    return "";
  aggregator_output_add(output, first);
  if (second)
    aggregator_output_add(output, second);
  aggregator_write written = aggregator_output_write(output, 1500, stream);
  if (how)
    *how = written;
  std::fclose(stream);
  std::string result = written == aggregator_write_done || written == aggregator_write_without_processes
                           ? std::string(text, length)
                           : "";
  std::free(text);
  aggregator_output_delete(output);
  return result;
}

const char server_a[] = "{\"nvtop_snapshot_format_version\": 1, \"host\": \"server-a\", \"devices\": ["
                        "{\"device_name\": \"GPU\", \"pci\": \"0000:01:00.0\", \"gpu_util\": 40,"
                        " \"processes\": [{\"pid\": 7, \"cmdline\": \"train\", \"gpu_usage\": 40}]},"
                        " {\"pci\": \"0000:02:00.0\", \"gpu_util\": 5}]}";

// The label follows the name, which is shortened rather than the label, and
// a device without a name is named with the label alone
int test_label() {
  aggregator_snapshot *snapshot = parse(server_a);
  CHECK(snapshot && aggregator_snapshot_format_version(snapshot) == aggregator_format_version());
  CHECK(std::strcmp(aggregator_snapshot_host(snapshot), "server-a") == 0);
  CHECK(aggregator_snapshot_device_count(snapshot) == 2);
  aggregator_snapshot_label_devices(snapshot, "server-a");
  std::string text = merged(snapshot, nullptr);
  CHECK(text.find("\"device_name\": \"GPU @server-a\"") != std::string::npos);
  CHECK(text.find("\"device_name\": \"@server-a\"") != std::string::npos);
  aggregator_snapshot_delete(snapshot);

  // A null host, which nvtop does not write, is read as no host
  std::string long_name(200, 'N');
  std::string document =
      "{\"nvtop_snapshot_format_version\": 1, \"host\": null, \"devices\": [{\"device_name\": \"" + long_name + "\"}]}";
  snapshot = parse(document.c_str());
  CHECK(snapshot && aggregator_snapshot_host(snapshot)[0] == '\0');
  aggregator_snapshot_label_devices(snapshot, "aggregator 2");
  text = merged(snapshot, nullptr);
  size_t name = text.find("\"device_name\": \"");
  CHECK(name != std::string::npos);
  size_t end = text.find('"', name + 16);
  std::string written = text.substr(name + 16, end - name - 16);
  // Fits the 127 characters of a name, label included
  CHECK(written.size() == 127 && written.substr(written.size() - 16) == "NN @aggregator 2");
  aggregator_snapshot_delete(snapshot);

  // A name is shortened between two UTF-8 characters, here of two bytes each
  std::string accented;
  for (unsigned i = 0; i < 100; ++i)
    accented += "\xc3\xa9";
  document = "{\"nvtop_snapshot_format_version\": 1, \"devices\": [{\"device_name\": \"" + accented + "\"}]}";
  snapshot = parse(document.c_str());
  CHECK(snapshot);
  aggregator_snapshot_label_devices(snapshot, "aggregator 2");
  text = merged(snapshot, nullptr);
  CHECK(text.find("\\ufffd") == std::string::npos);
  name = text.find("\"device_name\": \"");
  end = text.find(" @aggregator 2\"", name);
  CHECK(name != std::string::npos && end != std::string::npos && (end - name - 16) % 2 == 0);
  aggregator_snapshot_delete(snapshot);
  CHECK(aggregator_utf8_cut("a\xc3\xa9", 2) == 1 && aggregator_utf8_cut("a\xc3\xa9", 1) == 1);
  CHECK(aggregator_utf8_cut("a\xe2\x82\xac", 3) == 1 && aggregator_utf8_cut("ab", 1) == 1);
  return EXIT_SUCCESS;
}

// The devices of a source that went silent keep what describes them, and
// lose their readings, processes and sleep state
int test_clear_readings() {
  aggregator_snapshot *snapshot = parse(server_a);
  CHECK(snapshot);
  aggregator_snapshot_clear_readings(snapshot);
  std::string text = merged(snapshot, nullptr);
  CHECK(text.find("\"device_name\": \"GPU\"") != std::string::npos);
  CHECK(text.find("\"pci\": \"0000:01:00.0\"") != std::string::npos);
  CHECK(text.find("\"gpu_util\"") == std::string::npos && text.find("train") == std::string::npos);
  aggregator_snapshot_delete(snapshot);
  // Nor is it told asleep
  snapshot =
      parse("{\"nvtop_snapshot_format_version\": 1, \"devices\": [{\"device_name\": \"GPU\", \"suspended\": true}]}");
  CHECK(snapshot);
  CHECK(merged(snapshot, nullptr).find("\"suspended\": true") != std::string::npos);
  aggregator_snapshot_clear_readings(snapshot);
  text = merged(snapshot, nullptr);
  CHECK(text.find("\"suspended\": false") != std::string::npos &&
        text.find("\"suspending\": false") != std::string::npos);
  aggregator_snapshot_delete(snapshot);
  // The SR-IOV functions stay, without their readings, memory total included
  snapshot = parse("{\"nvtop_snapshot_format_version\": 1, \"devices\": [{\"device_name\": \"GPU\", "
                   "\"sriov_functions\": [{\"function\": 0, \"kind\": \"pf\", \"gpu_util\": 10}, "
                   "{\"function\": 1, \"kind\": \"vf\", \"pci\": \"0000:01:00.1\", \"gpu_util\": 20, "
                   "\"mem_total\": 1024, \"mem_used\": 512}]}]}");
  CHECK(snapshot);
  text = merged(snapshot, nullptr);
  CHECK(text.find("\"mem_total\": 1024") != std::string::npos);
  aggregator_snapshot_clear_readings(snapshot);
  text = merged(snapshot, nullptr);
  CHECK(text.find("\"pci\": \"0000:01:00.1\"") != std::string::npos);
  CHECK(text.find("\"gpu_util\"") == std::string::npos && text.find("\"mem_total\"") == std::string::npos &&
        text.find("\"mem_used\"") == std::string::npos);
  aggregator_snapshot_delete(snapshot);
  return EXIT_SUCCESS;
}

// Two hosts with the same GPU at the same address and the same PID: the
// merged snapshot has both devices, in order, with their processes, no host
// and the times of the aggregator, written like nvtop -l between two RS
int test_merge() {
  aggregator_snapshot *first = parse(server_a);
  aggregator_snapshot *second = parse(server_a);
  CHECK(first && second);
  aggregator_snapshot_label_devices(first, "server-a#1");
  aggregator_snapshot_label_devices(second, "server-a#2");
  std::string text = merged(first, second);
  // Timed by the aggregator
  unsigned long long time, unix_time;
  int header = 0;
  CHECK(std::sscanf(text.c_str(),
                    "\x1e{\n \"nvtop_snapshot_format_version\": 1,\n \"time\": %llu,\n \"unix_time\": %llu,%n", &time,
                    &unix_time, &header) == 2 &&
        header > 0);
  static const char interval[] = "\n \"update_interval\": 1500,\n \"devices\": [\n";
  CHECK(text.compare(static_cast<size_t>(header), sizeof(interval) - 1, interval) == 0);
  CHECK(text.size() > 3 && text.compare(text.size() - 3, 3, "}\n\x1e") == 0);
  CHECK(text.find('\x1e', 1) == text.size() - 1);
  size_t one = text.find("\"GPU @server-a#1\""), two = text.find("\"GPU @server-a#2\"");
  CHECK(one != std::string::npos && two != std::string::npos && one < two);
  size_t pid = text.find("\"pid\": 7,");
  CHECK(pid != std::string::npos && text.find("\"pid\": 7,", pid + 1) != std::string::npos);
  aggregator_snapshot *read_back = parse(text.substr(1, text.size() - 2).c_str());
  CHECK(read_back && aggregator_snapshot_device_count(read_back) == 4 && aggregator_snapshot_host(read_back)[0] == 0);
  aggregator_snapshot_delete(read_back);
  aggregator_snapshot_delete(first);
  aggregator_snapshot_delete(second);
  return EXIT_SUCCESS;
}

// Two sources each under the limit, but longer than it together: the merged
// snapshot leaves the processes out, so that nvtop does not skip it
int test_merge_too_long() {
  const size_t half = aggregator_max_update_length() / 2 + 1024;
  const std::string cmdline(2000, 'x');
  std::string document = "{\"nvtop_snapshot_format_version\": 1, \"devices\": [{\"device_name\": \"GPU\", "
                         "\"gpu_util\": 40, \"processes\": [";
  for (unsigned pid = 1; document.size() < half; ++pid)
    document +=
        (pid > 1 ? ", " : "") + std::string("{\"pid\": ") + std::to_string(pid) + ", \"cmdline\": \"" + cmdline + "\"}";
  document += "]}]}";
  aggregator_snapshot *first = parse(document.c_str());
  aggregator_snapshot *second = parse(document.c_str());
  CHECK(first && second);
  aggregator_write how = aggregator_write_failed;
  std::string text = merged(first, second, &how);
  CHECK(how == aggregator_write_without_processes);
  CHECK(text.find("\"processes\"") == std::string::npos && text.find("\"gpu_util\": 40") != std::string::npos);
  // Each alone fits
  text = merged(first, nullptr, &how);
  CHECK(how == aggregator_write_done && text.find(cmdline) != std::string::npos);
  aggregator_snapshot_delete(first);
  aggregator_snapshot_delete(second);
  return EXIT_SUCCESS;
}

const struct {
  const char *name;
  int (*run)();
} tests[] = {
    {"triple_buffer", test_triple_buffer},
    {"triple_buffer_threads", test_triple_buffer_threads},
    {"label", test_label},
    {"clear_readings", test_clear_readings},
    {"merge", test_merge},
    {"merge_too_long", test_merge_too_long},
};

} // namespace

int main(int argc, char **argv) {
  if (argc != 2) {
    std::fprintf(stderr, "Usage: %s TEST\n", argv[0]);
    return EXIT_FAILURE;
  }
  for (const auto &test : tests)
    if (std::strcmp(argv[1], test.name) == 0)
      return test.run();
  std::fprintf(stderr, "Unknown test %s\n", argv[1]);
  return EXIT_FAILURE;
}
