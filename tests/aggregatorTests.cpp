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

std::string merged(aggregator_snapshot *first, aggregator_snapshot *second) {
  aggregator_output *output = aggregator_output_new();
  char *text = nullptr;
  size_t length = 0;
  FILE *stream = open_memstream(&text, &length);
  if (!output || !stream)
    return "";
  aggregator_output_add(output, first);
  if (second)
    aggregator_output_add(output, second);
  bool written = aggregator_output_write(output, stream);
  std::fclose(stream);
  std::string result = written ? std::string(text, length) : "";
  std::free(text);
  aggregator_output_delete(output);
  return result;
}

const char server_a[] = "{\"nvtop_snapshot_format_version\": 1, \"host\": \"server-a\", \"devices\": ["
                        "{\"device_name\": \"GPU\", \"pci\": \"0000:01:00.0\", \"gpu_util\": \"40%\","
                        " \"processes\": [{\"pid\": \"7\", \"cmdline\": \"train\", \"gpu_usage\": \"40%\"}]},"
                        " {\"pci\": \"0000:02:00.0\", \"gpu_util\": \"5%\"}]}";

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
  return EXIT_SUCCESS;
}

// The devices of a source that went silent keep what describes them, and
// lose their readings and processes
int test_clear_readings() {
  aggregator_snapshot *snapshot = parse(server_a);
  CHECK(snapshot);
  aggregator_snapshot_clear_readings(snapshot);
  std::string text = merged(snapshot, nullptr);
  CHECK(text.find("\"device_name\": \"GPU\"") != std::string::npos);
  CHECK(text.find("\"pci\": \"0000:01:00.0\"") != std::string::npos);
  CHECK(text.find("\"gpu_util\": null") != std::string::npos);
  CHECK(text.find("40%") == std::string::npos && text.find("train") == std::string::npos);
  aggregator_snapshot_delete(snapshot);
  return EXIT_SUCCESS;
}

// Two hosts with the same GPU at the same address and the same PID: the
// merged snapshot has both devices, in order, with their processes, no host
// and a '{' at the start of its first line only
int test_merge() {
  aggregator_snapshot *first = parse(server_a);
  aggregator_snapshot *second = parse(server_a);
  CHECK(first && second);
  aggregator_snapshot_label_devices(first, "server-a#1");
  aggregator_snapshot_label_devices(second, "server-a#2");
  std::string text = merged(first, second);
  CHECK(text.rfind("{\n \"nvtop_snapshot_format_version\": 1,\n \"host\": null,\n", 0) == 0);
  size_t one = text.find("\"GPU @server-a#1\""), two = text.find("\"GPU @server-a#2\"");
  CHECK(one != std::string::npos && two != std::string::npos && one < two);
  size_t pid = text.find("\"pid\": \"7\"");
  CHECK(pid != std::string::npos && text.find("\"pid\": \"7\"", pid + 1) != std::string::npos);
  CHECK(text.find("\n{") == std::string::npos);
  aggregator_snapshot *read_back = parse(text.c_str());
  CHECK(read_back && aggregator_snapshot_device_count(read_back) == 4 && aggregator_snapshot_host(read_back)[0] == 0);
  aggregator_snapshot_delete(read_back);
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
