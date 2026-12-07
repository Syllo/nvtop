/* SPDX-License-Identifier: GPL-3.0-or-later */
#include "qmonitor_loader.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#define CHECK(condition)                                                                                               \
  do {                                                                                                                 \
    if (!(condition)) {                                                                                                \
      fprintf(stderr, "%s:%d: %s\n", __FILE__, __LINE__, #condition);                                                  \
      return false;                                                                                                    \
    }                                                                                                                  \
  } while (0)

static char log_path[] = "/tmp/nvtop-qmonitor-loader-XXXXXX";

static bool check_log(const char *expected) {
  char events[64] = {0};
  FILE *log = fopen(log_path, "r");
  CHECK(log);
  size_t size = fread(events, 1, sizeof(events) - 1, log);
  fclose(log);
  CHECK(size == strlen(expected));
  CHECK(!strcmp(events, expected));
  return true;
}

static bool absent_tests(void) {
  CHECK(!nvtop_qmonitor_create_from_module("0000:a1:00.0", "/nvtop-no-such-module/libnvtop_qmonitor.so"));
  CHECK(!nvtop_qmonitor_create_from_module(NULL, QMONITOR_STUB_PATH));
  CHECK(!nvtop_qmonitor_create_from_module("0000:a1:00.0", NULL));
  struct nvtop_qmonitor_sample sample = {99, 99, true, true};
  nvtop_qmonitor_read(NULL, &sample);
  CHECK(!sample.hvx_valid && !sample.hmx_valid && !sample.hvx_percent && !sample.hmx_percent);
  nvtop_qmonitor_read(NULL, NULL);
  nvtop_qmonitor_destroy(NULL);
  CHECK(check_log(""));
  return true;
}

static bool rejected_tests(const char *path, const char *expected) {
  CHECK(!nvtop_qmonitor_create_from_module("0000:a1:00.0", path));
  CHECK(check_log(expected));
  return true;
}

static bool create_failure_tests(void) {
  CHECK(!nvtop_qmonitor_create_from_module("create-fails", QMONITOR_STUB_PATH));
  CHECK(check_log("LC")); // The SDK may have run; keep it resident.
  return true;
}

static bool read_tests(bool search_filename) {
  struct nvtop_qmonitor *monitor = search_filename
                                       ? nvtop_qmonitor_create("0000:a1:00.0")
                                       : nvtop_qmonitor_create_from_module("0000:a1:00.0", QMONITOR_STUB_PATH);
  CHECK(monitor);
  CHECK(check_log("LC"));
  struct nvtop_qmonitor_sample sample = {0};
  nvtop_qmonitor_read(monitor, NULL);
  nvtop_qmonitor_read(monitor, &sample);
  CHECK(sample.hvx_valid && sample.hmx_valid && sample.hvx_percent == 41 && sample.hmx_percent == 73);
  CHECK(check_log("LCR"));
  nvtop_qmonitor_destroy(monitor);
  CHECK(check_log("LCRD")); // The module stays resident after its last monitor.
  return true;
}

static bool lifetime_tests(void) {
  struct nvtop_qmonitor *first = nvtop_qmonitor_create_from_module("0000:a1:00.0", QMONITOR_STUB_PATH);
  struct nvtop_qmonitor *second = nvtop_qmonitor_create_from_module("0000:a2:00.0", QMONITOR_STUB_PATH);
  CHECK(first && second);
  CHECK(check_log("LCC"));
  nvtop_qmonitor_destroy(first);
  CHECK(check_log("LCCD")); // The second device retains its own reference.
  struct nvtop_qmonitor_sample sample = {0};
  nvtop_qmonitor_read(second, &sample);
  CHECK(sample.hvx_valid && sample.hvx_percent == 41);
  nvtop_qmonitor_destroy(second);
  CHECK(check_log("LCCDRD"));
  return true;
}

static bool reload_tests(void) {
  struct nvtop_qmonitor *monitor = nvtop_qmonitor_create_from_module("0000:a1:00.0", QMONITOR_STUB_PATH);
  CHECK(monitor);
  nvtop_qmonitor_destroy(monitor);
  // Showing a hidden device again must reuse the module, not reinitialize it.
  monitor = nvtop_qmonitor_create_from_module("0000:a1:00.0", QMONITOR_STUB_PATH);
  CHECK(monitor);
  CHECK(check_log("LCDC"));
  nvtop_qmonitor_destroy(monitor);
  CHECK(check_log("LCDCD"));
  return true;
}

int main(int argc, char **argv) {
  if (argc != 2)
    return EXIT_FAILURE;
  int fd = mkstemp(log_path);
  if (fd < 0)
    return EXIT_FAILURE;
  close(fd);
  if (setenv("NVTOP_QMONITOR_TEST_LOG", log_path, 1)) {
    unlink(log_path);
    return EXIT_FAILURE;
  }
  bool ok = !strcmp(argv[1], "absent")               ? absent_tests()
            : !strcmp(argv[1], "missing_export")     ? rejected_tests(QMONITOR_MISSING_EXPORT_PATH, "LU")
            : !strcmp(argv[1], "wrong_abi")          ? rejected_tests(QMONITOR_BAD_ABI_PATH, "LU")
            : !strcmp(argv[1], "missing_dependency") ? rejected_tests(QMONITOR_ORPHAN_PATH, "")
            : !strcmp(argv[1], "create_failure")     ? create_failure_tests()
            : !strcmp(argv[1], "reads")              ? read_tests(false)
            : !strcmp(argv[1], "lifetime")           ? lifetime_tests()
            : !strcmp(argv[1], "reload")             ? reload_tests()
            : !strcmp(argv[1], "filename")           ? read_tests(true)
            : !strcmp(argv[1], "installed_path")     ? read_tests(true)
                                                     : false;
  unsetenv("NVTOP_QMONITOR_TEST_LOG");
  unlink(log_path);
  return ok ? EXIT_SUCCESS : EXIT_FAILURE;
}
