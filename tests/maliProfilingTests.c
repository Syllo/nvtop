/* SPDX-License-Identifier: GPL-3.0-or-later */
#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <sys/sysmacros.h>
#include <unistd.h>

#include "nvtop/extract_gpuinfo.h"

static int test_fstat(int fd, struct stat *buf);
static int test_open(const char *path, int flags, ...);
static ssize_t test_pread(int fd, void *buf, size_t size, off_t offset);
static ssize_t test_pwrite(int fd, const void *buf, size_t size, off_t offset);
static int test_close(int fd);

// Use real enumeration and shutdown, with DRM devices and profiling files backed by fixtures.
#define fstat test_fstat
#define open test_open
#define pread test_pread
#define pwrite test_pwrite
#define close test_close
#if defined(TEST_PANFROST)
#include "../src/extract_gpuinfo_panfrost.c"
#define DRIVER_NAME "panfrost"
#define DRIVER_VERSION MALI_PANFROST
#define DRIVER_DATA(gpu_info) ((gpu_info)->model.panfrost)
#define driver_init gpuinfo_panfrost_init
#define driver_get_device_handles gpuinfo_panfrost_get_device_handles
#define driver_shutdown gpuinfo_panfrost_shutdown
#define driver_vendor gpu_vendor_panfrost
#define driver_parse_fdinfo parse_drm_fdinfo_panfrost
// Profiling values: enabled, partially enabled (same as disabled on Panfrost), and invalid.
#define ENABLED '1'
#define PARTIAL "0\n"
#define INVALID "2\n"
#elif defined(TEST_PANTHOR)
#include "../src/extract_gpuinfo_panthor.c"
#define DRIVER_NAME "panthor"
#define DRIVER_VERSION MALI_PANTHOR
#define DRIVER_DATA(gpu_info) ((gpu_info)->model.panthor)
#define driver_init gpuinfo_panthor_init
#define driver_get_device_handles gpuinfo_panthor_get_device_handles
#define driver_shutdown gpuinfo_panthor_shutdown
#define driver_vendor gpu_vendor_panthor
#define driver_parse_fdinfo parse_drm_fdinfo_panthor
#define ENABLED '3'
#define PARTIAL "2\n"
#define INVALID "4\n"
#else
#error "Define TEST_PANFROST or TEST_PANTHOR"
#endif
#undef fstat
#undef open
#undef pread
#undef pwrite
#undef close

#define CHECK(condition)                                                                                               \
  do {                                                                                                                 \
    if (!(condition)) {                                                                                                \
      fprintf(stderr, "%s:%d: %s\n", __FILE__, __LINE__, #condition);                                                  \
      exit(EXIT_FAILURE);                                                                                              \
    }                                                                                                                  \
  } while (0)

static char fixture_dir[] = "/tmp/nvtop-mali-XXXXXX";
static unsigned fixture_count;
static struct fixture {
  char node_path[128];
  char profile_path[128];
  ino_t node_inode;
  int gpu_fd;
  int profile_fd;
  bool read_only;
  bool fail_read;
  bool fail_enable;
  bool fail_restore;
  bool interrupt_read;
  bool interrupt_write;
  unsigned open_handles;
  unsigned enable_writes;
  unsigned restore_writes;
  char *nodes[DRM_NODE_MAX];
  drmDevice device;
} fixtures[2];

static int test_fstat(int fd, struct stat *buf) {
  int ret = fstat(fd, buf);
  if (ret == 0) {
    for (unsigned i = 0; i < fixture_count; ++i) {
      if (buf->st_ino == fixtures[i].node_inode) {
        buf->st_mode = S_IFCHR | 0600;
        buf->st_rdev = makedev(226, 128 + i);
        break;
      }
    }
  }
  return ret;
}

static int test_open(const char *path, int flags, ...) {
  for (unsigned i = 0; i < fixture_count; ++i) {
    struct fixture *fixture = &fixtures[i];
    char expected[128];
    snprintf(expected, sizeof(expected), "/sys/dev/char/226:%u/device/profiling", 128 + i);
    if (strcmp(path, expected))
      continue;
    CHECK(flags & O_CLOEXEC);
    if ((flags & O_ACCMODE) != O_RDONLY && fixture->read_only) {
      errno = EACCES;
      return -1;
    }
    fixture->profile_fd = open(fixture->profile_path, flags);
    if (fixture->profile_fd >= 0)
      ++fixture->open_handles;
    return fixture->profile_fd;
  }
  // A wrong device path must fail without touching the host's sysfs.
  errno = ENOENT;
  return -1;
}

static struct fixture *fixture_for_fd(int fd) {
  for (unsigned i = 0; i < fixture_count; ++i) {
    if (fixtures[i].profile_fd == fd)
      return &fixtures[i];
  }
  CHECK(false);
  return NULL;
}

static ssize_t test_pread(int fd, void *buf, size_t size, off_t offset) {
  struct fixture *fixture = fixture_for_fd(fd);
  if (fixture->interrupt_read) {
    fixture->interrupt_read = false;
    errno = EINTR;
    return -1;
  }
  if (fixture->fail_read) {
    errno = EIO;
    return -1;
  }
  return pread(fd, buf, size, offset);
}

static ssize_t test_pwrite(int fd, const void *buf, size_t size, off_t offset) {
  struct fixture *fixture = fixture_for_fd(fd);
  CHECK(size == 1 && offset == 0);
  bool enabling = *(const char *)buf == ENABLED;
  if (fixture->interrupt_write) {
    fixture->interrupt_write = false;
    errno = EINTR;
    return -1;
  }
  if ((enabling && fixture->fail_enable) || (!enabling && fixture->fail_restore)) {
    errno = EIO;
    return -1;
  }
  if (enabling)
    ++fixture->enable_writes;
  else
    ++fixture->restore_writes;
  return pwrite(fd, buf, size, offset);
}

static int test_close(int fd) {
  struct fixture *fixture = fixture_for_fd(fd);
  CHECK(fixture->open_handles == 1);
  --fixture->open_handles;
  fixture->profile_fd = -1;
  return close(fd);
}

static int fake_get_devices(uint32_t flags, drmDevicePtr devices[], int max_devices) {
  (void)flags;
  if (devices) {
    CHECK(max_devices >= (int)fixture_count);
    for (unsigned i = 0; i < fixture_count; ++i)
      devices[i] = &fixtures[i].device;
  }
  return fixture_count;
}

static void fake_free_devices(drmDevicePtr devices[], int count) {
  (void)devices;
  (void)count;
}

static drmVersionPtr fake_get_version(int fd) {
  struct stat statbuf;
  CHECK(fstat(fd, &statbuf) == 0);
  for (unsigned i = 0; i < fixture_count; ++i) {
    if (statbuf.st_ino == fixtures[i].node_inode)
      fixtures[i].gpu_fd = fd;
  }
  drmVersionPtr version = calloc(1, sizeof(*version));
  CHECK(version != NULL);
  version->name = strdup(DRIVER_NAME);
  CHECK(version->name != NULL);
  return version;
}

static void fake_free_version(drmVersionPtr version) {
  free(version->name);
  free(version);
}

static int fake_get_magic(int fd, drm_magic_t *magic) {
  (void)fd;
  (void)magic;
  return -1;
}

static void set_profile(unsigned index, const char *value) {
  FILE *file = fopen(fixtures[index].profile_path, "w");
  CHECK(file != NULL);
  CHECK(fputs(value, file) >= 0);
  CHECK(fclose(file) == 0);
}

static void check_profile(unsigned index, char value) {
  FILE *file = fopen(fixtures[index].profile_path, "r");
  CHECK(file != NULL);
  CHECK(fgetc(file) == value);
  CHECK(fgetc(file) == '\n');
  CHECK(fgetc(file) == EOF);
  CHECK(fclose(file) == 0);
}

static void setup(unsigned count) {
  fixture_count = count;
  memset(fixtures, 0, sizeof(fixtures));
  for (unsigned i = 0; i < count; ++i) {
    struct fixture *fixture = &fixtures[i];
    fixture->gpu_fd = fixture->profile_fd = -1;
    snprintf(fixture->node_path, sizeof(fixture->node_path), "%s/renderD%u", fixture_dir, 128 + i);
    snprintf(fixture->profile_path, sizeof(fixture->profile_path), "%s/profiling%u", fixture_dir, i);
    int fd = open(fixture->node_path, O_CREAT | O_RDWR, 0600);
    CHECK(fd >= 0);
    struct stat statbuf;
    CHECK(fstat(fd, &statbuf) == 0);
    fixture->node_inode = statbuf.st_ino;
    CHECK(close(fd) == 0);
    fixture->nodes[DRM_NODE_RENDER] = fixture->node_path;
    fixture->device.nodes = fixture->nodes;
    fixture->device.available_nodes = 1 << DRM_NODE_RENDER;
    set_profile(i, "0\n");
  }
  CHECK(driver_init());
  drmFuncs.drmGetDevices2 = fake_get_devices;
  drmFuncs.drmFreeDevices = fake_free_devices;
  drmFuncs.drmGetVersion = fake_get_version;
  drmFuncs.drmFreeVersion = fake_free_version;
  drmFuncs.drmGetMagic = fake_get_magic;
}

static void discover(struct list_head *devices) {
  unsigned count = 0;
  CHECK(driver_get_device_handles(devices, &count));
  CHECK(count == fixture_count);
  unsigned listed = 0;
  struct gpu_info *gpu_info;
  list_for_each_entry(gpu_info, devices, list) {
    CHECK(container_of(gpu_info, struct gpu_info_mali, base)->version == DRIVER_VERSION);
    ++listed;
  }
  CHECK(listed == count);
  for (unsigned i = 0; i < count; ++i)
    CHECK(fixtures[i].open_handles == 0);
}

static void shutdown_devices(struct list_head *devices) {
  CHECK(gpuinfo_shutdown_info_extraction(devices));
  CHECK(list_empty(devices));
  CHECK(mali_state.gpu_infos == NULL && mali_state.mali_gpu_count == 0);
  for (unsigned i = 0; i < fixture_count; ++i) {
    CHECK(fixtures[i].open_handles == 0);
    if (fixtures[i].gpu_fd >= 0)
      CHECK(close(fixtures[i].gpu_fd) == 0);
    fixtures[i].gpu_fd = -1;
  }
  // Cleanup must be harmless when called again.
  driver_shutdown();
}

static void test_states(void) {
  for (char original = '0'; original <= ENABLED; ++original) {
    setup(1);
    char value[] = {original, '\n', '\0'};
    set_profile(0, value);
    LIST_HEAD(devices);
    discover(&devices);
    check_profile(0, ENABLED);
    CHECK(mali_state.gpu_infos[0].profiling_enabled);
    CHECK(fixtures[0].enable_writes == (original == ENABLED ? 0u : 1u));
    shutdown_devices(&devices);
    check_profile(0, original);
    CHECK(fixtures[0].restore_writes == (original == ENABLED ? 0u : 1u));
  }
}

static unsigned model_calls;
static bool reject_first_model(struct gpu_info_mali *gpu_info) {
  (void)gpu_info;
  return model_calls++ != 0;
}

// A GPU rejected by the driver's model setup must not stay published while the next GPU reuses its slot.
static void test_rejected(void) {
  setup(2);
  LIST_HEAD(devices);
  unsigned count = 0;
  CHECK(mali_common_get_device_handles(&mali_state, &drmFuncs, &driver_vendor, driver_parse_fdinfo, &devices, &count,
                                       reject_first_model, DRIVER_VERSION));
  CHECK(model_calls == 2);
  CHECK(count == 1 && mali_state.mali_gpu_count == 1);
  struct list_head *node = &mali_state.gpu_infos[0].base.list;
  CHECK(devices.next == node && devices.prev == node);
  CHECK(node->next == &devices && node->prev == &devices);
  // The common code closed the rejected GPU's node, and its descriptor may have been reused by the next one.
  CHECK(mali_state.gpu_infos[0].fd == fixtures[1].gpu_fd);
  fixtures[0].gpu_fd = -1;
  shutdown_devices(&devices);
}

static void test_fdinfo_types(void) {
  struct gpu_info_mali gpu = {0};
  gpu.base.vendor = &driver_vendor;
  gpu.version = DRIVER_VERSION;
  // Panfrost: fragment work is graphics, vertex-tiler work alone compute.
  // Panthor counts all its work together, of unknown kind. Scenario 0 has
  // zero counters, scenario 3 none, and scenario 4 is scenario 0 with
  // profiling disabled: the counters stay zero even for a client that
  // renders. Neither of the last two tells what the client does.
  const bool panfrost = DRIVER_VERSION == MALI_PANFROST;
  const char *const counters[] = {
      panfrost ? "drm-engine-fragment: 0 ns\ndrm-cycles-fragment: 0\n"
                 "drm-engine-vertex-tiler: 0 ns\ndrm-cycles-vertex-tiler: 0\n"
               : "drm-engine-panthor: 0 ns\ndrm-cycles-panthor: 0\n",
      panfrost ? "drm-engine-fragment: 5 ns\ndrm-cycles-fragment: 5\n"
                 "drm-engine-vertex-tiler: 5 ns\ndrm-cycles-vertex-tiler: 5\n"
               : "drm-engine-panthor: 5 ns\ndrm-cycles-panthor: 0\n",
      panfrost ? "drm-engine-fragment: 0 ns\ndrm-cycles-fragment: 0\n"
                 "drm-engine-vertex-tiler: 0 ns\ndrm-cycles-vertex-tiler: 5\n"
               : "drm-engine-panthor: 0 ns\ndrm-cycles-panthor: 5\n",
      "", panfrost ? "drm-engine-fragment: 0 ns\ndrm-engine-vertex-tiler: 0 ns\n" : "drm-engine-panthor: 0 ns\n"};
  const enum gpu_process_type expected[] = {gpu_process_idle, panfrost ? gpu_process_graphical : gpu_process_unknown,
                                            panfrost ? gpu_process_compute : gpu_process_unknown, gpu_process_unknown,
                                            gpu_process_unknown};
  for (unsigned scenario = 0; scenario < 5; ++scenario) {
    gpu.profiling_enabled = scenario != 4;
    FILE *file = tmpfile();
    CHECK(file);
    fprintf(file, "drm-driver: %s\ndrm-client-id: %u\n%s", DRIVER_NAME, scenario + 1, counters[scenario]);
    rewind(file);
    struct gpu_process process = {.type = gpu_process_unknown};
    CHECK(driver_parse_fdinfo(&gpu.base, file, &process));
    CHECK(process.type == expected[scenario]);
    fclose(file);
    mali_common_get_running_processes(&gpu.base, DRIVER_VERSION);
  }
  mali_common_get_running_processes(&gpu.base, DRIVER_VERSION);
}

int main(int argc, char **argv) {
  CHECK(argc == 2);
  CHECK(mkdtemp(fixture_dir) != NULL);
  const char *test_case = argv[1];
  if (!strcmp(test_case, "fdinfo_types")) {
    test_fdinfo_types();
  } else if (!strcmp(test_case, "states")) {
    test_states();
  } else if (!strcmp(test_case, "rejected")) {
    test_rejected();
  } else {
    setup(!strcmp(test_case, "multiple") ? 2 : 1);
    struct fixture *fixture = &fixtures[0];
    bool enabled = false;
    bool readable = true;
    if (!strcmp(test_case, "read_only")) {
      fixture->read_only = true;
    } else if (!strcmp(test_case, "read_only_enabled")) {
      set_profile(0, (char[]){ENABLED, '\n', '\0'});
      fixture->read_only = true;
      readable = false;
    } else if (!strcmp(test_case, "missing")) {
      CHECK(unlink(fixture->profile_path) == 0);
      readable = false;
    } else if (!strcmp(test_case, "malformed")) {
      set_profile(0, INVALID);
      readable = false;
    } else if (!strcmp(test_case, "read_failure")) {
      fixture->fail_read = true;
    } else if (!strcmp(test_case, "enable_failure")) {
      fixture->fail_enable = true;
    } else if (!strcmp(test_case, "restore_failure") || !strcmp(test_case, "reopen_failure")) {
      enabled = true;
    } else if (!strcmp(test_case, "interrupted")) {
      fixture->interrupt_read = fixture->interrupt_write = true;
      enabled = true;
    } else if (!strcmp(test_case, "multiple")) {
      set_profile(1, PARTIAL);
      enabled = true;
    } else {
      CHECK(false);
    }
    LIST_HEAD(devices);
    discover(&devices);
    if (readable)
      check_profile(0, enabled ? ENABLED : '0');
    CHECK((DRIVER_DATA(&mali_state.gpu_infos[0]).sysfs_filename != NULL) == enabled);
    // Zero counters tell idle only when profiling is on, enabled by nvtop or already
    CHECK(mali_state.gpu_infos[0].profiling_enabled == (enabled || !strcmp(test_case, "read_only_enabled")));
    if (!strcmp(test_case, "restore_failure"))
      fixture->fail_restore = true;
    if (!strcmp(test_case, "reopen_failure"))
      fixture->read_only = true;
    shutdown_devices(&devices);
    if (readable)
      check_profile(0, fixture->fail_restore || !strcmp(test_case, "reopen_failure") ? ENABLED : '0');
    if (!strcmp(test_case, "read_only_enabled"))
      check_profile(0, ENABLED);
    if (!strcmp(test_case, "malformed"))
      check_profile(0, INVALID[0]);
    if (fixture_count == 2)
      check_profile(1, PARTIAL[0]);
    if (!enabled)
      CHECK(fixture->enable_writes == 0 && fixture->restore_writes == 0);
  }
  for (unsigned i = 0; i < fixture_count; ++i) {
    CHECK(unlink(fixtures[i].node_path) == 0);
    CHECK(unlink(fixtures[i].profile_path) == 0 || errno == ENOENT);
  }
  CHECK(rmdir(fixture_dir) == 0);
  return EXIT_SUCCESS;
}
