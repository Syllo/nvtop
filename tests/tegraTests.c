/* SPDX-License-Identifier: GPL-3.0-or-later */

/* Include the backend to exercise it on fixture files and on a copy of the sysfs files of a Jetson AGX Xavier, without
 * a Tegra. */
#include "../src/extract_gpuinfo_tegra.c"

#include <ftw.h>
#include <poll.h>

#define CHECK(condition)                                                                                               \
  do {                                                                                                                 \
    if (!(condition)) {                                                                                                \
      fprintf(stderr, "%s:%d: %s\n", __FILE__, __LINE__, #condition);                                                  \
      return false;                                                                                                    \
    }                                                                                                                  \
  } while (0)

#define KiB(x) ((unsigned long long)(x) << 10)
#define SECOND UINT64_C(1000000000)

/* The time the backend sees, which a test moves itself. */
static uint64_t test_now;
static uint64_t test_clock(void) { return test_now; }

/* The tests may run in a container, which is not in the initial PID namespace. */
static bool test_initial_pid_namespace = true;
static bool test_pid_namespace(void) { return test_initial_pid_namespace; }

static FILE *open_fixture(const char *name) {
  char path[PATH_MAX];
  snprintf(path, sizeof(path), "%s/%s", TEGRA_FIXTURE_DIR, name);
  FILE *file = fopen(path, "r");
  if (!file)
    perror(path);
  return file;
}

static const struct gpu_process *find_process(const struct gpu_info *info, pid_t pid) {
  for (unsigned i = 0; i < info->processes_count; ++i)
    if (info->processes[i].pid == pid)
      return &info->processes[i];
  return NULL;
}

/* The clients file as nvmap prints it, with the lines of the kernel, of a client
 * without memory and of the total, which are not processes to list. The processes
 * are those of the proc directory of the fixtures. */
static bool check_clients_fixture(const struct gpu_info *info) {
  const struct {
    pid_t pid;
    unsigned long long bytes;
  } expected[] = {
      {1642, KiB(3756)},
      {1318, KiB(61440) + KiB(4096)}, /* Two clients of one process */
      {2345, KiB(1024)},              /* A process name with a space */
      {4194304, KiB(4194304)},        /* The largest PID, and a size over 4 GiB */
  };
  CHECK(info->processes_count == sizeof(expected) / sizeof(*expected));
  for (unsigned i = 0; i < sizeof(expected) / sizeof(*expected); ++i) {
    const struct gpu_process *process = find_process(info, expected[i].pid);
    CHECK(process);
    CHECK(GPUINFO_PROCESS_FIELD_VALID(process, gpu_memory_usage));
    CHECK(process->gpu_memory_usage == expected[i].bytes);
    CHECK(process->type == gpu_process_unknown);
    /* Tegra has no utilization per process. */
    CHECK(!GPUINFO_PROCESS_FIELD_VALID(process, gpu_usage));
  }
  CHECK(!find_process(info, 0) && !find_process(info, 1019));
  return true;
}

static bool nvmap_clients(void) {
  struct gpu_info info = {0};
  bool ok = true;
  /* A second read reuses the process array. */
  for (unsigned round = 0; ok && round < 2; ++round) {
    FILE *file = open_fixture("clients");
    ok = file != NULL;
    if (!ok)
      break;
    info.processes_count = 0;
    ok = tegra_read_nvmap_clients(file, &info) && check_clients_fixture(&info);
    fclose(file);
  }
  free(info.processes);
  CHECK(ok);
  return true;
}

#define HEADER "CLIENT                        PROCESS      PID        SIZE\n"
#define CLIENT "user                   gst-launch-1.0     1642       3756K\n"
#define KERNEL "display                        kernel        0       8192K\n"
#define TOTAL "total                                               11948K\n"

/* Reads a client list given as a string. The number of processes listed, or -1 for a list that is refused. */
static int read_clients(const char *list) {
  char content[1024];
  struct gpu_info info = {0};
  snprintf(content, sizeof(content), "%s", list);
  /* fmemopen() refuses an empty buffer: the empty list is an empty file. */
  FILE *file = content[0] ? fmemopen(content, strlen(content), "r") : tmpfile();
  if (!file)
    return -2;
  bool ok = tegra_read_nvmap_clients(file, &info);
  int processes = ok ? (int)info.processes_count : -1;
  fclose(file);
  free(info.processes);
  return processes;
}

/* Only a whole list is one: a header, clients and nothing else, and the total. */
static bool nvmap_incomplete(void) {
  CHECK(read_clients(HEADER CLIENT KERNEL TOTAL) == 1);
  /* Nobody uses nvmap */
  CHECK(read_clients(HEADER "total                                                   0K\n") == 0);
  /* Only clients that are skipped on purpose */
  CHECK(read_clients(HEADER KERNEL "user                   nvargus-daemon     1019          0K\n" TOTAL) == 0);
  CHECK(read_clients("") == -1);
  /* Cut after the header, in a client, and before the total */
  CHECK(read_clients(HEADER) == -1);
  CHECK(read_clients(HEADER CLIENT "user                             Xorg     13") == -1);
  CHECK(read_clients(HEADER CLIENT) == -1);
  /* Not the columns of the list */
  CHECK(read_clients("CLIENT PROCESS PID\n" CLIENT TOTAL) == -1);
  CHECK(read_clients("CLIENTS PROCESS PID SIZE\n" CLIENT TOTAL) == -1);
  CHECK(read_clients("HANDLE CLIENT PROCESS PID SIZE\n" CLIENT TOTAL) == -1);
  CHECK(read_clients("CLIENT PROCESS PID SIZE STATE\n" CLIENT TOTAL) == -1);
  CHECK(read_clients(CLIENT TOTAL) == -1);
  /* A line that is neither a client nor the total */
  CHECK(read_clients(HEADER CLIENT "user                             Xorg     1318      61440M\n" TOTAL) == -1);
  CHECK(read_clients(HEADER CLIENT "\n" TOTAL) == -1);
  CHECK(read_clients(HEADER CLIENT "sum                                                 11948K\n") == -1);
  /* A client without the name of a client */
  CHECK(read_clients(HEADER "                                         1642       3756K\n" TOTAL) == -1);
  CHECK(read_clients(HEADER "   gst-launch-1.0     1642       3756K\n" TOTAL) == -1);
  /* The kernel prints the name of a process as it is: one with a new line makes two lines that are no clients. */
  CHECK(read_clients(HEADER "user                         gst-laun\nch-1.0     1642       3756K\n" TOTAL) == -1);
  /* Something after the total */
  CHECK(read_clients(HEADER CLIENT TOTAL CLIENT) == -1);
  CHECK(read_clients(HEADER CLIENT TOTAL TOTAL) == -1);

  /* A file of another format whose lines would parse as clients. */
  FILE *file = open_fixture("other_format");
  CHECK(file);
  struct gpu_info other = {0};
  bool ok = tegra_read_nvmap_clients(file, &other);
  fclose(file);
  free(other.processes);
  CHECK(!ok);
  return true;
}

/* nvmap keeps printing the PID of the task that opened a client after that task is gone. A client is listed while the
 * process of that PID still has the name nvmap prints: 1642 is gst-launch-1.0 and 2345 is "Web Content" in the proc
 * directory of the fixtures, and there is no 777. The list is whole all the same. */
static bool nvmap_stale_pid(void) {
  CHECK(read_clients(HEADER CLIENT TOTAL) == 1);
  /* The PID went to another process, or to none. */
  CHECK(read_clients(HEADER "user                           ffmpeg     1642       3756K\n" TOTAL) == 0);
  CHECK(read_clients(HEADER "user                   gst-launch-1.0      777       3756K\n" TOTAL) == 0);
  CHECK(read_clients(HEADER CLIENT "user                           ffmpeg     1318       3756K\n" TOTAL) == 1);
  /* Not the same name: a part of it, more than it, or none */
  CHECK(read_clients(HEADER "user                       gst-launch     1642       3756K\n" TOTAL) == 0);
  CHECK(read_clients(HEADER "user               my gst-launch-1.0     1642       3756K\n" TOTAL) == 0);
  CHECK(read_clients(HEADER "user                                      1642       3756K\n" TOTAL) == 0);
  /* A name with a space is compared whole. */
  CHECK(read_clients(HEADER "user                      Web Content     2345       1024K\n" TOTAL) == 1);
  CHECK(read_clients(HEADER "user                          Content     2345       1024K\n" TOTAL) == 0);
  return true;
}

static bool nvmap_client_line(void) {
  const struct {
    const char *line;
    enum tegra_nvmap_line kind;
    pid_t pid;
    unsigned long long bytes;
    const char *name;
  } cases[] = {
      {"user                   gst-launch-1.0     1642       3756K\n", TEGRA_NVMAP_CLIENT, 1642, KiB(3756),
       "gst-launch-1.0"},
      {"user                   nvargus-daemon     1019          0K\n", TEGRA_NVMAP_CLIENT, 1019, 0, "nvargus-daemon"},
      {"user                      Web Content     2345       1024K\n", TEGRA_NVMAP_CLIENT, 2345, KiB(1024),
       "Web Content"},
      {"display                        kernel        0       8192K\n", TEGRA_NVMAP_CLIENT, 0, KiB(8192), "kernel"},
      {"a-client-name-longer-than-its-column 0123456789abcde 4194304 1K\n", TEGRA_NVMAP_CLIENT, 4194304, KiB(1),
       "0123456789abcde"},
      {"user x 1 2K", TEGRA_NVMAP_CLIENT, 1, KiB(2), "x"},
      /* A process without a name */
      {"user                                         7          4K\n", TEGRA_NVMAP_CLIENT, 7, KiB(4), ""},
      {"total                                                    4272812K\n", TEGRA_NVMAP_TOTAL, 0, KiB(4272812), NULL},
      {"total 0K", TEGRA_NVMAP_TOTAL, 0, 0, NULL},
      {"CLIENT                        PROCESS      PID        SIZE\n", TEGRA_NVMAP_OTHER, 0, 0, NULL},
      {"user                             Xorg     1318      61440\n", TEGRA_NVMAP_OTHER, 0, 0, NULL},
      {"user                             Xorg     1318      61440M\n", TEGRA_NVMAP_OTHER, 0, 0, NULL},
      {"user                             Xorg     -1318     61440K\n", TEGRA_NVMAP_OTHER, 0, 0, NULL},
      {"user                             Xorg     1318     -61440K\n", TEGRA_NVMAP_OTHER, 0, 0, NULL},
      {"user                             Xorg     0x52      61440K\n", TEGRA_NVMAP_OTHER, 0, 0, NULL},
      {"user                             Xorg 99999999999        1K\n", TEGRA_NVMAP_OTHER, 0, 0, NULL},
      {"user                             Xorg     1318 18014398509481984K\n", TEGRA_NVMAP_OTHER, 0, 0, NULL},
      {"   1234 4K\n", TEGRA_NVMAP_OTHER, 0, 0, NULL},
      {"1318      61440K\n", TEGRA_NVMAP_OTHER, 0, 0, NULL},
      {"61440K\n", TEGRA_NVMAP_OTHER, 0, 0, NULL},
      {"K\n", TEGRA_NVMAP_OTHER, 0, 0, NULL},
      {"\n", TEGRA_NVMAP_OTHER, 0, 0, NULL},
      {"", TEGRA_NVMAP_OTHER, 0, 0, NULL},
  };
  for (unsigned i = 0; i < sizeof(cases) / sizeof(*cases); ++i) {
    char line[128];
    pid_t pid = -1;
    unsigned long long bytes = 0;
    const char *name = NULL;
    snprintf(line, sizeof(line), "%s", cases[i].line);
    CHECK(tegra_parse_nvmap_line(line, &pid, &bytes, &name) == cases[i].kind);
    if (cases[i].kind != TEGRA_NVMAP_OTHER)
      CHECK(bytes == cases[i].bytes);
    if (cases[i].kind == TEGRA_NVMAP_CLIENT)
      CHECK(pid == cases[i].pid && name && !strcmp(name, cases[i].name));
  }
  return true;
}

static int remove_entry(const char *path, const struct stat *st, int flag, struct FTW *ftw) {
  (void)st;
  (void)flag;
  (void)ftw;
  return remove(path);
}

/* Writes a file below the root, creating the directories on its way. */
static bool write_file(const char *root, const char *name, const char *content) {
  char path[PATH_MAX];
  snprintf(path, sizeof(path), "%s/%s", root, name);
  for (char *slash = path + strlen(root) + 1; (slash = strchr(slash, '/')); ++slash) {
    *slash = '\0';
    if (mkdir(path, 0755) && errno != EEXIST)
      return false;
    *slash = '/';
  }
  FILE *file = fopen(path, "w");
  if (!file)
    return false;
  fputs(content, file);
  return fclose(file) == 0;
}

static bool remove_file(const char *root, const char *name) {
  char path[PATH_MAX];
  snprintf(path, sizeof(path), "%s/%s", root, name);
  return remove(path) == 0;
}

static bool copy_fixture(const char *fixture, const char *root, const char *name) {
  char content[4096];
  FILE *file = open_fixture(fixture);
  if (!file)
    return false;
  size_t length = fread(content, 1, sizeof(content) - 1, file);
  fclose(file);
  content[length] = '\0';
  return write_file(root, name, content);
}

/* A device bound to a driver, as the kernel lays it out: its directory, with a link to its driver and one to its bus,
 * and its uevent file with its compatibles. */
static bool add_device(const char *root, const char *directory, const char *name, const char *compatibles) {
  char file[PATH_MAX];
  snprintf(file, sizeof(file), "%s/%s/uevent", directory, name);
  CHECK(write_file(root, file, compatibles));
  snprintf(file, sizeof(file), "%s/%s/subsystem", directory, name);
  CHECK(write_file(root, file, ""));
  snprintf(file, sizeof(file), "%s/%s/driver", directory, name);
  CHECK(write_file(root, file, ""));
  return true;
}

/* A GPU bound to the driver: the device, and the link to it in the directory of the driver. */
static bool add_gpu(const char *root, const char *name, const char *compatible) {
  char file[PATH_MAX], uevent[256], target[PATH_MAX];
  snprintf(uevent, sizeof(uevent), "DRIVER=gk20a\nOF_NAME=gv11b\nOF_COMPATIBLE_0=%s\nOF_COMPATIBLE_N=1\n", compatible);
  CHECK(add_device(root, "devices", name, uevent));
  snprintf(file, sizeof(file), "%s/drivers/gk20a/%s", root, name);
  snprintf(target, sizeof(target), "../../devices/%s", name);
  CHECK(symlink(target, file) == 0);
  return true;
}

#define GPU "devices/17000000.gv11b/"
#define DEVFREQ GPU "devfreq/17000000.gv11b/"
#define THERMAL "thermal/thermal_zone1/"
#define POWER "hwmon/hwmon3/"
#define EMC_CLK "debug/clk/emc/"
#define EMC_BPMP "debug/bpmp/debug/clk/emc/"
#define EMC_CAP "nvpmodel_emc_cap/"
#define NVENC "platform/154c0000.nvenc/"
#define NVENC1 "platform/15a80000.nvenc1/"
#define NVDEC "platform/15480000.nvdec/"
#define NVDEC1 "platform/15140000.nvdec1/"

/* The files the backend reads on a Jetson AGX Xavier with L4T R35.7, as root sees them, with the values of a busy
 * system. */
static bool make_xavier(const char *root) {
  static char gk20a_driver_dir[PATH_MAX], platform_devices_dir[PATH_MAX], thermal_class_dir[PATH_MAX],
      hwmon_class_dir[PATH_MAX], nvmap_clients_file[PATH_MAX], emc_clk_dir[PATH_MAX], emc_bpmp_clk_dir[PATH_MAX],
      emc_cap_dir[PATH_MAX];

  /* The entries of the directory of the driver that are no device */
  CHECK(write_file(root, "drivers/gk20a/uevent", ""));
  CHECK(write_file(root, "drivers/gk20a/bind", ""));
  CHECK(write_file(root, "module/nvgpu/uevent", ""));
  char path[PATH_MAX];
  snprintf(path, sizeof(path), "%s/drivers/gk20a/module", root);
  CHECK(symlink("../../module/nvgpu", path) == 0);
  CHECK(add_gpu(root, "17000000.gv11b", "nvidia,gv11b"));
  CHECK(write_file(root, GPU "load", "257\n"));
  CHECK(write_file(root, GPU "counters", "1023223926 148850519\n"));
  CHECK(write_file(root, DEVFREQ "cur_freq", "114750000\n"));
  CHECK(write_file(root, DEVFREQ "max_freq", "1377000000\n"));

  const struct {
    const char *name, *uevent, *load;
  } engines[] = {
      {"15480000.nvdec", "DRIVER=nvdec\nOF_COMPATIBLE_0=nvidia,tegra194-nvdec\nOF_COMPATIBLE_N=1\n", "0\n"},
      {"15140000.nvdec1", "DRIVER=nvdec\nOF_COMPATIBLE_0=nvidia,tegra194-nvdec\nOF_COMPATIBLE_N=1\n", "1000\n"},
      {"154c0000.nvenc", "DRIVER=falcon\nOF_COMPATIBLE_0=nvidia,tegra194-nvenc\nOF_COMPATIBLE_N=1\n", "304\n"},
      /* The compatible of an encoder is not always the first one. */
      {"15a80000.nvenc1",
       "DRIVER=falcon\nOF_COMPATIBLE_0=nvidia,tegra194-nvenc1\nOF_COMPATIBLE_1=nvidia,tegra194-nvenc\n"
       "OF_COMPATIBLE_N=2\n",
       "95\n"},
      {"15340000.vic", "DRIVER=falcon\nOF_COMPATIBLE_0=nvidia,tegra194-vic\nOF_COMPATIBLE_N=1\n", "500\n"},
      {"15380000.nvjpg", "DRIVER=falcon\nOF_COMPATIBLE_0=nvidia,tegra194-nvjpg\nOF_COMPATIBLE_N=1\n", NULL},
      /* A platform device with a load file and no device tree node */
      {"serial8250", "DRIVER=serial8250\n", "1\n"},
  };
  for (unsigned i = 0; i < sizeof(engines) / sizeof(*engines); ++i) {
    char name[PATH_MAX];
    CHECK(add_device(root, "platform", engines[i].name, engines[i].uevent));
    snprintf(name, sizeof(name), "platform/%s/load", engines[i].name);
    if (engines[i].load)
      CHECK(write_file(root, name, engines[i].load));
  }
  /* An encoder that no driver is bound to */
  CHECK(write_file(root, "platform/15b00000.nvenc2/uevent", "OF_COMPATIBLE_0=nvidia,tegra194-nvenc\n"));
  CHECK(write_file(root, "platform/15b00000.nvenc2/load", "1000\n"));

  CHECK(write_file(root, "thermal/thermal_zone0/type", "CPU-therm\n"));
  CHECK(write_file(root, "thermal/thermal_zone0/temp", "61000\n"));
  CHECK(write_file(root, "thermal/thermal_zone0/trip_point_0_type", "passive\n"));
  CHECK(write_file(root, "thermal/thermal_zone0/trip_point_0_temp", "85000\n"));
  CHECK(write_file(root, THERMAL "type", "GPU-therm\n"));
  CHECK(write_file(root, THERMAL "temp", "57500\n"));
  CHECK(write_file(root, THERMAL "trip_point_0_type", "critical\n"));
  CHECK(write_file(root, THERMAL "trip_point_0_temp", "98000\n"));
  CHECK(write_file(root, THERMAL "trip_point_1_type", "passive\n"));
  CHECK(write_file(root, THERMAL "trip_point_1_temp", "92500\n"));
  CHECK(write_file(root, THERMAL "trip_point_2_type", "active\n"));
  CHECK(write_file(root, THERMAL "trip_point_2_temp", "70000\n"));
  CHECK(write_file(root, "thermal/cooling_device0/type", "GPU-therm\n"));

  CHECK(write_file(root, "hwmon/hwmon2/name", "pwm_tach\n"));
  CHECK(write_file(root, "hwmon/hwmon2/rpm", "2164\n"));
  CHECK(write_file(root, POWER "name", "ina3221\n"));
  CHECK(write_file(root, POWER "in1_label", "CPU\n"));
  CHECK(write_file(root, POWER "in1_input", "19160\n"));
  CHECK(write_file(root, POWER "curr1_input", "208\n"));
  CHECK(write_file(root, POWER "in2_label", "GPU\n"));
  CHECK(write_file(root, POWER "in2_input", "19168\n"));
  CHECK(write_file(root, POWER "curr2_input", "1250\n"));
  CHECK(write_file(root, POWER "in3_label", "SOC\n"));
  CHECK(write_file(root, POWER "in3_input", "19176\n"));
  CHECK(write_file(root, POWER "curr3_input", "136\n"));
  CHECK(write_file(root, POWER "in7_label", "sum of shunt voltages\n"));
  CHECK(write_file(root, "hwmon/hwmon4/name", "pwmfan\n"));
  CHECK(write_file(root, "hwmon/hwmon4/pwm1", "120\n"));

  CHECK(copy_fixture("clients", root, "nvmap/clients"));

  /* The clock of the memory runs at 1600 MHz of its 2133. The clock framework of Linux still has the rate it last
   * heard of, and no limit: it then prints the largest number. The power mode sets none either. */
  CHECK(write_file(root, EMC_BPMP "rate", "1600000000\n"));
  CHECK(write_file(root, EMC_BPMP "max_rate", "2133000000\n"));
  CHECK(write_file(root, EMC_CLK "clk_rate", "204000000\n"));
  CHECK(write_file(root, EMC_CLK "clk_max_rate", "18446744073709551615\n"));
  CHECK(write_file(root, EMC_CAP "emc", "2133000000\n"));
  CHECK(write_file(root, EMC_CAP "emc_iso_cap", "0\n"));

  snprintf(gk20a_driver_dir, sizeof(gk20a_driver_dir), "%s/drivers/gk20a", root);
  snprintf(platform_devices_dir, sizeof(platform_devices_dir), "%s/platform", root);
  snprintf(thermal_class_dir, sizeof(thermal_class_dir), "%s/thermal", root);
  snprintf(hwmon_class_dir, sizeof(hwmon_class_dir), "%s/hwmon", root);
  snprintf(nvmap_clients_file, sizeof(nvmap_clients_file), "%s/nvmap/clients", root);
  snprintf(emc_clk_dir, sizeof(emc_clk_dir), "%s/debug/clk/emc", root);
  snprintf(emc_bpmp_clk_dir, sizeof(emc_bpmp_clk_dir), "%s/debug/bpmp/debug/clk/emc", root);
  snprintf(emc_cap_dir, sizeof(emc_cap_dir), "%s/nvpmodel_emc_cap", root);
  tegra_gk20a_driver_dir = gk20a_driver_dir;
  tegra_platform_devices_dir = platform_devices_dir;
  tegra_thermal_class_dir = thermal_class_dir;
  tegra_hwmon_class_dir = hwmon_class_dir;
  tegra_nvmap_clients_file = nvmap_clients_file;
  tegra_emc_clk_dir = emc_clk_dir;
  tegra_emc_bpmp_clk_dir = emc_bpmp_clk_dir;
  tegra_emc_cap_dir = emc_cap_dir;
  /* No sampler thread, unless a test asks for it: the tests read the load of the video engines when they mean to. */
  tegra_sampler_interval_ns = 0;
  tegra_clock_ns = test_clock;
  test_now = 1000 * SECOND;
  tegra_in_initial_pid_namespace = test_pid_namespace;
  test_initial_pid_namespace = true;
  return true;
}

/* Runs a test on a copy of the files of the Xavier, which is removed whatever the test finds. */
static bool on_xavier(bool (*test)(const char *root)) {
  char root[] = "/tmp/nvtop-tegra-XXXXXX";
  if (!mkdtemp(root)) {
    perror(root);
    return false;
  }
  bool ok = make_xavier(root) && test(root);
  if (tegra_gpu)
    free(tegra_gpu->base.processes);
  gpuinfo_tegra_shutdown();
  if (tegra_gpu) {
    fprintf(stderr, "%s: the backend did not shut down\n", root);
    ok = false;
  }
  if (nftw(root, remove_entry, 16, FTW_DEPTH | FTW_PHYS)) {
    perror(root);
    ok = false;
  }
  return ok;
}

/* Finds the GPU of the system and fills what does not change. */
static struct gpu_info *discover(void) {
  static struct list_head devices;
  INIT_LIST_HEAD(&devices);
  unsigned count = 0;
  if (!gpuinfo_tegra_init() || !gpuinfo_tegra_get_device_handles(&devices, &count) || count != 1 || !tegra_gpu)
    return NULL;
  gpuinfo_tegra_populate_static_info(&tegra_gpu->base);
  return &tegra_gpu->base;
}

/* What the sampler thread does at each of its turns, and a refresh. */
static void sweep_and_refresh(struct gpu_info *info) {
  tegra_sampler_sweep(tegra_gpu->sampler);
  gpuinfo_tegra_refresh_dynamic_info(info);
}

#define DYNAMIC_IS(info, field, value)                                                                                 \
  (GPUINFO_DYNAMIC_FIELD_VALID(&(info)->dynamic_info, field) && (info)->dynamic_info.field == (value))
#define DYNAMIC_UNSET(info, field) (!GPUINFO_DYNAMIC_FIELD_VALID(&(info)->dynamic_info, field))
#define STATIC_IS(info, field, value)                                                                                  \
  (GPUINFO_STATIC_FIELD_VALID(&(info)->static_info, field) && (info)->static_info.field == (value))
#define STATIC_UNSET(info, field) (!GPUINFO_STATIC_FIELD_VALID(&(info)->static_info, field))

/* Everything the backend reports, as root on the Xavier. */
static bool device_root_test(const char *root) {
  (void)root;
  struct gpu_info *info = discover();
  CHECK(info);
  CHECK(info->vendor == &gpu_vendor_tegra);
  /* Not a PCI device: the snapshot prints this as the PCI address. */
  CHECK(info->pdev[0] == '\0');

  const struct gpuinfo_static_info *static_info = &info->static_info;
  CHECK(GPUINFO_STATIC_FIELD_VALID(static_info, device_name));
  CHECK(!strcmp(static_info->device_name, "NVIDIA Tegra (gv11b)"));
  CHECK(static_info->integrated_graphics && static_info->memory_shared_with_host);
  CHECK(!static_info->encode_decode_shared);
  CHECK(STATIC_IS(info, temperature_shutdown_threshold, 98) && STATIC_IS(info, temperature_slowdown_threshold, 92));

  gpuinfo_tegra_refresh_dynamic_info(info);
  /* The first refresh has one read of the counters: the load file, 257 per mille */
  CHECK(DYNAMIC_IS(info, gpu_util_rate, 26));
  CHECK(info->gpu_util_rate_measured);
  /* 114.75 MHz */
  CHECK(DYNAMIC_IS(info, gpu_clock_speed, 115) && DYNAMIC_IS(info, gpu_clock_speed_max, 1377));
  /* The clock of the RAM as the firmware runs it, and the highest one the clock has */
  CHECK(DYNAMIC_IS(info, mem_clock_speed, 1600) && DYNAMIC_IS(info, mem_clock_speed_max, 2133));
  /* The GPU zone, not the CPU one or the cooling device of the same name */
  CHECK(DYNAMIC_IS(info, gpu_temp, 57));
  /* A PWM duty of 120 out of 255 */
  CHECK(DYNAMIC_IS(info, fan_speed, 47) && DYNAMIC_IS(info, fan_rpm, 2164));
  /* The rail labelled GPU, here the second one: 19168 mV x 1250 mA */
  CHECK(DYNAMIC_IS(info, power_draw, 23960) && DYNAMIC_UNSET(info, power_draw_max));
  /* The refresh does not read the video engines itself: nothing is known of them before the sampler read them. */
  CHECK(DYNAMIC_UNSET(info, encoder_rate) && DYNAMIC_UNSET(info, decoder_rate));
  CHECK(DYNAMIC_UNSET(info, encoder_busiest_engine_rate) && DYNAMIC_UNSET(info, decoder_busiest_engine_rate));
  /* Encoders at 304 and 95 per mille, decoders at 0 and 1000. The compositor, the JPEG engine and the encoder
   * that is not bound are not counted. */
  sweep_and_refresh(info);
  CHECK(DYNAMIC_IS(info, encoder_rate, 20) && DYNAMIC_IS(info, encoder_busiest_engine_rate, 30));
  CHECK(DYNAMIC_IS(info, decoder_rate, 50) && DYNAMIC_IS(info, decoder_busiest_engine_rate, 100));
  /* The memory of the GPU is not known before the processes are */
  CHECK(DYNAMIC_UNSET(info, total_memory) && DYNAMIC_UNSET(info, used_memory));

  gpuinfo_tegra_get_running_processes(info);
  CHECK(info->processes_query_succeeded);
  CHECK(check_clients_fixture(info));
  /* The common code derives the memory of the GPU from its processes. The RAM is the one of the Xavier, not of the
   * machine running the test. */
  unsigned long long used = KiB(3756) + KiB(61440) + KiB(4096) + KiB(1024) + KiB(4194304);
  struct gpuinfo_dynamic_info *dynamic_info = &info->dynamic_info;
  SET_GPUINFO_DYNAMIC(dynamic_info, system_total_memory, KiB(31734472));
  SET_GPUINFO_DYNAMIC(dynamic_info, system_free_memory, KiB(17437212));
  gpuinfo_fix_shared_memory_from_process_info(info);
  CHECK(DYNAMIC_IS(info, used_memory, used));
  CHECK(DYNAMIC_IS(info, free_memory, KiB(17437212)) && DYNAMIC_IS(info, total_memory, used + KiB(17437212)));
  CHECK(!gpuinfo_get_memory_display(info, false).system_memory);

  /* Enumerating twice is refused instead of leaking the device. */
  LIST_HEAD(again);
  unsigned count = 1;
  CHECK(!gpuinfo_tegra_get_device_handles(&again, &count));
  CHECK(count == 0);

  /* A device that stops being monitored keeps no process: the common code would not free them at the end. */
  gpuinfo_tegra_set_monitored(info, false);
  CHECK(!info->processes && info->processes_count == 0 && info->processes_array_size == 0);
  gpuinfo_tegra_set_monitored(info, true);
  gpuinfo_tegra_get_running_processes(info);
  CHECK(info->processes_query_succeeded && check_clients_fixture(info));
  return true;
}

/* A user who is not root reads neither the power monitor nor debugfs: no power, no memory clock, and no claim about
 * the processes. */
static bool device_user_test(const char *root) {
  /* The tests may run as root, who reads files of any mode: the files are removed instead. */
  CHECK(remove_file(root, POWER "in1_label") && remove_file(root, POWER "in2_label"));
  CHECK(remove_file(root, POWER "in3_label") && remove_file(root, POWER "in7_label"));
  CHECK(remove_file(root, "nvmap/clients"));
  CHECK(remove_file(root, EMC_CLK "clk_rate") && remove_file(root, EMC_CLK "clk_max_rate"));
  CHECK(remove_file(root, EMC_BPMP "rate") && remove_file(root, EMC_BPMP "max_rate"));
  CHECK(remove_file(root, EMC_CAP "emc_iso_cap"));

  struct gpu_info *info = discover();
  CHECK(info);
  sweep_and_refresh(info);
  CHECK(DYNAMIC_IS(info, gpu_util_rate, 26));
  /* The clock of the memory is in debugfs. The highest one the power mode allows is not, but is not shown without
   * the clock: the interface would show it in its place. */
  CHECK(DYNAMIC_UNSET(info, mem_clock_speed) && DYNAMIC_UNSET(info, mem_clock_speed_max));
  CHECK(DYNAMIC_IS(info, encoder_rate, 20) && DYNAMIC_IS(info, decoder_rate, 50));
  CHECK(DYNAMIC_UNSET(info, power_draw));

  gpuinfo_tegra_get_running_processes(info);
  CHECK(!info->processes_query_succeeded);
  CHECK(info->processes_count == 0);
  /* Nothing is known of the memory of the GPU: the RAM of the system is shown. */
  struct gpuinfo_dynamic_info *dynamic_info = &info->dynamic_info;
  SET_GPUINFO_DYNAMIC(dynamic_info, system_total_memory, KiB(31734472));
  SET_GPUINFO_DYNAMIC(dynamic_info, system_free_memory, KiB(17437212));
  gpuinfo_fix_shared_memory_from_process_info(info);
  CHECK(DYNAMIC_UNSET(info, used_memory) && DYNAMIC_UNSET(info, total_memory));
  struct gpuinfo_memory_display display = gpuinfo_get_memory_display(info, false);
  CHECK(display.system_memory);
  CHECK(display.total_memory == KiB(31734472) && display.used_memory == KiB(31734472) - KiB(17437212));
  return true;
}

/* The clock of the memory: the rate of the firmware before the one Linux remembers, and as maximum the lowest of the
 * highest rate and of the limits that are set. A rate has no need of a maximum; a maximum is not shown alone. */
static bool memory_clock_test(const char *root) {
  struct gpu_info *info = discover();
  CHECK(info);
  /* The power mode limits the clock, for all its users or for the isochronous ones. */
  CHECK(write_file(root, EMC_CAP "emc", "1866000000\n"));
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(DYNAMIC_IS(info, mem_clock_speed, 1600) && DYNAMIC_IS(info, mem_clock_speed_max, 1866));
  CHECK(write_file(root, EMC_CAP "emc_iso_cap", "1600000000\n"));
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(DYNAMIC_IS(info, mem_clock_speed_max, 1600));
  /* A limit set through the clock framework */
  CHECK(write_file(root, EMC_CLK "clk_max_rate", "1331200000\n"));
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(DYNAMIC_IS(info, mem_clock_speed_max, 1331));
  /* The limits that are higher than the highest rate do not raise it. */
  CHECK(write_file(root, EMC_CLK "clk_max_rate", "4000000000\n") && write_file(root, EMC_CAP "emc", "3000000000\n"));
  CHECK(write_file(root, EMC_CAP "emc_iso_cap", "0\n"));
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(DYNAMIC_IS(info, mem_clock_speed_max, 2133));

  /* Without the debugfs of the firmware, the rate Linux remembers; without either, nothing. */
  CHECK(remove_file(root, EMC_BPMP "rate"));
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(DYNAMIC_IS(info, mem_clock_speed, 204) && DYNAMIC_IS(info, mem_clock_speed_max, 2133));
  CHECK(remove_file(root, EMC_CLK "clk_rate"));
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(DYNAMIC_UNSET(info, mem_clock_speed) && DYNAMIC_UNSET(info, mem_clock_speed_max));
  /* A rate without a maximum: a clock that is not set or not a number is no clock. */
  CHECK(write_file(root, EMC_BPMP "rate", "2132999999\n") && write_file(root, EMC_BPMP "max_rate", "0\n"));
  CHECK(write_file(root, EMC_CLK "clk_max_rate", "-1\n") && write_file(root, EMC_CAP "emc", "none\n"));
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(DYNAMIC_IS(info, mem_clock_speed, 2133) && DYNAMIC_UNSET(info, mem_clock_speed_max));
  return true;
}

/* Outside the initial PID namespace, the PIDs of the list are those of other processes: none is listed, and the list
 * that cannot be used leaves the RAM of the system to show. */
static bool pid_namespace_test(const char *root) {
  struct gpu_info *info = discover();
  CHECK(info);
  test_initial_pid_namespace = false;
  gpuinfo_tegra_get_running_processes(info);
  CHECK(!info->processes_query_succeeded && info->processes_count == 0);
  test_initial_pid_namespace = true;
  gpuinfo_tegra_get_running_processes(info);
  CHECK(info->processes_query_succeeded && info->processes_count == 4);
  /* A list cut short is no list either, and leaves nothing of what it held. */
  CHECK(write_file(root, "nvmap/clients", HEADER CLIENT));
  gpuinfo_tegra_get_running_processes(info);
  CHECK(!info->processes_query_succeeded && info->processes_count == 0);
  return true;
}

static bool set_counters(const char *root, unsigned long long busy, unsigned long long total) {
  char content[64];
  snprintf(content, sizeof(content), "%llu %llu\n", busy & TEGRA_COUNTER_MASK, total & TEGRA_COUNTER_MASK);
  return write_file(root, GPU "counters", content);
}

/* Sets the counters after some time and refreshes. The utilization shown, or -1 for none. */
static int refresh_counters(const char *root, struct gpu_info *info, uint64_t after, unsigned long long busy,
                            unsigned long long total) {
  test_now += after;
  if (!set_counters(root, busy, total))
    return -2;
  gpuinfo_tegra_refresh_dynamic_info(info);
  return DYNAMIC_UNSET(info, gpu_util_rate) ? -1 : (int)info->dynamic_info.gpu_util_rate;
}

#define M 1000000ULL

/* The utilization of the GPU between two refreshes, from its cycle counters, and the load file when they cannot tell.
 * The load file says 90%, which no difference of the counters below makes. */
static bool gpu_counters_test(const char *root) {
  struct gpu_info *info = discover();
  CHECK(info);
  CHECK(write_file(root, GPU "load", "900\n"));

  /* The counters of a Xavier running inference, read a second apart. The first refresh has nothing to compare. */
  CHECK(refresh_counters(root, info, 0, 1023223926, 148850519) == 90);
  CHECK(refresh_counters(root, info, SECOND, 1066626252, 355166034) == 21);
  CHECK(refresh_counters(root, info, SECOND, 1109386348, 561849374) == 21);
  CHECK(refresh_counters(root, info, SECOND, 1155177338, 769049829) == 22);
  CHECK(refresh_counters(root, info, SECOND, 1200544424, 977138802) == 22);
  /* A refresh that comes sooner or later is measured by its own time. */
  unsigned long long busy = 1200544424, total = 977138802;
  CHECK(refresh_counters(root, info, SECOND / 10, busy += 5 * M, total += 20700000) == 24);
  CHECK(refresh_counters(root, info, 3 * SECOND, busy += 62 * M, total += 621 * M) == 10);

  /* Both counters start again from zero when full. Busy for 50 of 207 million cycles a second, across the end of
   * each: the total one first, then the busy one. */
  CHECK(refresh_counters(root, info, SECOND, busy += 50 * M, total += 207 * M) == 24);
  CHECK(refresh_counters(root, info, SECOND, busy += 50 * M, total += 207 * M) == 24);
  CHECK(total + 207 * M > TEGRA_COUNTER_MASK);
  CHECK(refresh_counters(root, info, SECOND, busy += 50 * M, total += 207 * M) == 24);
  busy = TEGRA_COUNTER_MASK - 10 * M;
  CHECK(refresh_counters(root, info, SECOND, busy, total += 207 * M) == 90); /* Not what the busy counter did */
  CHECK(refresh_counters(root, info, SECOND, busy += 50 * M, total += 207 * M) == 24);
  /* A GPU that stays busy has both counters go on together. */
  CHECK(refresh_counters(root, info, SECOND, busy += 207 * M, total += 207 * M) == 100);

  /* The counters were reset just after the last read, and counted 17 of 207 million cycles since: the difference
   * looks like 7 busy cycles of 7, were it not for the time gone by. The load file is used, the rate of the counter
   * is forgotten, and the next difference is taken as it is. */
  busy &= TEGRA_COUNTER_MASK;
  total &= TEGRA_COUNTER_MASK;
  CHECK(refresh_counters(root, info, SECOND, busy += 7 * M, total += 7 * M) == 90);
  CHECK(refresh_counters(root, info, SECOND, busy += 20700000, total += 207 * M) == 10);
  /* The same after the GPU was off for most of a second: 10.7 million busy cycles of 10.7 million counted. */
  CHECK(refresh_counters(root, info, SECOND, busy += 10700000, total += 10700000) == 90);
  CHECK(refresh_counters(root, info, SECOND, busy += 20700000, total += 207 * M) == 10);
  /* The GPU was powered off and on: the counters are lower than before by what no second makes. */
  CHECK(refresh_counters(root, info, SECOND, busy = M, total = 9 * M) == 90);
  CHECK(refresh_counters(root, info, SECOND, busy += 20700000, total += 207 * M) == 10);
  /* Faster or slower than the counter runs by more than a quarter */
  CHECK(refresh_counters(root, info, SECOND, busy += 20700000, total += 280 * M) == 90);
  CHECK(refresh_counters(root, info, SECOND, busy += 20700000, total += 207 * M) == 10);
  CHECK(refresh_counters(root, info, SECOND, busy += 20700000, total += 150 * M) == 90);
  CHECK(refresh_counters(root, info, SECOND, busy += 20700000, total += 207 * M) == 10);
  /* More busy cycles than cycles: not a difference of one run of the counters. */
  CHECK(refresh_counters(root, info, SECOND, busy += 300 * M, total += 207 * M) == 90);
  /* The counters did not move: no cycle to divide by. */
  CHECK(refresh_counters(root, info, SECOND, busy, total) == 90);
  CHECK(refresh_counters(root, info, SECOND, busy += 20700000, total += 207 * M) == 10);

  /* So long that the counter may have gone round: at its rate, more than half its width. The same time is fine for
   * a counter that runs slower. */
  CHECK(refresh_counters(root, info, 6 * SECOND, busy += 124200000, total += 1242 * M) == 90);
  CHECK(refresh_counters(root, info, SECOND, busy += 2 * M, total += 20 * M) == 10);
  CHECK(refresh_counters(root, info, 6 * SECOND, busy += 12 * M, total += 120 * M) == 10);
  /* While its rate is not known, only reads that are close are compared. */
  CHECK(refresh_counters(root, info, SECOND, busy += 300 * M, total += 20 * M) == 90);
  CHECK(refresh_counters(root, info, TEGRA_COUNTERS_FIRST_INTERVAL_NS + 1, busy += 4 * M, total += 40 * M) == 90);
  CHECK(refresh_counters(root, info, TEGRA_COUNTERS_FIRST_INTERVAL_NS, busy += 4 * M, total += 40 * M) == 10);

  /* Powered off, the file reads "0 0" and the load file 0. The read before is not compared with the one after. */
  CHECK(write_file(root, GPU "load", "0\n"));
  CHECK(refresh_counters(root, info, SECOND, 0, 0) == 0);
  CHECK(write_file(root, GPU "load", "900\n"));
  CHECK(refresh_counters(root, info, SECOND, busy += M, total += 10 * M) == 90);
  CHECK(refresh_counters(root, info, SECOND, busy += M, total += 10 * M) == 10);
  /* A device that is not monitored for a while starts over. */
  gpuinfo_tegra_set_monitored(info, false);
  CHECK(refresh_counters(root, info, SECOND, busy += M, total += 10 * M) == 90);
  CHECK(refresh_counters(root, info, SECOND, busy += M, total += 10 * M) == 10);

  /* Not two counters of 31 bits. */
  const char *const not_counters[] = {"", "12\n", "12 x\n", "-1 5\n", "1 2 3\n", "2147483648 5\n", "5 2147483648\n"};
  for (unsigned i = 0; i < sizeof(not_counters) / sizeof(*not_counters); ++i) {
    test_now += SECOND;
    CHECK(write_file(root, GPU "counters", not_counters[i]));
    gpuinfo_tegra_refresh_dynamic_info(info);
    CHECK(DYNAMIC_IS(info, gpu_util_rate, 90));
    /* Neither is the next read compared with the one before them. */
    CHECK(refresh_counters(root, info, SECOND, busy += M, total += 10 * M) == 90);
    CHECK(refresh_counters(root, info, SECOND, busy += M, total += 10 * M) == 10);
  }
  /* A kernel without the file */
  CHECK(remove_file(root, GPU "counters"));
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(DYNAMIC_IS(info, gpu_util_rate, 90));
  /* More than the 1000 per mille of the GPU is no load, and nothing else is left. */
  CHECK(write_file(root, GPU "load", "1001\n"));
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(DYNAMIC_UNSET(info, gpu_util_rate));
  CHECK(!info->gpu_util_rate_measured);
  return true;
}

static void wait_ms(long milliseconds);

/* What the sampler thread does about the counters at one of its turns, after some time: the time until its next
 * read of them is due. */
static uint64_t thread_turn(const char *root, uint64_t after, unsigned long long busy, unsigned long long total) {
  test_now += after;
  if (!set_counters(root, busy, total))
    return 0;
  return tegra_sampler_counters_step(tegra_gpu->sampler);
}

/* Refreshes further apart than the counters can tell are measured by the reads of the sampler thread in between,
 * which it makes when nobody read the counters for tegra_counters_period_ns. The test makes the turns of the thread
 * itself. The counter runs at 207 million cycles a second, as on the Xavier, and goes round in about 10 s. */
static bool counters_long_refresh_test(const char *root) {
  struct gpu_info *info = discover();
  CHECK(info);
  CHECK(write_file(root, GPU "load", "900\n"));
  CHECK(tegra_counters_period_ns == 1500 * M && tegra_counters_period_ns < TEGRA_COUNTERS_FIRST_INTERVAL_NS);
  unsigned long long busy = 1000 * M, total = 2000 * M;

  /* Refreshes 2.5 s apart, as with -d 25. Without the thread the first difference is too far apart to be used. */
  CHECK(refresh_counters(root, info, 0, busy, total) == 90);
  CHECK(refresh_counters(root, info, 2500 * M, busy += 51750000, total += 517500000) == 90);
  CHECK(refresh_counters(root, info, 2500 * M, busy += 51750000, total += 517500000) == 90);
  /* With it: a read 1.5 s after the refresh, which learns the rate, then the refresh 1 s later. */
  CHECK(thread_turn(root, 1500 * M, busy += 31050000, total += 310500000) == tegra_counters_period_ns);
  CHECK(refresh_counters(root, info, SECOND, busy += 20700000, total += 207 * M) == 10);
  CHECK(thread_turn(root, 1500 * M, busy += 31050000, total += 310500000) == tegra_counters_period_ns);
  CHECK(refresh_counters(root, info, SECOND, busy += 20700000, total += 207 * M) == 10);

  /* The thread does not read the counters a refresh read less than tegra_counters_period_ns ago: it says when it
   * will, and what it would have read is not counted. */
  CHECK(thread_turn(root, 500 * M, busy, total) == SECOND);
  CHECK(thread_turn(root, 900 * M, busy, total) == 100 * M);
  CHECK(refresh_counters(root, info, 100 * M, busy += 31050000, total += 310500000) == 10);

  /* A refresh 31.5 s after the last one, in which the counters went round three times: busy 10% for 15 s, then
   * 50% for 16.5 s, 2018.25 of 6520.5 million cycles. */
  unsigned long long first_total = total;
  for (unsigned i = 0; i < 20; ++i) {
    unsigned long long busy_step = i < 10 ? 31050000 : 155250000;
    CHECK(thread_turn(root, 1500 * M, busy += busy_step, total += 310500000) == tegra_counters_period_ns);
  }
  CHECK(refresh_counters(root, info, 1500 * M, busy += 155250000, total += 310500000) == 31);
  CHECK(total - first_total > 3 * TEGRA_COUNTER_MASK);

  /* The counters were reset between two reads of the thread: that difference is left out, the next one is taken
   * as it is, and the refresh has the others. */
  CHECK(thread_turn(root, 1500 * M, busy += 31050000, total += 310500000) == tegra_counters_period_ns);
  CHECK(thread_turn(root, 1500 * M, busy = 3 * M, total = 7 * M) == tegra_counters_period_ns);
  CHECK(thread_turn(root, 1500 * M, busy += 31050000, total += 310500000) == tegra_counters_period_ns);
  CHECK(refresh_counters(root, info, 1500 * M, busy += 31050000, total += 310500000) == 10);

  /* A read the other reader made before the last one is not counted: here, one of the thread that took its time. */
  CHECK(refresh_counters(root, info, SECOND, busy += 20700000, total += 207 * M) == 10);
  struct tegra_counters before = tegra_gpu->sampler->counters;
  tegra_counters_add(&tegra_gpu->sampler->counters, true, busy + 207 * M, total + 207 * M, test_now - 1);
  CHECK(!memcmp(&before, &tegra_gpu->sampler->counters, sizeof(before)));

  /* The thread and a refresh read at the same moment while the rate is not known (here after "0 0"), the thread taking
   * the earlier time and reading last: the later time gets the earlier counters. Going back by 5 million cycles reads
   * as going forward by almost 2^31, which is not used. The GPU is idle, so that the busy counter does not tell. */
  struct tegra_counters *counters = &tegra_gpu->sampler->counters;
  test_now += SECOND;
  tegra_counters_add(counters, true, 0, 0, test_now);
  test_now += SECOND;
  tegra_counters_add(counters, true, busy, total + 10 * M, test_now);
  tegra_counters_add(counters, true, busy, total + 5 * M, test_now + 1000);
  CHECK(counters->busy_sum == 0 && counters->total_sum == 0 && counters->total_cycles_per_ns == 0.);
  unsigned taken;
  CHECK(!tegra_counters_take(counters, &taken));
  total += 5 * M;
  test_now += 1000;

  /* The GPU was powered off while the thread was waiting: neither its read nor the next refresh compares "0 0". */
  CHECK(write_file(root, GPU "load", "0\n"));
  CHECK(thread_turn(root, 1500 * M, 0, 0) == tegra_counters_period_ns);
  CHECK(refresh_counters(root, info, SECOND, 0, 0) == 0);
  return true;
}

/* The thread reads the counters by itself when the refreshes leave them alone, also without any video engine to
 * read. */
static bool counters_thread_test(const char *root) {
  struct gpu_info *info = discover();
  CHECK(info);
  tegra_clock_ns = tegra_monotonic_ns;
  tegra_sampler_interval_ns = 1000000;
  tegra_counters_period_ns = 2 * M;
  CHECK(tegra_gpu->sampler->has_counters);
  tegra_gpu->sampler->engines[TEGRA_ENCODER].count = tegra_gpu->sampler->engines[TEGRA_DECODER].count = 0;
  gpuinfo_tegra_refresh_dynamic_info(info);
  struct tegra_sampler *sampler = tegra_gpu->sampler;
  CHECK(sampler->started);
  pthread_mutex_lock(&sampler->lock);
  uint64_t refreshed = sampler->counters.last_read_ns;
  pthread_mutex_unlock(&sampler->lock);
  bool read = false;
  for (unsigned i = 0; i < 5000 && !read; ++i) {
    wait_ms(1);
    pthread_mutex_lock(&sampler->lock);
    read = sampler->counters.last_read_ns >= refreshed + tegra_counters_period_ns;
    pthread_mutex_unlock(&sampler->lock);
  }
  CHECK(read);
  /* A GPU without a counters file and without video engines has no thread. */
  gpuinfo_tegra_set_monitored(info, false);
  CHECK(remove_file(root, GPU "counters"));
  gpuinfo_tegra_shutdown();
  info = discover();
  CHECK(info && !tegra_gpu->sampler->has_counters);
  tegra_gpu->sampler->engines[TEGRA_ENCODER].count = tegra_gpu->sampler->engines[TEGRA_DECODER].count = 0;
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(!tegra_gpu->sampler->started && !tegra_gpu->sampler_failed);
  return true;
}

static bool set_engine_loads(const char *root, const char *nvenc, const char *nvenc1, const char *nvdec,
                             const char *nvdec1) {
  return write_file(root, NVENC "load", nvenc) && write_file(root, NVENC1 "load", nvenc1) &&
         write_file(root, NVDEC "load", nvdec) && write_file(root, NVDEC1 "load", nvdec1);
}

/* The load files of the video engines only cover a short time: a refresh reports the mean of the reads since the
 * previous one. The test does the reads of the sampler thread itself, with the load it chooses for each. */
static bool video_engines_test(const char *root) {
  struct gpu_info *info = discover();
  CHECK(info);
  /* A decoder on one camera stream is idle at most reads and busy at a few, the other one is steadily at 5%. The
   * busiest one is the one with the higher mean, not the one of the highest read. */
  const char *const nvdec_reads[16] = {"0\n", "0\n", "0\n", "230\n", "0\n", "0\n", "0\n", "0\n",
                                       "0\n", "4\n", "0\n", "0\n",   "0\n", "0\n", "0\n", "0\n"};
  for (unsigned i = 0; i < 16; ++i) {
    /* The encoders: eight reads of 4 and eight of 5 per mille are 0.45%, rounded once. */
    CHECK(
        set_engine_loads(root, i % 2 ? "4\n" : "5\n", i % 2 ? "5\n" : "4\n", nvdec_reads[i], i % 2 ? "60\n" : "40\n"));
    tegra_sampler_sweep(tegra_gpu->sampler);
  }
  gpuinfo_tegra_refresh_dynamic_info(info);
  /* (234 / 16 + 50) / 2 = 32.3 per mille */
  CHECK(DYNAMIC_IS(info, decoder_rate, 3) && DYNAMIC_IS(info, decoder_busiest_engine_rate, 5));
  CHECK(DYNAMIC_IS(info, encoder_rate, 0) && DYNAMIC_IS(info, encoder_busiest_engine_rate, 0));

  /* The reads of one refresh are not those of the next, and a refresh without a read has nothing to show. */
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(DYNAMIC_UNSET(info, encoder_rate) && DYNAMIC_UNSET(info, decoder_rate));
  CHECK(set_engine_loads(root, "1000\n", "1000\n", "0\n", "0\n"));
  sweep_and_refresh(info);
  CHECK(DYNAMIC_IS(info, encoder_rate, 100) && DYNAMIC_IS(info, encoder_busiest_engine_rate, 100));
  CHECK(DYNAMIC_IS(info, decoder_rate, 0) && DYNAMIC_IS(info, decoder_busiest_engine_rate, 0));

  /* A decoder that cannot be read may be the busy one: its reads and those of the other decoder in the same turn do
   * not count. The decoders have no rate, the encoders keep theirs. */
  CHECK(set_engine_loads(root, "100\n", "300\n", "0\n", "busy\n"));
  for (unsigned i = 0; i < 3; ++i)
    tegra_sampler_sweep(tegra_gpu->sampler);
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(DYNAMIC_UNSET(info, decoder_rate) && DYNAMIC_UNSET(info, decoder_busiest_engine_rate));
  CHECK(DYNAMIC_IS(info, encoder_rate, 20) && DYNAMIC_IS(info, encoder_busiest_engine_rate, 30));
  /* The turns in which it could be read are the ones that count: one read of 0 and 1000 here, not the three of the
   * other decoder. */
  tegra_sampler_sweep(tegra_gpu->sampler);
  CHECK(set_engine_loads(root, "100\n", "300\n", "0\n", "1000\n"));
  tegra_sampler_sweep(tegra_gpu->sampler);
  CHECK(set_engine_loads(root, "100\n", "300\n", "600\n", "-1\n"));
  sweep_and_refresh(info);
  CHECK(DYNAMIC_IS(info, decoder_rate, 50) && DYNAMIC_IS(info, decoder_busiest_engine_rate, 100));
  /* More than 1000 per mille is no load, however the kernel came to print it. */
  const char *const not_loads[] = {"1001\n", "4294967295\n", "-1\n", "\n", "", "0000000000000000000000000000001junk\n"};
  for (unsigned i = 0; i < sizeof(not_loads) / sizeof(*not_loads); ++i) {
    CHECK(set_engine_loads(root, "100\n", not_loads[i], "0\n", "1000\n"));
    sweep_and_refresh(info);
    CHECK(DYNAMIC_UNSET(info, encoder_rate) && DYNAMIC_UNSET(info, encoder_busiest_engine_rate));
    CHECK(DYNAMIC_IS(info, decoder_rate, 50));
  }
  /* It is back at the next refresh. */
  CHECK(set_engine_loads(root, "100\n", "300\n", "0\n", "1000\n"));
  sweep_and_refresh(info);
  CHECK(DYNAMIC_IS(info, encoder_rate, 20) && DYNAMIC_IS(info, decoder_rate, 50));

  /* A decoder that is bound without a load file to read is still one of the decoders: the other one, idle, does not
   * speak for both. */
  gpuinfo_tegra_shutdown();
  CHECK(remove_file(root, NVDEC1 "load") && write_file(root, NVDEC "load", "0\n"));
  info = discover();
  CHECK(info);
  CHECK(tegra_gpu->sampler->engines[TEGRA_DECODER].count == 2 && tegra_gpu->sampler->engines[TEGRA_ENCODER].count == 2);
  sweep_and_refresh(info);
  CHECK(DYNAMIC_UNSET(info, decoder_rate) && DYNAMIC_IS(info, encoder_rate, 20));
  /* Its load file is read once it is there. */
  CHECK(write_file(root, NVDEC1 "load", "500\n"));
  sweep_and_refresh(info);
  CHECK(DYNAMIC_IS(info, decoder_rate, 25) && DYNAMIC_IS(info, decoder_busiest_engine_rate, 50));

  /* A single encoder has no busiest one to tell from the average; a system without a decoder has no decoder rate. */
  gpuinfo_tegra_shutdown();
  CHECK(remove_file(root, NVENC1 "driver") && remove_file(root, NVDEC "driver") && remove_file(root, NVDEC1 "driver"));
  info = discover();
  CHECK(info);
  sweep_and_refresh(info);
  CHECK(DYNAMIC_IS(info, encoder_rate, 10) && DYNAMIC_UNSET(info, encoder_busiest_engine_rate));
  CHECK(DYNAMIC_UNSET(info, decoder_rate) && DYNAMIC_UNSET(info, decoder_busiest_engine_rate));

  /* A device left without a sampler, as when there was no memory for a new one, refreshes without it and gets one
   * again, with the engines it found. */
  tegra_sampler_free(tegra_gpu->sampler);
  tegra_gpu->sampler = NULL;
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(DYNAMIC_UNSET(info, encoder_rate));
  CHECK(tegra_gpu->sampler && tegra_gpu->sampler->engines[TEGRA_ENCODER].count == 1 &&
        tegra_gpu->sampler->engines[TEGRA_DECODER].count == 0);
  sweep_and_refresh(info);
  CHECK(DYNAMIC_IS(info, encoder_rate, 10));
  return true;
}

static void wait_ms(long milliseconds) {
  const struct timespec interval = {.tv_sec = 0, .tv_nsec = milliseconds * 1000000};
  nanosleep(&interval, NULL);
}

/* Waits for the sampler thread to have read every engine a number of times since the last refresh. */
static bool wait_for_sweeps(unsigned sweeps) {
  for (unsigned i = 0; i < 5000; ++i) {
    struct tegra_sampler *sampler = tegra_gpu->sampler;
    pthread_mutex_lock(&sampler->lock);
    bool done = sampler->engines[TEGRA_ENCODER].sweeps >= sweeps && sampler->engines[TEGRA_DECODER].sweeps >= sweeps;
    pthread_mutex_unlock(&sampler->lock);
    if (done)
      return true;
    wait_ms(1);
  }
  return false;
}

/* The sampler thread itself: started by the first refresh, read from by the next ones, stopped while the device is not
 * monitored and at shutdown. The loads do not change while it runs, so that it does not matter when it reads them. */
static bool sampler_thread_test(const char *root) {
  struct gpu_info *info = discover();
  CHECK(info);
  CHECK(set_engine_loads(root, "600\n", "200\n", "100\n", "100\n"));
  tegra_sampler_interval_ns = 1000000;
  CHECK(!tegra_gpu->sampler->started);
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(tegra_gpu->sampler->started && !tegra_gpu->sampler_failed);

  /* The reads of the thread are what the next refresh reports. */
  CHECK(wait_for_sweeps(8));
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(DYNAMIC_IS(info, encoder_rate, 40) && DYNAMIC_IS(info, encoder_busiest_engine_rate, 60));
  CHECK(DYNAMIC_IS(info, decoder_rate, 10) && DYNAMIC_IS(info, decoder_busiest_engine_rate, 10));
  CHECK(wait_for_sweeps(2));
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(DYNAMIC_IS(info, encoder_rate, 40) && DYNAMIC_IS(info, decoder_rate, 10));

  /* Not monitored: no thread, and nothing kept of what it read. */
  CHECK(wait_for_sweeps(2));
  gpuinfo_tegra_set_monitored(info, false);
  CHECK(tegra_gpu->sampler && !tegra_gpu->sampler->started);
  CHECK(tegra_gpu->sampler->engines[TEGRA_ENCODER].sweeps == 0 &&
        tegra_gpu->sampler->engines[TEGRA_DECODER].sweeps == 0);
  wait_ms(5);
  CHECK(tegra_gpu->sampler->engines[TEGRA_ENCODER].sweeps == 0);
  /* Monitored again: the next refresh starts it. */
  gpuinfo_tegra_set_monitored(info, true);
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(tegra_gpu->sampler->started);
  CHECK(wait_for_sweeps(2));
  /* The shutdown of on_xavier() stops it. */
  return true;
}

/* A read that does not come back holds up neither a refresh nor the end: the thread is waited for a moment, then left
 * with its sampler, which it frees when the read returns. A named pipe without a writer is a file whose opening
 * waits. */
static bool sampler_blocked_test(const char *root) {
  char pipe_path[PATH_MAX];
  CHECK(remove_file(root, NVDEC1 "load"));
  snprintf(pipe_path, sizeof(pipe_path), "%s/" NVDEC1 "load", root);
  CHECK(mkfifo(pipe_path, 0600) == 0);
  struct gpu_info *info = discover();
  CHECK(info);
  tegra_sampler_interval_ns = 1000000;
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(tegra_gpu->sampler->started);
  /* The encoders are read before the decoders: once they were, the thread is in the pipe. */
  struct tegra_sampler *sampler = tegra_gpu->sampler;
  for (unsigned i = 0; i < 5000; ++i) {
    pthread_mutex_lock(&sampler->lock);
    bool swept = sampler->engines[TEGRA_ENCODER].sweeps > 0;
    pthread_mutex_unlock(&sampler->lock);
    if (swept)
      break;
    wait_ms(1);
  }
  wait_ms(20);
  uint64_t before = tegra_monotonic_ns();
  for (unsigned i = 0; i < 3; ++i)
    gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(tegra_monotonic_ns() - before < SECOND / 4);
  CHECK(DYNAMIC_UNSET(info, decoder_rate));

  struct tegra_sampler *blocked = tegra_gpu->sampler;
  before = tegra_monotonic_ns();
  gpuinfo_tegra_set_monitored(info, false);
  uint64_t waited = tegra_monotonic_ns() - before;
  CHECK(waited >= TEGRA_SAMPLER_STOP_NS && waited < TEGRA_SAMPLER_STOP_NS + 2 * SECOND);
  /* The device has another sampler, with the same engines and no thread. */
  CHECK(tegra_gpu->sampler && tegra_gpu->sampler != blocked && !tegra_gpu->sampler->started);
  CHECK(tegra_gpu->sampler->engines[TEGRA_DECODER].count == 2);

  /* A writer lets the thread out of the pipe. It closes its files when it frees its sampler: the writer then has
   * no reader left. */
  int writer = open(pipe_path, O_WRONLY | O_NONBLOCK);
  CHECK(writer >= 0);
  struct pollfd reader_gone = {.fd = writer, .events = 0};
  int polled = poll(&reader_gone, 1, 5000);
  close(writer);
  CHECK(polled == 1 && (reader_gone.revents & POLLERR));
  wait_ms(50);
  return true;
}

/* Values that cannot be right, or files that went away, leave their field unset rather than showing a guess. */
static bool device_unreadable_test(const char *root) {
  struct gpu_info *info = discover();
  CHECK(info);

  CHECK(write_file(root, "hwmon/hwmon4/pwm1", "256\n"));
  CHECK(write_file(root, THERMAL "temp", "-1500\n"));
  /* A disabled rail has no current. */
  CHECK(remove_file(root, POWER "curr2_input"));
  /* The current clock went away: the maximum is still read. */
  CHECK(remove_file(root, DEVFREQ "cur_freq"));
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(DYNAMIC_UNSET(info, fan_speed) && DYNAMIC_IS(info, fan_rpm, 2164));
  CHECK(DYNAMIC_UNSET(info, gpu_temp));
  CHECK(DYNAMIC_UNSET(info, power_draw));
  CHECK(DYNAMIC_UNSET(info, gpu_clock_speed) && DYNAMIC_IS(info, gpu_clock_speed_max, 1377));

  /* A number that does not fit its line is not the number of its first digits. */
  CHECK(write_file(root, "hwmon/hwmon2/rpm", "0000000000000000000000000000001junk\n"));
  /* Numbers that fit neither their unit nor the field: 2^64 - 1 Hz, and 4294967296 degrees. */
  CHECK(write_file(root, DEVFREQ "max_freq", "18446744073709551615\n"));
  CHECK(write_file(root, THERMAL "temp", "4294967296000\n"));
  CHECK(write_file(root, POWER "curr2_input", "4294967295\n"));
  CHECK(write_file(root, POWER "in2_input", "4294967295\n"));
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(DYNAMIC_UNSET(info, fan_rpm));
  CHECK(DYNAMIC_UNSET(info, gpu_clock_speed_max));
  CHECK(DYNAMIC_UNSET(info, gpu_temp));
  CHECK(DYNAMIC_UNSET(info, power_draw));
  /* The largest that do */
  CHECK(write_file(root, DEVFREQ "max_freq", "4294967295499999\n"));
  CHECK(write_file(root, THERMAL "temp", "4294967295999\n"));
  CHECK(write_file(root, "hwmon/hwmon2/rpm", "4294967295"));
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(DYNAMIC_IS(info, gpu_clock_speed_max, UINT_MAX));
  CHECK(DYNAMIC_IS(info, gpu_temp, UINT_MAX));
  CHECK(DYNAMIC_IS(info, fan_rpm, UINT_MAX));

  /* A GPU whose load cannot be read is still the GPU of the system. */
  gpuinfo_tegra_shutdown();
  CHECK(remove_file(root, GPU "load") && remove_file(root, GPU "counters"));
  info = discover();
  CHECK(info);
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(DYNAMIC_UNSET(info, gpu_util_rate) && DYNAMIC_IS(info, gpu_clock_speed_max, UINT_MAX));
  /* The PWM duty is still the 256 of the start of the test, which is not one. */
  CHECK(DYNAMIC_UNSET(info, fan_speed) && DYNAMIC_IS(info, fan_rpm, UINT_MAX));
  return true;
}

/* The trip points are in no order, and one that cannot be read does not hide the others. */
static bool trip_points_test(const char *root) {
  CHECK(remove_file(root, THERMAL "trip_point_0_type"));
  CHECK(write_file(root, THERMAL "trip_point_1_temp", "95000\n"));
  CHECK(write_file(root, THERMAL "trip_point_3_type", "passive\n"));
  CHECK(write_file(root, THERMAL "trip_point_3_temp", "85999\n"));
  CHECK(write_file(root, THERMAL "trip_point_4_type", "passive\n"));
  CHECK(write_file(root, THERMAL "trip_point_4_temp", "90000\n"));
  CHECK(write_file(root, THERMAL "trip_point_5_type", "critical\n"));
  CHECK(write_file(root, THERMAL "trip_point_5_temp", "105000\n"));
  CHECK(write_file(root, THERMAL "trip_point_6_type", "critical\n"));
  CHECK(write_file(root, THERMAL "trip_point_6_temp", "4294967296000\n"));
  CHECK(write_file(root, THERMAL "trip_point_7_type", "critical\n"));
  CHECK(write_file(root, THERMAL "trip_point_8_type", "passive\n"));
  CHECK(write_file(root, THERMAL "trip_point_8_temp", "-5000\n"));
  /* Not the names of a trip point: the temperature of each is the one of point 0 or 10, were it read as one. */
  CHECK(write_file(root, THERMAL "trip_point_0_temp", "1000\n") &&
        write_file(root, THERMAL "trip_point_10_temp", "1000\n"));
  CHECK(write_file(root, THERMAL "trip_point_10_type_old", "passive\n"));
  CHECK(write_file(root, THERMAL "trip_point_4294967296_type", "passive\n"));
  CHECK(write_file(root, THERMAL "trip_point__type", "passive\n"));
  CHECK(write_file(root, THERMAL "trip_point_+10_type", "passive\n"));
  CHECK(write_file(root, THERMAL "trip_point_ 10_type", "passive\n"));
  /* A number of any length is the name of a trip point, and its temperature is in the file of the same number. */
  CHECK(write_file(root, THERMAL "trip_point_18446744073709551616_type", "critical\n"));
  CHECK(write_file(root, THERMAL "trip_point_18446744073709551616_temp", "104000\n"));
  struct gpu_info *info = discover();
  CHECK(info);
  CHECK(STATIC_IS(info, temperature_slowdown_threshold, 85) && STATIC_IS(info, temperature_shutdown_threshold, 104));
  return true;
}

/* The numbers of the hwmon devices and of the thermal zones change when a driver is bound again. A value is only read
 * from a device that is still the one it was found as. */
static bool sensors_renumbered_test(const char *root) {
  struct gpu_info *info = discover();
  CHECK(info);
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(DYNAMIC_IS(info, power_draw, 23960) && DYNAMIC_IS(info, gpu_temp, 57) && DYNAMIC_IS(info, fan_rpm, 2164));

  /* hwmon3 is now another monitor with the same files, and the one of the GPU is hwmon6, on its first channel. */
  CHECK(write_file(root, POWER "name", "ina3221\n") && write_file(root, POWER "in2_label", "CV\n"));
  CHECK(write_file(root, "hwmon/hwmon6/name", "ina3221\n"));
  CHECK(write_file(root, "hwmon/hwmon6/in1_label", "GPU\n"));
  CHECK(write_file(root, "hwmon/hwmon6/in1_input", "19000\n"));
  CHECK(write_file(root, "hwmon/hwmon6/curr1_input", "64\n"));
  /* The zones of the CPU and of the GPU swapped their numbers: the temperature and the trip points are those of
   * the other directory now, which has one passive trip point and no critical one. */
  CHECK(write_file(root, "thermal/thermal_zone0/type", "GPU-therm\n"));
  CHECK(write_file(root, THERMAL "type", "CPU-therm\n"));
  /* The tachometer is gone, and what took its number is not one. */
  CHECK(write_file(root, "hwmon/hwmon2/name", "nvme\n"));
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(DYNAMIC_IS(info, power_draw, 1216));
  CHECK(DYNAMIC_IS(info, gpu_temp, 61));
  CHECK(STATIC_IS(info, temperature_slowdown_threshold, 85) && STATIC_UNSET(info, temperature_shutdown_threshold));
  CHECK(DYNAMIC_UNSET(info, fan_rpm) && DYNAMIC_IS(info, fan_speed, 47));
  /* The PWM fan driver of Linux has the speed itself, where there is no tachometer device. */
  CHECK(write_file(root, "hwmon/hwmon4/fan1_input", "1830\n"));
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(DYNAMIC_IS(info, fan_rpm, 1830));

  /* No rail of the GPU and no zone any more: no power, temperature or threshold, rather than those of another
   * rail or zone. */
  CHECK(write_file(root, "hwmon/hwmon6/in1_label", "SYS5V\n"));
  CHECK(write_file(root, "thermal/thermal_zone0/type", "AUX-therm\n"));
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(DYNAMIC_UNSET(info, power_draw) && DYNAMIC_UNSET(info, gpu_temp));
  CHECK(STATIC_UNSET(info, temperature_slowdown_threshold) && STATIC_UNSET(info, temperature_shutdown_threshold));
  /* They are found when they come back, also a zone that was not there at the start. */
  CHECK(write_file(root, "hwmon/hwmon2/name", "pwm_tach\n") && write_file(root, POWER "in2_label", "GPU\n"));
  CHECK(write_file(root, THERMAL "type", "GPU-therm\n"));
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(DYNAMIC_IS(info, power_draw, 23960) && DYNAMIC_IS(info, fan_rpm, 2164) && DYNAMIC_IS(info, gpu_temp, 57));
  CHECK(STATIC_IS(info, temperature_slowdown_threshold, 92) && STATIC_IS(info, temperature_shutdown_threshold, 98));

  /* The names NVIDIA documents for Orin: the zone of L4T R36 and the rail of AGX Orin. A rail the GPU shares with
   * the CPU is not its power. */
  CHECK(write_file(root, THERMAL "type", "gpu-thermal\n") && write_file(root, POWER "in2_label", "VDD_GPU_SOC\n"));
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(DYNAMIC_IS(info, power_draw, 23960) && DYNAMIC_IS(info, gpu_temp, 57));
  CHECK(write_file(root, POWER "in2_label", "VDD_CPU_GPU_CV\n"));
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(DYNAMIC_UNSET(info, power_draw));
  return true;
}

/* A rail of the GPU alone is preferred to the one the GPU shares with the rest of the SoC, as on AGX Orin, which is
 * only used without it. Monitors are read in the order of their directory: there is one with the shared rail before
 * the one of the GPU, and one after. */
static bool power_rail_test(const char *root) {
  static const char *const shared[] = {"hwmon/hwmon0", "hwmon/hwmon9"};
  char file[64];
  for (unsigned i = 0; i < sizeof(shared) / sizeof(*shared); ++i) {
    static const char *const files[][2] = {
        {"name", "ina3221\n"}, {"in1_label", "VDD_GPU_SOC\n"}, {"in1_input", "19000\n"}, {"curr1_input", "100\n"}};
    for (unsigned j = 0; j < sizeof(files) / sizeof(*files); ++j) {
      snprintf(file, sizeof(file), "%s/%s", shared[i], files[j][0]);
      CHECK(write_file(root, file, files[j][1]));
    }
  }
  struct gpu_info *info = discover();
  CHECK(info);
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(DYNAMIC_IS(info, power_draw, 23960));
  /* Without the rail of the GPU alone, as on AGX Orin: the one of the GPU and the SoC, 19000 mV x 100 mA. */
  CHECK(write_file(root, POWER "in2_label", "CV\n"));
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(DYNAMIC_IS(info, power_draw, 1900));
  /* A rail shared with the CPU, as on Orin NX, is not the power of the GPU. */
  for (unsigned i = 0; i < sizeof(shared) / sizeof(*shared); ++i) {
    snprintf(file, sizeof(file), "%s/in1_label", shared[i]);
    CHECK(write_file(root, file, "VDD_CPU_GPU_CV\n"));
  }
  gpuinfo_tegra_refresh_dynamic_info(info);
  CHECK(DYNAMIC_UNSET(info, power_draw));
  return true;
}

/* Any chip of nvgpu is shown by its chip name; several GPUs make one device; a system without a GPU bound to the
 * driver, or without the driver, has none. */
static bool device_other_test(const char *root) {
  CHECK(write_file(root, GPU "uevent", "DRIVER=gk20a\nOF_COMPATIBLE_N=1\nOF_COMPATIBLE_0=nvidia,ga10b\n"));
  struct gpu_info *info = discover();
  CHECK(info);
  CHECK(!strcmp(info->static_info.device_name, "NVIDIA Tegra (ga10b)"));
  gpuinfo_tegra_shutdown();

  /* No compatible, or one that does not fit: no part of a name is shown. */
  CHECK(write_file(root, GPU "uevent", "DRIVER=gk20a\nOF_COMPATIBLE_N=0\n"));
  info = discover();
  CHECK(info);
  CHECK(!strcmp(info->static_info.device_name, "NVIDIA Tegra"));
  gpuinfo_tegra_shutdown();
  CHECK(write_file(root, GPU "uevent", "OF_COMPATIBLE_0=nvidia,a-chip-name-that-does-not-fit-the-field\n"));
  info = discover();
  CHECK(info);
  CHECK(!strcmp(info->static_info.device_name, "NVIDIA Tegra"));
  gpuinfo_tegra_shutdown();

  /* The sensors, the video engines and the memory are those of the SoC: with two GPUs, the first one by its name is
   * the one reported, whatever the order of the directory. */
  CHECK(add_gpu(root, "18000000.gv11b", "nvidia,gv11b") && add_gpu(root, "16000000.gp10b", "nvidia,gp10b"));
  info = discover();
  CHECK(info);
  CHECK(!strcmp(info->static_info.device_name, "NVIDIA Tegra (gp10b)"));
  gpuinfo_tegra_shutdown();

  /* The driver is there without a device: nothing is listed. */
  CHECK(remove_file(root, "drivers/gk20a/17000000.gv11b") && remove_file(root, "drivers/gk20a/18000000.gv11b"));
  CHECK(remove_file(root, "drivers/gk20a/16000000.gp10b"));
  LIST_HEAD(devices);
  unsigned count = 1;
  CHECK(gpuinfo_tegra_init());
  CHECK(gpuinfo_tegra_get_device_handles(&devices, &count));
  CHECK(count == 0 && list_empty(&devices) && !tegra_gpu);

  CHECK(remove_file(root, "drivers/gk20a/uevent") && remove_file(root, "drivers/gk20a/bind"));
  CHECK(remove_file(root, "drivers/gk20a/module") && remove_file(root, "drivers/gk20a"));
  CHECK(!gpuinfo_tegra_init());
  return true;
}

static bool device_root(void) { return on_xavier(device_root_test); }
static bool device_user(void) { return on_xavier(device_user_test); }
static bool memory_clock(void) { return on_xavier(memory_clock_test); }
static bool pid_namespace(void) { return on_xavier(pid_namespace_test); }
static bool gpu_counters(void) { return on_xavier(gpu_counters_test); }
static bool counters_long_refresh(void) { return on_xavier(counters_long_refresh_test); }
static bool counters_thread(void) { return on_xavier(counters_thread_test); }
static bool video_engines(void) { return on_xavier(video_engines_test); }
static bool sampler_thread(void) { return on_xavier(sampler_thread_test); }
static bool sampler_blocked(void) { return on_xavier(sampler_blocked_test); }
static bool device_unreadable(void) { return on_xavier(device_unreadable_test); }
static bool trip_points(void) { return on_xavier(trip_points_test); }
static bool sensors_renumbered(void) { return on_xavier(sensors_renumbered_test); }
static bool device_other(void) { return on_xavier(device_other_test); }
static bool power_rail(void) { return on_xavier(power_rail_test); }

int main(int argc, char **argv) {
  const struct {
    const char *name;
    bool (*run)(void);
  } tests[] = {
      {"nvmap_clients", nvmap_clients},
      {"nvmap_incomplete", nvmap_incomplete},
      {"nvmap_stale_pid", nvmap_stale_pid},
      {"nvmap_client_line", nvmap_client_line},
      {"device_root", device_root},
      {"device_user", device_user},
      {"memory_clock", memory_clock},
      {"pid_namespace", pid_namespace},
      {"gpu_counters", gpu_counters},
      {"counters_long_refresh", counters_long_refresh},
      {"counters_thread", counters_thread},
      {"video_engines", video_engines},
      {"sampler_thread", sampler_thread},
      {"sampler_blocked", sampler_blocked},
      {"device_unreadable", device_unreadable},
      {"trip_points", trip_points},
      {"sensors_renumbered", sensors_renumbered},
      {"device_other", device_other},
      {"power_rail", power_rail},
  };
  /* The processes of the client lists of the tests */
  tegra_proc_dir = TEGRA_FIXTURE_DIR "/proc";
  for (unsigned i = 0; argc == 2 && i < sizeof(tests) / sizeof(*tests); ++i)
    if (!strcmp(argv[1], tests[i].name))
      return tests[i].run() ? EXIT_SUCCESS : EXIT_FAILURE;
  fprintf(stderr, "Unknown test case\n");
  return EXIT_FAILURE;
}
