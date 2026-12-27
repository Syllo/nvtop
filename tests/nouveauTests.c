/* SPDX-License-Identifier: GPL-3.0-or-later */

/* Exercise the nouveau parsing helpers without a nouveau GPU. */
#include <errno.h>
#include <stdbool.h>
#include <stdint.h>
#include <sys/ioctl.h>

/* GETPARAM answers of a fake kernel, when enabled: a value or an errno per
   parameter. Otherwise the real ioctl runs (on the fixture's regular file). */
static struct {
  bool enabled;
  int fb_size_errno, vram_used_errno;
  uint64_t fb_size, vram_used;
  unsigned fb_size_calls, vram_used_calls;
} fake_getparam;

static int fake_ioctl(int fd, unsigned long request, void *arg);
#define NOUVEAU_IOCTL fake_ioctl
#include "../src/extract_gpuinfo_nouveau.c"

static int fake_ioctl(int fd, unsigned long request, void *arg) {
  if (!fake_getparam.enabled)
    return ioctl(fd, request, arg);
  struct drm_nouveau_getparam *getparam = arg;
  int error = 0;
  if (getparam->param == NOUVEAU_GETPARAM_FB_SIZE) {
    fake_getparam.fb_size_calls++;
    error = fake_getparam.fb_size_errno;
    getparam->value = fake_getparam.fb_size;
  } else if (getparam->param == NOUVEAU_GETPARAM_VRAM_USED) {
    fake_getparam.vram_used_calls++;
    error = fake_getparam.vram_used_errno;
    getparam->value = fake_getparam.vram_used;
  } else {
    error = EINVAL;
  }
  if (error) {
    errno = error;
    return -1;
  }
  return 0;
}

#include <ftw.h>
#include <sys/stat.h>
#include <unistd.h>

#define CHECK(condition)                                                                                               \
  do {                                                                                                                 \
    if (!(condition)) {                                                                                                \
      fprintf(stderr, "%s:%d: %s\n", __FILE__, __LINE__, #condition);                                                  \
      return false;                                                                                                    \
    }                                                                                                                  \
  } while (0)

#define DYNAMIC_IS(info, field, expected)                                                                              \
  (GPUINFO_DYNAMIC_FIELD_VALID(&(info)->dynamic_info, field) && (info)->dynamic_info.field == (expected))
#define DYNAMIC_UNSET(info, field) (!GPUINFO_DYNAMIC_FIELD_VALID(&(info)->dynamic_info, field))

static bool parse_pstate(const char *text, struct gpu_info *info) {
  FILE *file = tmpfile();
  if (!file)
    return false;
  fputs(text, file);
  rewind(file);
  nouveau_parse_pstate(file, &info->dynamic_info);
  fclose(file);
  return true;
}

static bool pstate_clocks(void) {
  struct gpu_info info = {0};
  CHECK(parse_pstate("00: core 139-1395 MHz memory 405-2004 MHz\n"
                     "01: core 139-1395 MHz memory 405-2004 MHz AC *\n"
                     "AC: core 139 MHz memory 405 MHz\n",
                     &info));
  CHECK(DYNAMIC_IS(&info, gpu_clock_speed, 139));
  CHECK(DYNAMIC_IS(&info, gpu_clock_speed_max, 1395));
  CHECK(DYNAMIC_IS(&info, mem_clock_speed, 405));
  CHECK(DYNAMIC_IS(&info, mem_clock_speed_max, 2004));
  return true;
}

static bool pstate_dc_and_flags(void) {
  struct gpu_info info = {0};
  CHECK(parse_pstate("00: core 300 MHz memory 800 MHz\n"
                     "01: core 500-1400 MHz memory 800-2000 MHz DC\n"
                     "--: core 1200 MHz memory 1900 MHz\n",
                     &info));
  CHECK(DYNAMIC_IS(&info, gpu_clock_speed, 1200));
  CHECK(DYNAMIC_IS(&info, gpu_clock_speed_max, 1400));
  CHECK(DYNAMIC_IS(&info, mem_clock_speed, 1900));
  CHECK(DYNAMIC_IS(&info, mem_clock_speed_max, 2000));

  memset(&info, 0, sizeof(info));
  CHECK(parse_pstate("DC: core 450 MHz memory 900 MHz AC\n", &info));
  CHECK(DYNAMIC_IS(&info, gpu_clock_speed, 450));
  CHECK(DYNAMIC_IS(&info, mem_clock_speed, 900));
  CHECK(DYNAMIC_UNSET(&info, gpu_clock_speed_max));
  CHECK(DYNAMIC_UNSET(&info, mem_clock_speed_max));
  return true;
}

static bool pstate_extra_clocks(void) {
  struct gpu_info info = {0};
  CHECK(parse_pstate("00: core 139-1395 MHz memory 405-2004 MHz video 100-500 MHz\n"
                     "AC: core 139 MHz memory 405 MHz video 500 MHz vdec 300 MHz video 400 MHz\n",
                     &info));
  CHECK(DYNAMIC_IS(&info, gpu_clock_speed, 139));
  CHECK(DYNAMIC_IS(&info, mem_clock_speed, 405));
  CHECK(IS_VALID(gpuinfo_extra_clocks_valid, info.dynamic_info.valid));
  CHECK(info.dynamic_info.extra_clock_count == 2);
  CHECK(!strcmp(info.dynamic_info.extra_clocks[0].name, "video"));
  CHECK(info.dynamic_info.extra_clocks[0].speed == 500);
  CHECK(!strcmp(info.dynamic_info.extra_clocks[1].name, "vdec"));
  CHECK(info.dynamic_info.extra_clocks[1].speed == 300);
  return true;
}

static bool pstate_current_only(void) {
  struct gpu_info info = {0};
  CHECK(parse_pstate("AC: core 500 MHz memory 1000 MHz\n", &info));
  CHECK(DYNAMIC_IS(&info, gpu_clock_speed, 500));
  CHECK(DYNAMIC_IS(&info, mem_clock_speed, 1000));
  /* There is no pstate line to give a maximum. */
  CHECK(DYNAMIC_UNSET(&info, gpu_clock_speed_max));
  CHECK(DYNAMIC_UNSET(&info, mem_clock_speed_max));
  return true;
}

static bool pstate_malformed(void) {
  struct gpu_info info = {0};
  CHECK(parse_pstate("not a pstate line\n"
                     "garbage: core 100 MHz\n"
                     "00: core 100-200 mV memory 400-800 MHz unknown\n"
                     "00: core 900-100 MHz memory x-1000 MHz\n"
                     "AC: core 350 MHz memory 700 MHz\n"
                     "trailing words\n",
                     &info));
  CHECK(DYNAMIC_IS(&info, gpu_clock_speed, 350));
  CHECK(DYNAMIC_IS(&info, mem_clock_speed, 700));
  /* The only valid pstate clock is memory 800. */
  CHECK(DYNAMIC_UNSET(&info, gpu_clock_speed_max));
  CHECK(DYNAMIC_IS(&info, mem_clock_speed_max, 800));
  return true;
}

/* nouveau prints 0 MHz for a clock it cannot read: it stays unknown. */
static bool pstate_zero_clock(void) {
  struct gpu_info info = {0};
  CHECK(parse_pstate("AC: core 0 MHz memory 0 MHz video 0 MHz\n", &info));
  CHECK(DYNAMIC_UNSET(&info, gpu_clock_speed));
  CHECK(DYNAMIC_UNSET(&info, mem_clock_speed));
  CHECK(!IS_VALID(gpuinfo_extra_clocks_valid, info.dynamic_info.valid) || info.dynamic_info.extra_clock_count == 0);
  /* A later current line can still give them. */
  CHECK(parse_pstate("AC: core 0 MHz memory 0 MHz\n"
                     "--: core 600 MHz memory 1200 MHz\n",
                     &info));
  CHECK(DYNAMIC_IS(&info, gpu_clock_speed, 600));
  CHECK(DYNAMIC_IS(&info, mem_clock_speed, 1200));
  return true;
}

static bool model_names(void) {
  struct gpuinfo_static_info static_info = {0};
  nouveau_set_model_names("GP106 [GeForce GTX 1060 6GB]", &static_info);
  CHECK(GPUINFO_STATIC_FIELD_VALID(&static_info, device_name));
  CHECK(!strcmp(static_info.device_name, "GeForce GTX 1060 6GB"));
  CHECK(GPUINFO_STATIC_FIELD_VALID(&static_info, device_architecture));
  CHECK(!strcmp(static_info.device_architecture, "GP106"));

  memset(&static_info, 0, sizeof(static_info));
  nouveau_set_model_names("  GA102  [ GeForce RTX 3090 ] ", &static_info);
  CHECK(!strcmp(static_info.device_name, "GeForce RTX 3090"));
  CHECK(!strcmp(static_info.device_architecture, "GA102"));

  memset(&static_info, 0, sizeof(static_info));
  nouveau_set_model_names("Some NVIDIA model", &static_info);
  CHECK(!strcmp(static_info.device_name, "Some NVIDIA model"));
  CHECK(!GPUINFO_STATIC_FIELD_VALID(&static_info, device_architecture));

  memset(&static_info, 0, sizeof(static_info));
  nouveau_set_model_names(NULL, &static_info);
  CHECK(!strcmp(static_info.device_name, "NVIDIA GPU"));
  CHECK(!GPUINFO_STATIC_FIELD_VALID(&static_info, device_architecture));
  return true;
}

static bool sysfs_integer(void) {
  char root[] = "/tmp/nvtop-nouveau-XXXXXX";
  CHECK(mkdtemp(root));
  char path[PATH_MAX];
  snprintf(path, sizeof(path), "%s/value", root);
  FILE *file = fopen(path, "w");
  CHECK(file);
  fputs(" 123\n", file);
  fclose(file);
  unsigned value = 0;
  CHECK(!nouveau_read_uint(root, "missing", &value));
  CHECK(nouveau_read_uint(root, "value", &value));
  CHECK(value == 123);
  file = fopen(path, "w");
  CHECK(file);
  fputs("-1\n", file);
  fclose(file);
  CHECK(!nouveau_read_uint(root, "value", &value));
  file = fopen(path, "w");
  CHECK(file);
  fputs("12x\n", file);
  fclose(file);
  CHECK(!nouveau_read_uint(root, "value", &value));
  remove(path);
  rmdir(root);
  return true;
}

static bool fdinfo_client(void) {
  FILE *file = tmpfile();
  CHECK(file);
  fputs("pos:\t0\nflags:\t02100002\nmnt_id:\t42\nino:\t278\n", file);
  rewind(file);
  struct gpu_info info = {0};
  struct gpu_process process = {.pid = 1234, .type = gpu_process_graphical};
  CHECK(parse_drm_fdinfo_nouveau(&info, file, &process));
  CHECK(process.type == gpu_process_unknown);
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(&process, gpu_usage));
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(&process, gpu_memory_usage));
  fclose(file);
  return true;
}

static bool write_attr(const char *directory, const char *file, const char *value) {
  char path[PATH_MAX];
  if (!nouveau_make_path(path, sizeof(path), directory, file))
    return false;
  FILE *fp = fopen(path, "w");
  if (!fp)
    return false;
  fputs(value, fp);
  return fclose(fp) == 0;
}

static int remove_entry(const char *path, const struct stat *sb, int type, struct FTW *ftw) {
  (void)sb;
  (void)type;
  (void)ftw;
  return remove(path);
}

static void remove_tree(const char *root) { (void)nftw(root, remove_entry, 8, FTW_DEPTH | FTW_PHYS); }

/* A fixture GPU: driver_path with power/ and drm/card1/, hwmon_path and
   card_path in a temporary directory, without a render node or a pstate file. */
struct fixture {
  char root[64];
  struct gpu_info_nouveau gpu;
};

static bool fixture_setup(struct fixture *fixture) {
  memset(fixture, 0, sizeof(*fixture));
  snprintf(fixture->root, sizeof(fixture->root), "/tmp/nvtop-nouveau-XXXXXX");
  if (!mkdtemp(fixture->root))
    return false;
  struct gpu_info_nouveau *gpu = &fixture->gpu;
  gpu->drm_fd = -1;
  /* Past the hold at the start of nvtop */
  gpu->pacing.past_start = true;
  snprintf(gpu->driver_path, sizeof(gpu->driver_path), "%s/pci", fixture->root);
  snprintf(gpu->hwmon_path, sizeof(gpu->hwmon_path), "%s/hwmon", fixture->root);
  snprintf(gpu->card_path, sizeof(gpu->card_path), "%s/card1", fixture->root);
  char power[PATH_MAX], drm[PATH_MAX], card[PATH_MAX];
  if (!nouveau_make_path(power, sizeof(power), gpu->driver_path, "power") ||
      !nouveau_make_path(drm, sizeof(drm), gpu->driver_path, "drm") ||
      !nouveau_make_path(card, sizeof(card), drm, "card1"))
    return false;
  if (mkdir(gpu->driver_path, 0700) || mkdir(power, 0700) || mkdir(drm, 0700) || mkdir(card, 0700) ||
      mkdir(gpu->hwmon_path, 0700) || mkdir(gpu->card_path, 0700))
    return false;
  gpu->sysfs_fd = open(gpu->driver_path, O_RDONLY | O_DIRECTORY | O_CLOEXEC);
  return gpu->sysfs_fd >= 0;
}

/* A connector of the card, in the sysfs directory of the GPU. */
static bool make_connector(struct gpu_info_nouveau *gpu, char *connector, size_t size) {
  return nouveau_make_path(connector, size, gpu->driver_path, "drm/card1/card1-HDMI-A-1") && !mkdir(connector, 0700);
}

static bool hwmon_sensors(void) {
  struct fixture fixture;
  CHECK(fixture_setup(&fixture));
  struct gpu_info_nouveau *gpu = &fixture.gpu;
  CHECK(write_attr(gpu->hwmon_path, "temp1_input", "54000\n"));
  CHECK(write_attr(gpu->hwmon_path, "pwm1", "40\n"));
  CHECK(write_attr(gpu->hwmon_path, "pwm1_max", "80\n"));
  CHECK(write_attr(gpu->hwmon_path, "power1_input", "45000000\n"));
  CHECK(write_attr(gpu->hwmon_path, "power1_crit", "120000000\n"));
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(DYNAMIC_IS(&gpu->base, gpu_temp, 54));
  /* pwm1 is already a percentage; pwm1_max is a cap, not its scale. */
  CHECK(DYNAMIC_IS(&gpu->base, fan_speed, 40));
  CHECK(DYNAMIC_UNSET(&gpu->base, fan_rpm));
  CHECK(DYNAMIC_IS(&gpu->base, power_draw, 45000));
  CHECK(DYNAMIC_IS(&gpu->base, power_draw_max, 120000));

  /* A tachometer wins over the duty; power1_max wins over power1_crit. */
  CHECK(write_attr(gpu->hwmon_path, "fan1_input", "1500\n"));
  CHECK(write_attr(gpu->hwmon_path, "power1_max", "100000000\n"));
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(DYNAMIC_IS(&gpu->base, fan_rpm, 1500));
  CHECK(DYNAMIC_UNSET(&gpu->base, fan_speed));
  CHECK(DYNAMIC_IS(&gpu->base, power_draw_max, 100000));
  remove_tree(fixture.root);
  return true;
}

static bool temperature_thresholds(void) {
  struct fixture fixture;
  CHECK(fixture_setup(&fixture));
  struct gpu_info_nouveau *gpu = &fixture.gpu;
  CHECK(write_attr(gpu->hwmon_path, "temp1_max", "0\n"));
  CHECK(write_attr(gpu->hwmon_path, "temp1_crit", "97000\n"));
  CHECK(write_attr(gpu->hwmon_path, "temp1_emergency", "135000\n"));
  gpuinfo_nouveau_populate_static_info(&gpu->base);
  struct gpuinfo_static_info *static_info = &gpu->base.static_info;
  CHECK(GPUINFO_STATIC_FIELD_VALID(static_info, temperature_slowdown_threshold));
  CHECK(static_info->temperature_slowdown_threshold == 97);
  CHECK(GPUINFO_STATIC_FIELD_VALID(static_info, temperature_shutdown_threshold));
  CHECK(static_info->temperature_shutdown_threshold == 135);

  CHECK(write_attr(gpu->hwmon_path, "temp1_max", "90000\n"));
  gpuinfo_nouveau_populate_static_info(&gpu->base);
  CHECK(static_info->temperature_slowdown_threshold == 90);
  remove_tree(fixture.root);
  return true;
}

/* A suspended GPU is left alone; its limits and VRAM size stay known. */
static bool runtime_suspended(void) {
  struct fixture fixture;
  CHECK(fixture_setup(&fixture));
  struct gpu_info_nouveau *gpu = &fixture.gpu;
  CHECK(write_attr(gpu->driver_path, "power/runtime_status", "active\n"));
  CHECK(write_attr(gpu->driver_path, "mem_info_vram_total", "4294967296\n"));
  CHECK(write_attr(gpu->driver_path, "mem_info_vram_used", "1073741824\n"));
  CHECK(write_attr(gpu->hwmon_path, "temp1_input", "50000\n"));
  CHECK(write_attr(gpu->hwmon_path, "power1_input", "20000000\n"));
  CHECK(write_attr(gpu->hwmon_path, "power1_crit", "120000000\n"));
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(gpu->base.runtime_state == gpu_runtime_state_running);
  CHECK(!gpu->base.device_reads_skipped);
  CHECK(DYNAMIC_IS(&gpu->base, used_memory, 1073741824ULL));

  CHECK(write_attr(gpu->driver_path, "power/runtime_status", "suspended\n"));
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(gpu->base.runtime_state == gpu_runtime_state_suspended);
  CHECK(gpu->base.device_reads_skipped);
  CHECK(DYNAMIC_IS(&gpu->base, total_memory, 4294967296ULL));
  CHECK(DYNAMIC_IS(&gpu->base, power_draw_max, 120000));
  CHECK(DYNAMIC_IS(&gpu->base, gpu_util_rate, 0));
  CHECK(DYNAMIC_UNSET(&gpu->base, used_memory));
  CHECK(DYNAMIC_UNSET(&gpu->base, gpu_temp));
  CHECK(DYNAMIC_UNSET(&gpu->base, power_draw));

  /* A size known before the first read (dmem cgroup) is shown while asleep. */
  memset(&gpu->base.dynamic_info, 0, sizeof(gpu->base.dynamic_info));
  gpu->vram_total = 8589934592ULL;
  gpu->vram_total_valid = true;
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(DYNAMIC_IS(&gpu->base, total_memory, 8589934592ULL));
  gpu->vram_total_valid = false;

  CHECK(write_attr(gpu->driver_path, "power/runtime_status", "suspending\n"));
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(gpu->base.runtime_state == gpu_runtime_state_suspending);
  CHECK(gpu->base.device_reads_skipped);
  CHECK(DYNAMIC_UNSET(&gpu->base, gpu_util_rate));

  /* Once it resumes, it is read right away. */
  CHECK(write_attr(gpu->driver_path, "power/runtime_status", "active\n"));
  CHECK(write_attr(gpu->driver_path, "power/control", "auto\n"));
  CHECK(write_attr(gpu->driver_path, "power/autosuspend_delay_ms", "5000\n"));
  CHECK(write_attr(gpu->driver_path, "mem_info_vram_used", "2147483648\n"));
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(!gpu->base.device_reads_skipped);
  CHECK(DYNAMIC_IS(&gpu->base, used_memory, 2147483648ULL));
  CHECK(DYNAMIC_IS(&gpu->base, gpu_temp, 50));
  remove_tree(fixture.root);
  return true;
}

/* While runtime PM can suspend the GPU, the reads that wake it wait for the
   autosuspend delay; the sensors keep updating. */
static bool runtime_pm_pause(void) {
  struct fixture fixture;
  CHECK(fixture_setup(&fixture));
  struct gpu_info_nouveau *gpu = &fixture.gpu;
  CHECK(write_attr(gpu->driver_path, "power/runtime_status", "active\n"));
  CHECK(write_attr(gpu->driver_path, "power/control", "auto\n"));
  CHECK(write_attr(gpu->driver_path, "power/autosuspend_delay_ms", "5000\n"));
  CHECK(write_attr(gpu->driver_path, "mem_info_vram_total", "4294967296\n"));
  CHECK(write_attr(gpu->driver_path, "mem_info_vram_used", "1073741824\n"));
  CHECK(write_attr(gpu->hwmon_path, "temp1_input", "50000\n"));
  /* Without a render node, nothing wakes the GPU: no pause. */
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(!gpu->pacing.started);
  CHECK(DYNAMIC_IS(&gpu->base, used_memory, 1073741824ULL));

  /* Opening the render node wakes it (a regular file stands in for it). */
  CHECK(write_attr(fixture.root, "renderD128", ""));
  snprintf(gpu->render_node, sizeof(gpu->render_node), "%s/renderD128", fixture.root);
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(gpu->pacing.started);
  /* Runtime PM can suspend it: the node is closed after each read. */
  CHECK(gpu->drm_fd < 0);

  /* It cannot: the node stays open between reads. */
  CHECK(write_attr(gpu->driver_path, "power/control", "on\n"));
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(gpu->drm_fd >= 0);
  int kept_fd = gpu->drm_fd;
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(gpu->drm_fd == kept_fd);
  /* Unmonitoring the GPU closes it; the next read reopens it. */
  gpuinfo_nouveau_set_monitored(&gpu->base, false);
  CHECK(gpu->drm_fd < 0);
  CHECK(fcntl(kept_fd, F_GETFD) < 0);
  gpuinfo_nouveau_set_monitored(&gpu->base, true);
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(gpu->drm_fd >= 0);
  /* A switcher seen in debugfs closes it after each read. */
  gpu->switcher_visible = true;
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(gpu->drm_fd < 0);
  gpu->switcher_visible = false;

  /* Back to runtime PM: a read starts a new pause. */
  CHECK(write_attr(gpu->driver_path, "power/control", "auto\n"));
  gpu->pacing.started = false;
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(gpu->pacing.started);
  CHECK(gpu->drm_fd < 0);

  CHECK(write_attr(gpu->driver_path, "mem_info_vram_used", "2147483648\n"));
  CHECK(write_attr(gpu->hwmon_path, "temp1_input", "60000\n"));
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(!gpu->base.device_reads_skipped);
  CHECK(DYNAMIC_IS(&gpu->base, used_memory, 1073741824ULL));
  CHECK(DYNAMIC_IS(&gpu->base, free_memory, 3221225472ULL));
  CHECK(DYNAMIC_IS(&gpu->base, gpu_temp, 60));

  /* After the delay and its slack, the GPU is read again, and on every refresh
     while it stays awake: something else holds it. */
  gpu->pacing.last_read.tv_sec -= 7;
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(DYNAMIC_IS(&gpu->base, used_memory, 2147483648ULL));
  CHECK(gpu->pacing.awake_holds);

  /* A lit output keeps the GPU awake: no pause. */
  char connector[PATH_MAX];
  CHECK(make_connector(gpu, connector, sizeof(connector)));
  CHECK(write_attr(connector, "enabled", "enabled\n"));
  CHECK(write_attr(connector, "dpms", "On\n"));
  CHECK(write_attr(gpu->driver_path, "mem_info_vram_used", "3221225472\n"));
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(DYNAMIC_IS(&gpu->base, used_memory, 3221225472ULL));
  /* The GPU cannot suspend: the node stays open between reads. */
  CHECK(gpu->drm_fd >= 0);
  int lit_fd = gpu->drm_fd;
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(gpu->drm_fd == lit_fd);
  /* The output goes dark once the hold of the read after the pause ended: the
     reads pause, and the node is closed while the GPU is still active. The
     close restarts the autosuspend delay: the pause restarts with it. */
  CHECK(write_attr(connector, "dpms", "Off\n"));
  gpu->pacing.awake_holds = false;
  gpu->pacing.last_read.tv_sec -= 4;
  nvtop_time before_close = gpu->pacing.last_read;
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(gpu->drm_fd < 0);
  CHECK(fcntl(lit_fd, F_GETFD) < 0);
  CHECK(DYNAMIC_IS(&gpu->base, used_memory, 3221225472ULL));
  CHECK(nvtop_difftime_u64(before_close, gpu->pacing.last_read) >= UINT64_C(4000000000));
  /* 7 s after the read before the close, past its pause, but 3 s after the
     close: the GPU is still left alone. */
  CHECK(write_attr(gpu->driver_path, "mem_info_vram_used", "1073741824\n"));
  gpu->pacing.last_read.tv_sec -= 3;
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(DYNAMIC_IS(&gpu->base, used_memory, 3221225472ULL));

  /* Neither when runtime PM is forbidden. */
  CHECK(write_attr(connector, "dpms", "Off\n"));
  CHECK(write_attr(gpu->driver_path, "power/control", "on\n"));
  CHECK(write_attr(gpu->driver_path, "mem_info_vram_used", "1073741824\n"));
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(DYNAMIC_IS(&gpu->base, used_memory, 1073741824ULL));
  if (gpu->drm_fd >= 0)
    close(gpu->drm_fd);
  remove_tree(fixture.root);
  return true;
}

/* Unmonitoring a GPU whose node was kept open for a lit output closes the node,
   which restarts the autosuspend delay: the pause restarts with it. */
static bool unmonitor_restarts_pause(void) {
  struct fixture fixture;
  CHECK(fixture_setup(&fixture));
  struct gpu_info_nouveau *gpu = &fixture.gpu;
  CHECK(write_attr(gpu->driver_path, "power/runtime_status", "active\n"));
  CHECK(write_attr(gpu->driver_path, "power/control", "auto\n"));
  CHECK(write_attr(gpu->driver_path, "power/autosuspend_delay_ms", "5000\n"));
  CHECK(write_attr(gpu->driver_path, "mem_info_vram_total", "4294967296\n"));
  CHECK(write_attr(gpu->driver_path, "mem_info_vram_used", "1073741824\n"));
  CHECK(write_attr(fixture.root, "renderD128", ""));
  snprintf(gpu->render_node, sizeof(gpu->render_node), "%s/renderD128", fixture.root);
  char connector[PATH_MAX];
  CHECK(make_connector(gpu, connector, sizeof(connector)));
  CHECK(write_attr(connector, "enabled", "enabled\n"));
  CHECK(write_attr(connector, "dpms", "On\n"));
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(gpu->pacing.started);
  CHECK(gpu->drm_fd >= 0);

  /* The output goes dark and the GPU is unmonitored 7 s after the last read,
     past its pause: the close starts a new one. */
  CHECK(write_attr(connector, "dpms", "Off\n"));
  gpu->pacing.last_read.tv_sec -= 7;
  gpuinfo_nouveau_set_monitored(&gpu->base, false);
  CHECK(gpu->drm_fd < 0);
  gpuinfo_nouveau_set_monitored(&gpu->base, true);
  CHECK(write_attr(gpu->driver_path, "mem_info_vram_used", "2147483648\n"));
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(DYNAMIC_IS(&gpu->base, used_memory, 1073741824ULL));
  CHECK(gpu->drm_fd < 0);

  /* After the delay and its slack from the close, the GPU is read again. */
  gpu->pacing.last_read.tv_sec -= 7;
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(DYNAMIC_IS(&gpu->base, used_memory, 2147483648ULL));
  remove_tree(fixture.root);
  return true;
}

/* The VRAM size of the dmem cgroup region of the GPU. */
static bool dmem_capacity(void) {
  struct fixture fixture;
  CHECK(fixture_setup(&fixture));
  char path[PATH_MAX];
  CHECK(nouveau_make_path(path, sizeof(path), fixture.root, "dmem.capacity"));
  CHECK(write_attr(fixture.root, "dmem.capacity",
                   "drm/0000:02:00.0/vram 8589934592\n"
                   "drm/0000:01:00.0/vram0 1\n"
                   "drm/0000:01:00.0/vram 4294967296\n"));
  unsigned long long capacity = 0;
  CHECK(nouveau_dmem_capacity_from_file(path, "0000:01:00.0", &capacity));
  CHECK(capacity == 4294967296ULL);
  CHECK(!nouveau_dmem_capacity_from_file(path, "0000:03:00.0", &capacity));
  CHECK(!nouveau_dmem_capacity_from_file(path, "", &capacity));
  remove_tree(fixture.root);
  return true;
}

/* The render node comes from sysfs, without the card node. */
static bool render_node_from_sysfs(void) {
  struct fixture fixture;
  CHECK(fixture_setup(&fixture));
  char path[PATH_MAX], node[PATH_MAX];
  CHECK(nouveau_make_path(path, sizeof(path), fixture.gpu.driver_path, "drm"));
  nouveau_find_render_node(fixture.gpu.driver_path, node, sizeof(node));
  CHECK(!node[0]);
  /* The fixture has drm/card1, without a render node */
  CHECK(nouveau_make_path(node, sizeof(node), path, "renderD129"));
  CHECK(!mkdir(node, 0700));
  nouveau_find_render_node(fixture.gpu.driver_path, node, sizeof(node));
  CHECK(!strcmp(node, "/dev/dri/renderD129"));
  remove_tree(fixture.root);
  return true;
}

/* pstate is read only when the GPU cannot suspend during the read. */
static bool pstate_guard(void) {
  struct fixture fixture;
  CHECK(fixture_setup(&fixture));
  struct gpu_info_nouveau *gpu = &fixture.gpu;
  CHECK(write_attr(fixture.root, "pstate", "AC: core 500 MHz memory 1000 MHz\n"));
  snprintf(gpu->pstate_path, sizeof(gpu->pstate_path), "%s/pstate", fixture.root);
  CHECK(write_attr(gpu->driver_path, "power/runtime_status", "active\n"));
  CHECK(write_attr(gpu->driver_path, "power/control", "on\n"));
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(DYNAMIC_IS(&gpu->base, gpu_clock_speed, 500));

  /* vga_switcheroo powered it off, runtime PM still active. */
  CHECK(write_attr(gpu->driver_path, "power_state", "D3hot\n"));
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(DYNAMIC_UNSET(&gpu->base, gpu_clock_speed));
  CHECK(write_attr(gpu->driver_path, "power_state", "D0\n"));
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(DYNAMIC_IS(&gpu->base, gpu_clock_speed, 500));

  /* Runtime PM can suspend it, and no ioctl holds it awake. */
  CHECK(write_attr(gpu->driver_path, "power/control", "auto\n"));
  CHECK(write_attr(gpu->driver_path, "power/autosuspend_delay_ms", "5000\n"));
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(DYNAMIC_UNSET(&gpu->base, gpu_clock_speed));
  remove_tree(fixture.root);
  return true;
}

/* EINVAL from VRAM_USED only means "unsupported" when FB_SIZE works: a
   runtime PM error fails every ioctl with EINVAL, and is not remembered. */
static bool vram_used_einval(void) {
  struct gpu_info_nouveau gpu;
  memset(&gpu, 0, sizeof(gpu));
  gpu.drm_fd = 0;
  gpu.vram_total = 4294967296ULL;
  gpu.vram_total_valid = true;
  struct gpuinfo_dynamic_info dynamic_info;
  bool succeeded;
  memset(&fake_getparam, 0, sizeof(fake_getparam));
  fake_getparam.enabled = true;

  /* Runtime PM error: every ioctl fails with EINVAL. */
  fake_getparam.fb_size_errno = fake_getparam.vram_used_errno = EINVAL;
  memset(&dynamic_info, 0, sizeof(dynamic_info));
  CHECK(nouveau_query_vram(&gpu, &dynamic_info, &succeeded));
  CHECK(!succeeded);
  CHECK(!gpu.vram_used_unsupported);
  CHECK(fake_getparam.fb_size_calls == 1);

  /* Cleared: VRAM_USED is asked again and works. */
  fake_getparam.fb_size_errno = fake_getparam.vram_used_errno = 0;
  fake_getparam.vram_used = 1073741824ULL;
  memset(&dynamic_info, 0, sizeof(dynamic_info));
  CHECK(nouveau_query_vram(&gpu, &dynamic_info, &succeeded));
  CHECK(succeeded);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&dynamic_info, used_memory) && dynamic_info.used_memory == 1073741824ULL);

  /* Before Linux 6.8: VRAM_USED is unknown, FB_SIZE works. */
  fake_getparam.vram_used_errno = EINVAL;
  fake_getparam.fb_size = 4294967296ULL;
  memset(&dynamic_info, 0, sizeof(dynamic_info));
  CHECK(nouveau_query_vram(&gpu, &dynamic_info, &succeeded));
  CHECK(succeeded);
  CHECK(gpu.vram_used_unsupported);
  /* It is not asked again. */
  unsigned vram_used_calls = fake_getparam.vram_used_calls;
  memset(&dynamic_info, 0, sizeof(dynamic_info));
  (void)nouveau_query_vram(&gpu, &dynamic_info, &succeeded);
  CHECK(fake_getparam.vram_used_calls == vram_used_calls);
  CHECK(!GPUINFO_DYNAMIC_FIELD_VALID(&dynamic_info, used_memory));
  memset(&fake_getparam, 0, sizeof(fake_getparam));
  return true;
}

/* A Tegra GPU shares the host memory: its VRAM values and PCIe are not used. */
static bool integrated_gpu(void) {
  struct fixture fixture;
  CHECK(fixture_setup(&fixture));
  struct gpu_info_nouveau *gpu = &fixture.gpu;
  gpu->integrated = true;
  CHECK(write_attr(gpu->driver_path, "mem_info_vram_total", "4294967296\n"));
  CHECK(write_attr(gpu->driver_path, "mem_info_vram_used", "1073741824\n"));
  gpuinfo_nouveau_populate_static_info(&gpu->base);
  CHECK(gpu->base.static_info.integrated_graphics);
  CHECK(gpu->base.static_info.memory_shared_with_host);
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(DYNAMIC_UNSET(&gpu->base, total_memory));
  CHECK(DYNAMIC_UNSET(&gpu->base, used_memory));
  CHECK(DYNAMIC_UNSET(&gpu->base, pcie_link_gen));
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&gpu->base.dynamic_info, system_total_memory));
  remove_tree(fixture.root);
  return true;
}

/* nouveau wakes the GPU for every ioctl that reaches it, even a failing one. */
static bool ioctl_wakes(void) {
  CHECK(nouveau_ioctl_reached_driver(0, 0));
  CHECK(nouveau_ioctl_reached_driver(-1, EINVAL));
  CHECK(nouveau_ioctl_reached_driver(-1, EACCES));
  CHECK(nouveau_ioctl_reached_driver(-1, ENOTTY));
  CHECK(!nouveau_ioctl_reached_driver(-1, EBADF));
  return true;
}

/* A GPU that runtime PM cannot suspend is read every refresh, with clocks. */
static bool runtime_pm_disabled(void) {
  struct fixture fixture;
  CHECK(fixture_setup(&fixture));
  struct gpu_info_nouveau *gpu = &fixture.gpu;
  CHECK(write_attr(gpu->driver_path, "power/runtime_status", "active\n"));
  CHECK(write_attr(gpu->driver_path, "power/control", "auto\n"));
  CHECK(write_attr(gpu->driver_path, "power/autosuspend_delay_ms", "-1\n"));
  CHECK(!device_pm_read_status(gpu->sysfs_fd).can_suspend);
  CHECK(write_attr(gpu->driver_path, "power/autosuspend_delay_ms", "2000\n"));
  CHECK(device_pm_read_status(gpu->sysfs_fd).can_suspend);

  /* Runtime PM disabled for the device (e.g. a Tegra platform device), or
     stopped by an error */
  CHECK(write_attr(gpu->driver_path, "power/runtime_status", "error\n"));
  CHECK(!device_pm_read_status(gpu->sysfs_fd).can_suspend);
  CHECK(write_attr(gpu->driver_path, "power/runtime_status", "unsupported\n"));
  CHECK(write_attr(fixture.root, "pstate", "AC: core 500 MHz memory 1000 MHz\n"));
  snprintf(gpu->pstate_path, sizeof(gpu->pstate_path), "%s/pstate", fixture.root);
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(gpu->base.runtime_state == gpu_runtime_state_running);
  CHECK(DYNAMIC_IS(&gpu->base, gpu_clock_speed, 500));
  remove_tree(fixture.root);
  return true;
}

/* Clocks are not read without an ioctl while runtime PM may suspend the GPU:
   unless NVTOP can tell it cannot. The reads are still made at every refresh. */
static bool pstate_unknown_runtime_pm(void) {
  struct fixture fixture;
  CHECK(fixture_setup(&fixture));
  struct gpu_info_nouveau *gpu = &fixture.gpu;
  CHECK(write_attr(fixture.root, "pstate", "AC: core 500 MHz memory 1000 MHz\n"));
  snprintf(gpu->pstate_path, sizeof(gpu->pstate_path), "%s/pstate", fixture.root);
  /* No autosuspend delay, or one that cannot be read */
  CHECK(write_attr(gpu->driver_path, "power/runtime_status", "active\n"));
  CHECK(write_attr(gpu->driver_path, "power/control", "auto\n"));
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(DYNAMIC_UNSET(&gpu->base, gpu_clock_speed));
  CHECK(!device_pm_read_status(gpu->sysfs_fd).can_suspend);
  CHECK(write_attr(gpu->driver_path, "power/autosuspend_delay_ms", "soon\n"));
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(DYNAMIC_UNSET(&gpu->base, gpu_clock_speed));
  /* A negative delay prevents runtime suspend */
  CHECK(write_attr(gpu->driver_path, "power/autosuspend_delay_ms", "-1\n"));
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(DYNAMIC_IS(&gpu->base, gpu_clock_speed, 500));
  /* A power directory without control */
  char power[PATH_MAX];
  CHECK(nouveau_make_path(power, sizeof(power), gpu->driver_path, "power/control"));
  CHECK(!remove(power));
  memset(&gpu->base.dynamic_info, 0, sizeof(gpu->base.dynamic_info));
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(DYNAMIC_UNSET(&gpu->base, gpu_clock_speed));

  /* Without a power directory, the kernel has no runtime PM. */
  const char *files[] = {"power/runtime_status", "power/autosuspend_delay_ms"};
  for (unsigned i = 0; i < sizeof(files) / sizeof(*files); ++i) {
    CHECK(nouveau_make_path(power, sizeof(power), gpu->driver_path, files[i]));
    CHECK(!remove(power));
  }
  CHECK(nouveau_make_path(power, sizeof(power), gpu->driver_path, "power"));
  CHECK(!rmdir(power));
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(DYNAMIC_IS(&gpu->base, gpu_clock_speed, 500));
  remove_tree(fixture.root);
  return true;
}

/* The memory values of an integrated GPU are not carried over a pause. */
static bool integrated_pause(void) {
  struct fixture fixture;
  CHECK(fixture_setup(&fixture));
  struct gpu_info_nouveau *gpu = &fixture.gpu;
  gpu->integrated = true;
  CHECK(write_attr(gpu->driver_path, "power/runtime_status", "active\n"));
  CHECK(write_attr(gpu->driver_path, "power/control", "auto\n"));
  CHECK(write_attr(gpu->driver_path, "power/autosuspend_delay_ms", "5000\n"));
  CHECK(write_attr(fixture.root, "renderD128", ""));
  snprintf(gpu->render_node, sizeof(gpu->render_node), "%s/renderD128", fixture.root);
  /* The node is only opened to hold the GPU awake for pstate. */
  CHECK(write_attr(fixture.root, "pstate", "AC: core 500 MHz memory 1000 MHz\n"));
  snprintf(gpu->pstate_path, sizeof(gpu->pstate_path), "%s/pstate", fixture.root);
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(gpu->pacing.started);
  /* As the common code sets them from the processes */
  SET_GPUINFO_DYNAMIC(&gpu->base.dynamic_info, used_memory, 0);
  SET_GPUINFO_DYNAMIC(&gpu->base.dynamic_info, total_memory, 1024);
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(DYNAMIC_UNSET(&gpu->base, used_memory));
  CHECK(DYNAMIC_UNSET(&gpu->base, total_memory));
  CHECK(write_attr(gpu->driver_path, "power/runtime_status", "suspended\n"));
  SET_GPUINFO_DYNAMIC(&gpu->base.dynamic_info, total_memory, 1024);
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(DYNAMIC_UNSET(&gpu->base, total_memory));
  if (gpu->drm_fd >= 0)
    close(gpu->drm_fd);
  remove_tree(fixture.root);
  return true;
}

/* The render node is not opened when no ioctl is to follow: VRAM size known,
   usage unsupported (before Linux 6.8), and pstate unreadable or not needing
   the GPU held awake. Opening it would wake the GPU for nothing. */
static bool node_open_only_when_needed(void) {
  struct fixture fixture;
  CHECK(fixture_setup(&fixture));
  struct gpu_info_nouveau *gpu = &fixture.gpu;
  CHECK(write_attr(gpu->driver_path, "power/runtime_status", "active\n"));
  CHECK(write_attr(gpu->driver_path, "power/control", "auto\n"));
  CHECK(write_attr(gpu->driver_path, "power/autosuspend_delay_ms", "5000\n"));
  CHECK(write_attr(fixture.root, "renderD128", ""));
  snprintf(gpu->render_node, sizeof(gpu->render_node), "%s/renderD128", fixture.root);
  gpu->vram_total = 4294967296ULL;
  gpu->vram_total_valid = true;
  gpu->vram_used_unsupported = true;
  /* A regular file stands in for the node: a successful open would be a read */
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(!gpu->pacing.started);
  CHECK(gpu->drm_fd < 0);
  /* pstate without runtime PM needs no ioctl either. */
  CHECK(write_attr(fixture.root, "pstate", "AC: core 500 MHz memory 1000 MHz\n"));
  snprintf(gpu->pstate_path, sizeof(gpu->pstate_path), "%s/pstate", fixture.root);
  CHECK(write_attr(gpu->driver_path, "power/control", "on\n"));
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(gpu->drm_fd < 0);
  CHECK(DYNAMIC_IS(&gpu->base, gpu_clock_speed, 500));
  /* Nor with runtime PM when pstate would not be read after the ioctl: a delay
     too short, or the GPU powered off by vga_switcheroo. */
  CHECK(write_attr(gpu->driver_path, "power/control", "auto\n"));
  CHECK(write_attr(gpu->driver_path, "power/autosuspend_delay_ms", "500\n"));
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(!gpu->pacing.started);
  CHECK(DYNAMIC_UNSET(&gpu->base, gpu_clock_speed));
  CHECK(write_attr(gpu->driver_path, "power/autosuspend_delay_ms", "5000\n"));
  CHECK(write_attr(gpu->driver_path, "power_state", "D3hot\n"));
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(!gpu->pacing.started);
  /* Otherwise an ioctl holds the GPU awake for pstate: the node is opened. */
  CHECK(write_attr(gpu->driver_path, "power_state", "D0\n"));
  gpuinfo_nouveau_refresh_dynamic_info(&gpu->base);
  CHECK(gpu->pacing.started);
  CHECK(gpu->drm_fd < 0);
  remove_tree(fixture.root);
  return true;
}

int main(int argc, char **argv) {
  const struct {
    const char *name;
    bool (*run)(void);
  } tests[] = {
      {"pstate_clocks", pstate_clocks},
      {"pstate_dc_and_flags", pstate_dc_and_flags},
      {"pstate_extra_clocks", pstate_extra_clocks},
      {"pstate_current_only", pstate_current_only},
      {"pstate_malformed", pstate_malformed},
      {"pstate_zero_clock", pstate_zero_clock},
      {"model_names", model_names},
      {"sysfs_integer", sysfs_integer},
      {"fdinfo_client", fdinfo_client},
      {"hwmon_sensors", hwmon_sensors},
      {"temperature_thresholds", temperature_thresholds},
      {"runtime_suspended", runtime_suspended},
      {"runtime_pm_pause", runtime_pm_pause},
      {"unmonitor_restarts_pause", unmonitor_restarts_pause},
      {"dmem_capacity", dmem_capacity},
      {"render_node_from_sysfs", render_node_from_sysfs},
      {"pstate_guard", pstate_guard},
      {"integrated_gpu", integrated_gpu},
      {"ioctl_wakes", ioctl_wakes},
      {"vram_used_einval", vram_used_einval},
      {"pstate_unknown_runtime_pm", pstate_unknown_runtime_pm},
      {"node_open_only_when_needed", node_open_only_when_needed},
      {"integrated_pause", integrated_pause},
      {"runtime_pm_disabled", runtime_pm_disabled},
  };
  for (unsigned i = 0; argc == 2 && i < sizeof(tests) / sizeof(*tests); ++i)
    if (!strcmp(argv[1], tests[i].name))
      return tests[i].run() ? EXIT_SUCCESS : EXIT_FAILURE;
  fprintf(stderr, "Unknown test case\n");
  return EXIT_FAILURE;
}
