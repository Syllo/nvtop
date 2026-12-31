/* SPDX-License-Identifier: GPL-3.0-or-later */

// Exercise the real fdinfo and gpu_stats parsers without a Raspberry Pi or device access.
#include "../src/extract_gpuinfo_v3d.c"

#define CHECK(condition)                                                                                               \
  do {                                                                                                                 \
    if (!(condition)) {                                                                                                \
      fprintf(stderr, "%s:%d: %s\n", __FILE__, __LINE__, #condition);                                                  \
      return EXIT_FAILURE;                                                                                             \
    }                                                                                                                  \
  } while (0)

static bool parse_client(struct gpu_info_v3d *gpu, unsigned client, const char *counters, struct gpu_process *process) {
  FILE *file = tmpfile();
  if (!file)
    return false;
  fprintf(file, "drm-client-id: %u\n%s", client, counters);
  rewind(file);
  *process = (struct gpu_process){.pid = 12345, .type = gpu_process_unknown};
  bool accepted = parse_drm_fdinfo_v3d(&gpu->base, file, process);
  fclose(file);
  swap_process_cache_for_next_update(gpu);
  return accepted;
}

static int test_process_usage(void) {
  // An hour of work since the previous sample is a busy queue however long the
  // test took between the two
  const struct {
    const char *before, *after;
    unsigned usage;
  } cases[] = {
      {"drm-engine-render: 0 ns\ndrm-engine-csd: 5 ns\n", "drm-engine-render: 0 ns\ndrm-engine-csd: 3600000000005 ns\n",
       100},
      {"drm-engine-render: 5 ns\ndrm-engine-csd: 0 ns\n", "drm-engine-render: 3600000000005 ns\ndrm-engine-csd: 0 ns\n",
       100},
      {"drm-engine-render: 5 ns\ndrm-engine-csd: 5 ns\n", "drm-engine-render: 5 ns\ndrm-engine-csd: 5 ns\n", 0},
      {"drm-engine-csd: 50 ns\n", "drm-engine-csd: 40 ns\n", 0},
      {"drm-engine-csd: 5 ns\ndrm-engine-cache_clean: 5 ns\n",
       "drm-engine-csd: 5 ns\ndrm-engine-cache_clean: 3600000000005 ns\n", 0},
  };
  struct gpu_info_v3d gpu = {0};
  struct gpu_process process;
  for (unsigned i = 0; i < sizeof(cases) / sizeof(*cases); ++i) {
    CHECK(parse_client(&gpu, i + 1, cases[i].before, &process));
    CHECK(!GPUINFO_PROCESS_FIELD_VALID(&process, gpu_usage));
    CHECK(parse_client(&gpu, i + 1, cases[i].after, &process));
    CHECK(GPUINFO_PROCESS_FIELD_VALID(&process, gpu_usage) && process.gpu_usage == cases[i].usage);
  }
  // No engine counters, no usage
  CHECK(parse_client(&gpu, 100, "", &process) && parse_client(&gpu, 100, "", &process));
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(&process, gpu_usage));
  swap_process_cache_for_next_update(&gpu);
  return EXIT_SUCCESS;
}

static int test_gpu_usage(void) {
  const struct {
    const char *stats; // NULL removes the file
    int usage;         // -1 when there is none
  } samples[] = {
      {NULL, -1},
      // The first sample has nothing to be compared with
      {"queue\ttimestamp\tjobs\truntime\nbin\t1000\t1\t100\nrender\t1000\t1\t200\ntfu\t1000\t0\t0\n"
       "csd\t1000\t9\t500\ncache_clean\t1000\t9\t50\ncpu\t1000\t0\t0\n",
       -1},
      // Compute work only
      {"queue\ttimestamp\tjobs\truntime\nbin\t2000\t1\t100\nrender\t2000\t1\t200\ntfu\t2000\t0\t0\n"
       "csd\t2000\t12\t1250\ncache_clean\t2000\t12\t950\ncpu\t2000\t0\t0\n",
       75},
      // Overlapping queues are not added up
      {"queue\ttimestamp\tjobs\truntime\nbin\t3000\t2\t500\nrender\t3000\t2\t800\ntfu\t3000\t0\t0\n"
       "csd\t3000\t13\t1750\ncache_clean\t3000\t13\t950\n",
       60},
      // Same timestamp
      {"queue\ttimestamp\tjobs\truntime\ncsd\t3000\t13\t1750\n", -1},
      // A queue going back was idle
      {"queue\ttimestamp\tjobs\truntime\ncsd\t4000\t13\t1749\n", 0},
      {NULL, -1},
      {"queue\ttimestamp\tjobs\truntime\ncsd\t5000\t13\t1750\n", -1},
      {"queue\ttimestamp\tjobs\truntime\ncsd\t6000\t14\t2750\n", 100},
      // The first job of a queue started during the read: 300 ns below 0
      {"queue\ttimestamp\tjobs\truntime\nrender\t7000\t0\t18446744073709551316\ncsd\t7000\t14\t2750\n", 0},
      {"queue\ttimestamp\tjobs\truntime\nrender\t8000\t0\t200\ncsd\t8000\t14\t2750\n", 50},
      {"queue\ttimestamp\tjobs\truntime\n", -1},
      {"unexpected\n", -1},
  };
  char directory[] = "/tmp/nvtop-v3d-XXXXXX", path[64];
  CHECK(mkdtemp(directory));
  snprintf(path, sizeof(path), "%s/gpu_stats", directory);
  struct gpu_info_v3d gpu = {0};
  for (unsigned i = 0; i < sizeof(samples) / sizeof(*samples); ++i) {
    remove(path);
    if (samples[i].stats) {
      FILE *file = fopen(path, "w");
      CHECK(file);
      fputs(samples[i].stats, file);
      fclose(file);
    }
    RESET_ALL(gpu.base.dynamic_info.valid);
    refresh_gpu_usage(&gpu, directory);
    bool valid = GPUINFO_DYNAMIC_FIELD_VALID(&gpu.base.dynamic_info, gpu_util_rate);
    CHECK(valid == (samples[i].usage >= 0) && valid == gpu.base.gpu_util_rate_measured);
    CHECK(!valid || gpu.base.dynamic_info.gpu_util_rate == (unsigned)samples[i].usage);
  }
  remove(path);
  remove(directory);
  return EXIT_SUCCESS;
}

int main(void) {
  const struct {
    const char *counters;
    enum gpu_process_type type;
  } cases[] = {
      {"drm-engine-render: 0 ns\ndrm-engine-csd: 0 ns\ndrm-engine-bin: 0 ns\ndrm-engine-tfu: 0 ns\n", gpu_process_idle},
      {"drm-engine-render: 5 ns\n", gpu_process_graphical},
      {"drm-engine-render: 0 ns\ndrm-engine-csd: 5 ns\n", gpu_process_compute},
      {"drm-engine-render: 0 ns\ndrm-engine-bin: 5 ns\n", gpu_process_graphical},
      {"drm-engine-render: 0 ns\ndrm-engine-tfu: 5 ns\n", gpu_process_graphical},
      {"drm-engine-render: 5 ns\ndrm-engine-csd: 5 ns\n", gpu_process_graphical_compute},
      {"drm-engine-render: 0 ns\ndrm-engine-future: 5 ns\n", gpu_process_unknown},
      {"drm-engine-render: 0 ns\ndrm-engine-cpu: 5 ns\n", gpu_process_unknown},
      {"drm-engine-csd: 5 ns\ndrm-engine-cpu: 5 ns\n", gpu_process_compute},
      {"drm-engine-render: 5 ns\ndrm-engine-cpu: 5 ns\n", gpu_process_graphical},
      {"drm-engine-render: 0 ns\ndrm-engine-cache_clean: 5 ns\n", gpu_process_unknown},
      {"drm-engine-csd: 5 ns\ndrm-engine-cache_clean: 5 ns\n", gpu_process_compute},
      {"", gpu_process_unknown}};
  struct gpu_info_v3d gpu = {0};
  for (unsigned i = 0; i < sizeof(cases) / sizeof(*cases); ++i) {
    for (unsigned sample = 0; sample < 2; ++sample) {
      FILE *file = tmpfile();
      CHECK(file);
      fprintf(file, "drm-client-id: %u\n%s", i + 1, cases[i].counters);
      rewind(file);
      struct gpu_process process = {.pid = 12345, .type = gpu_process_unknown};
      bool accepted = parse_drm_fdinfo_v3d(&gpu.base, file, &process);
      fclose(file);
      CHECK(accepted && process.type == cases[i].type);
      swap_process_cache_for_next_update(&gpu);
    }
  }
  swap_process_cache_for_next_update(&gpu);
  return test_process_usage() || test_gpu_usage() ? EXIT_FAILURE : EXIT_SUCCESS;
}
