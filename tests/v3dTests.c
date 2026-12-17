/* SPDX-License-Identifier: GPL-3.0-or-later */

// Exercise the real fdinfo parser without a Raspberry Pi or device access.
#include "../src/extract_gpuinfo_v3d.c"

#define CHECK(condition)                                                                                               \
  do {                                                                                                                 \
    if (!(condition)) {                                                                                                \
      fprintf(stderr, "%s:%d: %s\n", __FILE__, __LINE__, #condition);                                                  \
      return EXIT_FAILURE;                                                                                             \
    }                                                                                                                  \
  } while (0)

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
  return EXIT_SUCCESS;
}
