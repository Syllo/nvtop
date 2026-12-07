/* SPDX-License-Identifier: GPL-3.0-or-later */

// Check the real power/memory-clock renderers and JSON output. Unused interface functions
// are removed at link time, so this needs neither GPU backends nor a terminal.
#include "../src/interface.c"

#define CHECK(condition)                                                                                               \
  do {                                                                                                                 \
    if (!(condition)) {                                                                                                \
      fprintf(stderr, "%s:%d: %s\n", __FILE__, __LINE__, #condition);                                                  \
      return EXIT_FAILURE;                                                                                             \
    }                                                                                                                  \
  } while (0)

static char *snapshot(struct list_head *devices) {
  FILE *out = tmpfile();
  if (!out)
    return NULL;
  fflush(stdout);
  int saved_stdout = dup(STDOUT_FILENO);
  if (saved_stdout < 0 || dup2(fileno(out), STDOUT_FILENO) < 0) {
    if (saved_stdout >= 0)
      close(saved_stdout);
    fclose(out);
    return NULL;
  }
  print_snapshot(devices, false, true, NULL);
  fflush(stdout);
  dup2(saved_stdout, STDOUT_FILENO);
  close(saved_stdout);
  long size = ftell(out);
  char *text = size >= 0 ? calloc((size_t)size + 1, 1) : NULL;
  if (text) {
    rewind(out);
    if (fread(text, 1, size, out) != (size_t)size) {
      free(text);
      text = NULL;
    }
  }
  fclose(out);
  return text;
}

int main(void) {
  FILE *out = tmpfile(), *in = tmpfile();
  SCREEN *screen = out && in ? newterm("xterm", out, in) : NULL;
  if (!screen) {
    if (out)
      fclose(out);
    if (in)
      fclose(in);
    return 77;
  }
  WINDOW *power = newwin(1, sizeof_device_field[device_power], 0, 0);
  CHECK(power);
  WINDOW *memory_clock = newwin(1, sizeof_device_field[device_mem_clock], 1, 0);
  CHECK(memory_clock);
  struct gpu_vendor vendor = {.name = "Intel"};
  struct gpu_info device = {.vendor = &vendor};
  LIST_HEAD(devices);
  list_add(&device.list, &devices);
  SET_GPUINFO_DYNAMIC(&device.dynamic_info, power_draw, 45000);
  SET_GPUINFO_DYNAMIC(&device.dynamic_info, power_draw_max, 190000);
  SET_GPUINFO_DYNAMIC(&device.dynamic_info, mem_clock_speed_max, 2000);
  const char *labels[] = {"POW  45 / 190 W", "POW suspending", "POW suspended", "POW  45 / 190 W"};
  const char *clock_labels[] = {"MEM 2000MHz", "MEM N/A MHz", "MEM N/A MHz", "MEM 2000MHz"};
  const enum gpu_runtime_state states[] = {gpu_runtime_state_running, gpu_runtime_state_suspending,
                                           gpu_runtime_state_suspended, gpu_runtime_state_running};
  for (unsigned i = 0; i < sizeof(labels) / sizeof(*labels); ++i) {
    device.runtime_state = states[i];
    draw_power_info(power, &device);
    char text[32] = {0};
    CHECK(mvwinnstr(power, 0, 0, text, getmaxx(power)) != ERR);
    unsigned length = strlen(text);
    while (length > 0 && text[length - 1] == ' ')
      text[--length] = '\0';
    CHECK(strcmp(text, labels[i]) == 0);
    draw_memory_clock_info(memory_clock, &device, true);
    CHECK(mvwinnstr(memory_clock, 0, 0, text, getmaxx(memory_clock)) != ERR);
    length = strlen(text);
    while (length > 0 && text[length - 1] == ' ')
      text[--length] = '\0';
    CHECK(strcmp(text, clock_labels[i]) == 0);
    // An unqueried clock stays null in both states, even with its limit known.
    SET_GPUINFO_DYNAMIC(&device.dynamic_info, gpu_clock_speed_max, 1800);
    char *json = snapshot(&devices);
    CHECK(json);
    CHECK(strstr(json, "\"gpu_clock\": null"));
    CHECK(strstr(json, "\"mem_clock\": null"));
    CHECK(strstr(json, "\"mem_clock_max\": \"2000MHz\""));
    CHECK(strstr(json,
                 device.runtime_state == gpu_runtime_state_suspended ? "\"suspended\": true" : "\"suspended\": false"));
    CHECK(strstr(json, device.runtime_state == gpu_runtime_state_suspending ? "\"suspending\": true"
                                                                            : "\"suspending\": false"));
    free(json);
  }
  // A running device's measured memory clock still takes precedence over its maximum.
  SET_GPUINFO_DYNAMIC(&device.dynamic_info, mem_clock_speed, 1000);
  draw_memory_clock_info(memory_clock, &device, true);
  char text[32] = {0};
  CHECK(mvwinnstr(memory_clock, 0, 0, text, getmaxx(memory_clock)) != ERR);
  CHECK(!strncmp(text, "MEM 1000MHz", strlen("MEM 1000MHz")));
  delwin(memory_clock);
  delwin(power);
  endwin();
  delscreen(screen);
  fclose(out);
  fclose(in);
  return EXIT_SUCCESS;
}
