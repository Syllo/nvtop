/*
 *
 * Copyright (C) 2017-2021 Maxime Schmitt <maxime.schmitt91@gmail.com>
 *
 * This file is part of Nvtop.
 *
 * Nvtop is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * Nvtop is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with nvtop.  If not, see <http://www.gnu.org/licenses/>.
 *
 */

#include "nvtop/extract_gpuinfo.h"
#include "nvtop/info_messages.h"
#include "nvtop/interface.h"
#include "nvtop/interface_common.h"
#include "nvtop/interface_options.h"
#include "nvtop/time.h"
#include "nvtop/version.h"

#include <fcntl.h>
#include <getopt.h>
#include <ncurses.h>
#include <signal.h>
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <time.h>
#include <unistd.h>

#include <locale.h>
#ifdef __linux__
#include <sys/resource.h>
#endif

static volatile sig_atomic_t signal_exit = 0;
static volatile sig_atomic_t signal_resize_win = 0;
static volatile sig_atomic_t signal_cont_received = 0;

static void exit_handler(int signum) {
  (void)signum;
  signal_exit = 1;
}

static void resize_handler(int signum) {
  (void)signum;
  signal_resize_win = 1;
}

static void cont_handler(int signum) {
  (void)signum;
  signal_cont_received = 1;
}

static FILE *open_snapshot_output(void) {
  fflush(stdout);
  int fd = dup(STDOUT_FILENO);
  if (fd < 0)
    return NULL;
  FILE *output = fdopen(fd, "w");
  if (!output) {
    close(fd);
    return NULL;
  }
  // Keep diagnostics from SDKs on stderr, including logs from asynchronous
  // workers. Snapshot JSON uses the saved stream for the entire backend
  // lifetime; never switch stdout around individual queries or writes.
  if (fcntl(fd, F_SETFD, FD_CLOEXEC) < 0 || dup2(STDERR_FILENO, STDOUT_FILENO) < 0) {
    fclose(output);
    return NULL;
  }
  return output;
}

static void close_snapshot_output(FILE *output) {
  if (!output)
    return;
  // Backends have stopped before restoring stdout. Flush any buffered SDK
  // diagnostics while their destination is still stderr.
  fflush(stdout);
  dup2(fileno(output), STDOUT_FILENO);
  fclose(output);
}

static const char helpstring[] =
    "Available options:\n"
    "  -d --delay                : Select the refresh rate (1 == 0.1s)\n"
    "  -v --version              : Print the version and exit\n"
    "  -c --config-file          : Provide a custom config file location to load/save "
    "preferences\n"
    "  -p --no-plot              : Disable bar plot\n"
    "     --no-headers           : Hide device headers\n"
    "  -P --no-processes         : Disable process list\n"
    "  -u --dynamic-memory-units : Scale process memory units automatically\n"
    "  -M --system-memory        : Show the system RAM instead of the device memory for "
    "devices sharing their memory with the host (interactive mode)\n"
    "  -r --reverse-abs          : Reverse abscissa: plot the recent data left and "
    "older on the right\n"
    "  -C --no-color             : No colors\n"
    "line information\n"
    "  -f --freedom-unit         : Use fahrenheit\n"
    "  -i --gpu-info             : Show dynamic GPU info bar (clock domains, NVLink "
    "errors)\n"
    "  -X --all-info             : Also show static GPU specs and the secondary clock "
    "domains\n"
    "  -E --encode-hide          : Set encode/decode auto hide time in seconds "
    "(default 30s, negative = always on screen)\n"
    "  -L --legacy-plot          : Use the legacy ncurses line plot style\n"
    "  -B --legacy-bars          : Use the legacy bracketed utilization meters\n"
    "  -h --help                 : Print help and exit\n"
    "  -s --snapshot             : Output the current gpu stats without ncurses"
    "(useful for scripting)\n"
    "  -l --loop                 : Output the current gpu stats without ncurses in a loop\n"
    "  -t --type                 : Show only processes of this type: graphics, compute or all\n"
    "     --user                 : Show only the processes of this user\n"
    "  -U --hide-user            : Hide the processes of these comma separated users\n";

static const char versionString[] = "nvtop version " NVTOP_VERSION_STRING;

// Backends that provide HVX/HMX metrics get the NPU-specific default plots.
// Static info is not populated yet here, so match the gpu_vendor .name of
// extract_npuinfo_qualcomm.c and extract_npuinfo_qaic.c.
static const char *const npu_plot_vendor_names[] = {"QCOM-NPU", "Qualcomm Cloud AI"};

static bool vendor_uses_npu_plots(const struct gpu_vendor *vendor) {
  if (!vendor->name)
    return false;
  for (size_t i = 0; i < sizeof(npu_plot_vendor_names) / sizeof(npu_plot_vendor_names[0]); ++i) {
    if (strcmp(vendor->name, npu_plot_vendor_names[i]) == 0)
      return true;
  }
  return false;
}

// Long-only options take a value past any short option character
enum { OPT_USER = 256 };

static const struct option long_opts[] = {
    {.name = "delay", .has_arg = required_argument, .flag = NULL, .val = 'd'},
    {.name = "version", .has_arg = no_argument, .flag = NULL, .val = 'v'},
    {.name = "help", .has_arg = no_argument, .flag = NULL, .val = 'h'},
    {.name = "config-file", .has_arg = required_argument, .flag = NULL, .val = 'c'},
    {.name = "no-color", .has_arg = no_argument, .flag = NULL, .val = 'C'},
    {.name = "no-colour", .has_arg = no_argument, .flag = NULL, .val = 'C'},
    {.name = "freedom-unit", .has_arg = no_argument, .flag = NULL, .val = 'f'},
    {.name = "gpu-info", .has_arg = no_argument, .flag = NULL, .val = 'i'},
    {.name = "all-info", .has_arg = no_argument, .flag = NULL, .val = 'X'},
    {.name = "encode-hide", .has_arg = required_argument, .flag = NULL, .val = 'E'},
    {.name = "no-plot", .has_arg = no_argument, .flag = NULL, .val = 'p'},
    {.name = "no-headers", .has_arg = no_argument, .flag = NULL, .val = 'H'},
    {.name = "no-processes", .has_arg = no_argument, .flag = NULL, .val = 'P'},
    {.name = "dynamic-memory-units", .has_arg = no_argument, .flag = NULL, .val = 'u'},
    {.name = "system-memory", .has_arg = no_argument, .flag = NULL, .val = 'M'},
    {.name = "reverse-abs", .has_arg = no_argument, .flag = NULL, .val = 'r'},
    {.name = "legacy-plot", .has_arg = no_argument, .flag = NULL, .val = 'L'},
    {.name = "legacy-bars", .has_arg = no_argument, .flag = NULL, .val = 'B'},
    {.name = "snapshot", .has_arg = no_argument, .flag = NULL, .val = 's'},
    {.name = "loop", .has_arg = no_argument, .flag = NULL, .val = 'l'},
    {.name = "type", .has_arg = required_argument, .flag = NULL, .val = 't'},
    {.name = "user", .has_arg = required_argument, .flag = NULL, .val = OPT_USER},
    {.name = "hide-user", .has_arg = required_argument, .flag = NULL, .val = 'U'},
    {0, 0, 0, 0},
};

static const char opts[] = "hvd:c:CfE:pPrislXuMLBt:U:";

// Some backends keep many file descriptors open, e.g. Intel xe opens a perf
// counter per engine and per SR-IOV function, which can go past the usual soft
// limit of 1024. Raise the soft limit to the hard limit, which needs no
// privileges. On failure the limit is left as it was.
static void raise_open_files_limit(void) {
#ifdef __linux__
  struct rlimit limit;
  if (getrlimit(RLIMIT_NOFILE, &limit) == 0 && limit.rlim_cur < limit.rlim_max) {
    limit.rlim_cur = limit.rlim_max;
    (void)setrlimit(RLIMIT_NOFILE, &limit);
  }
#endif
}

int main(int argc, char **argv) {
  (void)setlocale(LC_CTYPE, "");

  opterr = 0;
  bool update_interval_option_set = false;
  int update_interval_option;
  bool no_color_option = false;
  bool use_fahrenheit_option = false;
  bool hide_plot_option = false;
  bool hide_headers_option = false;
  bool hide_processes_option = false;
  bool show_system_memory_option = false;
  bool reverse_plot_direction_option = false;
  bool legacy_plot_option = false;
  bool legacy_bars_option = false;
  bool encode_decode_timer_option_set = false;
  bool show_gpu_info_bar = false;
  bool show_all_info_bar = false;
  bool dynamic_memory_units_option = false;
  bool show_snapshot = false;
  bool loop_snapshot = false;
  double encode_decode_hide_time = -1.;
  char *custom_config_file_path = NULL;
  char *filter_user_option = NULL;
  char *hide_users_option = NULL;
  nvtop_interface_option process_filter_options = {.show_graphical_processes = true, .show_compute_processes = true};
  bool filter_type_option_set = false;
  while (true) {
    int optchar = getopt_long(argc, argv, opts, long_opts, NULL);
    if (optchar == -1)
      break;
    switch (optchar) {
    case 'd': {
      char *endptr = NULL;
      long int delay_val = strtol(optarg, &endptr, 0);
      if (endptr == optarg) {
        fprintf(stderr, "Error: The delay must be a positive value "
                        "representing tenths of seconds\n");
        exit(EXIT_FAILURE);
      }
      if (delay_val < 0) {
        fprintf(stderr, "Error: A negative delay requires a time machine!\n");
        exit(EXIT_FAILURE);
      }
      update_interval_option_set = true;
      update_interval_option = (int)delay_val * 100u;
      if (update_interval_option > 99900)
        update_interval_option = 99900;
      if (update_interval_option < 100)
        update_interval_option = 100;
    } break;
    case 'v':
      printf("%s\n", versionString);
      exit(EXIT_SUCCESS);
    case 'h':
      printf("%s\n%s", versionString, helpstring);
      exit(EXIT_SUCCESS);
    case 'c':
      custom_config_file_path = optarg;
      break;
    case 'C':
      no_color_option = true;
      break;
    case 'f':
      use_fahrenheit_option = true;
      break;
    case 'i':
      show_gpu_info_bar = true;
      break;
    case 'X':
      show_all_info_bar = true;
      break;
    case 'E': {
      if (sscanf(optarg, "%lf", &encode_decode_hide_time) == EOF) {
        fprintf(stderr, "Invalid format for encode/decode hide time: %s\n", optarg);
        exit(EXIT_FAILURE);
      }
      encode_decode_timer_option_set = true;
    } break;
    case 'p':
      hide_plot_option = true;
      break;
    case 'H': // --no-headers
      hide_headers_option = true;
      break;
    case 'P':
      hide_processes_option = true;
      break;
    case 'M':
      show_system_memory_option = true;
      break;
    case 'u':
      dynamic_memory_units_option = true;
      break;
    case 'r':
      reverse_plot_direction_option = true;
      break;
    case 'L':
      legacy_plot_option = true;
      break;
    case 'B':
      legacy_bars_option = true;
      break;
    case 's':
      show_snapshot = true;
      break;
    case 'l':
      loop_snapshot = true;
      break;
    case 't':
      if (strcmp(optarg, "graphics") != 0 && strcmp(optarg, "compute") != 0 && strcmp(optarg, "all") != 0) {
        fprintf(stderr, "Error: The process type must be one of graphics, compute or all\n");
        exit(EXIT_FAILURE);
      }
      process_filter_options.show_graphical_processes = strcmp(optarg, "compute") != 0;
      process_filter_options.show_compute_processes = strcmp(optarg, "graphics") != 0;
      filter_type_option_set = true;
      break;
    case OPT_USER:
      filter_user_option = optarg;
      if (!interface_set_filter_user(&process_filter_options, optarg)) {
        fprintf(stderr, "Error: --user requires a name without whitespace (maximum %zu characters)\n",
                sizeof(process_filter_options.filter_user_name) - 1);
        exit(EXIT_FAILURE);
      }
      break;
    case 'U':
      hide_users_option = optarg;
      if (!interface_set_hidden_users(&process_filter_options, optarg)) {
        fprintf(stderr, "Error: --hide-user requires nonempty names separated by commas (maximum %zu characters)\n",
                sizeof(process_filter_options.hide_user_names) - 1);
        exit(EXIT_FAILURE);
      }
      break;
    case ':':
    case '?':
      switch (optopt) {
      case 'd':
        fprintf(stderr, "Error: The delay option takes a positive value "
                        "representing tenths of seconds\n");
        break;
      case 't':
        fprintf(stderr, "Error: --type requires one of graphics, compute or all\n");
        break;
      case OPT_USER:
        fprintf(stderr, "Error: --user requires a user name\n");
        break;
      case 'U':
        fprintf(stderr, "Error: --hide-user requires a comma separated list of user names\n");
        break;
      default:
        fprintf(stderr, "Unhandled error in getopt missing argument\n");
        exit(EXIT_FAILURE);
        break;
      }
      exit(EXIT_FAILURE);
    }
  }

  setenv("ESCDELAY", "10", 1);

  struct sigaction siga;
  siga.sa_flags = 0;
  sigemptyset(&siga.sa_mask);
  siga.sa_handler = exit_handler;

  if (sigaction(SIGINT, &siga, NULL) != 0) {
    perror("Impossible to set signal handler for SIGINT: ");
    exit(EXIT_FAILURE);
  }
  if (sigaction(SIGQUIT, &siga, NULL) != 0) {
    perror("Impossible to set signal handler for SIGQUIT: ");
    exit(EXIT_FAILURE);
  }
  siga.sa_handler = resize_handler;
  if (sigaction(SIGWINCH, &siga, NULL) != 0) {
    perror("Impossible to set signal handler for SIGWINCH: ");
    exit(EXIT_FAILURE);
  }
  siga.sa_handler = cont_handler;
  if (sigaction(SIGCONT, &siga, NULL) != 0) {
    perror("Impossible to set signal handler for SIGCONT: ");
    exit(EXIT_FAILURE);
  }

  raise_open_files_limit();
  FILE *snapshot_output = NULL;
  if (show_snapshot || loop_snapshot) {
    snapshot_output = open_snapshot_output();
    if (!snapshot_output) {
      perror("Cannot prepare snapshot output");
      return EXIT_FAILURE;
    }
  }
  unsigned allDevCount = 0;
  LIST_HEAD(monitoredGpus);
  LIST_HEAD(nonMonitoredGpus);
  if (!gpuinfo_init_info_extraction(&allDevCount, &monitoredGpus)) {
    close_snapshot_output(snapshot_output);
    return EXIT_FAILURE;
  }
  if (allDevCount == 0) {
    fprintf(snapshot_output ? snapshot_output : stdout, "No GPU to monitor.\n");
    close_snapshot_output(snapshot_output);
    return EXIT_SUCCESS;
  }

  if (show_snapshot || loop_snapshot) {
    struct gpu_info *device;
    list_for_each_entry(device, &monitoredGpus, list)
      gpuinfo_set_device_monitored(device, true);
    gpuinfo_populate_static_infos(&monitoredGpus);

    // Always do a refresh followed by a short sleep to have valid cycle based
    // metrics
    gpuinfo_refresh_dynamic_info(&monitoredGpus);
    gpuinfo_refresh_processes(&monitoredGpus);
    gpuinfo_utilisation_rate(&monitoredGpus);
    // Default to 0.1 sec
    if (!update_interval_option_set)
      update_interval_option = 100;

    do {
#if _POSIX_C_SOURCE >= 199309L
      struct timespec tv = {.tv_sec = update_interval_option / 1000,
                            .tv_nsec = (update_interval_option % 1000) * 1000000};
      nanosleep(&tv, &tv);
#else
      int sec = update_interval_option / 1000;
      sleep(sec > 0 ? sec : 1);
#endif
      gpuinfo_refresh_dynamic_info(&monitoredGpus);
      if (gpuinfo_exit_request())
        break;
      gpuinfo_refresh_processes(&monitoredGpus);
      gpuinfo_utilisation_rate(&monitoredGpus);
      gpuinfo_fix_dynamic_info_from_process_info(&monitoredGpus);
      print_snapshot(snapshot_output, &monitoredGpus, use_fahrenheit_option, hide_processes_option,
                     &process_filter_options);
      // Deliver JSON to pipes before waiting for SDK workers during shutdown.
      fflush(snapshot_output);
    } while (loop_snapshot && !signal_exit);

    gpuinfo_shutdown_info_extraction(&monitoredGpus);
    close_snapshot_output(snapshot_output);
    if (gpuinfo_exit_request()) {
      fprintf(stderr, "%s\n", gpuinfo_exit_request());
      return EXIT_FAILURE;
    }
    return EXIT_SUCCESS;
  }

  unsigned numWarningMessages = 0;
  const char **warningMessages;
  get_info_messages(&monitoredGpus, &numWarningMessages, &warningMessages);

  nvtop_interface_option allDevicesOptions;
  alloc_interface_options_internals(custom_config_file_path, allDevCount, &monitoredGpus, &allDevicesOptions);
  load_interface_options_from_config_file(allDevCount, &allDevicesOptions);
  struct gpu_info *dev;
  unsigned dev_idx = 0;
  list_for_each_entry(dev, &monitoredGpus, list) {
    // Nothing specified in the file
    if (!plot_isset_draw_info(plot_information_count, allDevicesOptions.gpu_specific_opts[dev_idx].to_draw)) {
      allDevicesOptions.gpu_specific_opts[dev_idx].to_draw =
          vendor_uses_npu_plots(dev->vendor) ? plot_npu_default_draw_info() : plot_default_draw_info();
    } else {
      allDevicesOptions.gpu_specific_opts[dev_idx].to_draw =
          plot_remove_draw_info(plot_information_count, allDevicesOptions.gpu_specific_opts[dev_idx].to_draw);
    }
    dev_idx++;
  }
  if (!process_is_field_displayed(process_field_count, allDevicesOptions.process_fields_displayed)) {
    allDevicesOptions.process_fields_displayed = process_default_displayed_field();
  } else {
    allDevicesOptions.process_fields_displayed =
        process_remove_field_to_display(process_field_count, allDevicesOptions.process_fields_displayed);
  }
  interface_normalize_process_sort(&allDevicesOptions, allDevicesOptions.process_fields_displayed);
  if (no_color_option)
    allDevicesOptions.use_color = false;
  if (hide_plot_option)
    allDevicesOptions.hide_plots = true;
  if (hide_headers_option)
    allDevicesOptions.hide_device_headers = true;
  if (hide_processes_option)
    allDevicesOptions.hide_processes_list = true;
  if (filter_type_option_set) {
    allDevicesOptions.show_graphical_processes = process_filter_options.show_graphical_processes;
    allDevicesOptions.show_compute_processes = process_filter_options.show_compute_processes;
  }
  if (filter_user_option)
    snprintf(allDevicesOptions.filter_user_name, sizeof(allDevicesOptions.filter_user_name), "%s",
             process_filter_options.filter_user_name);
  if (hide_users_option)
    snprintf(allDevicesOptions.hide_user_names, sizeof(allDevicesOptions.hide_user_names), "%s",
             process_filter_options.hide_user_names);
  if (encode_decode_timer_option_set) {
    allDevicesOptions.encode_decode_hiding_timer = encode_decode_hide_time;
    if (allDevicesOptions.encode_decode_hiding_timer < 0.)
      allDevicesOptions.encode_decode_hiding_timer = 0.;
  }
  if (reverse_plot_direction_option)
    allDevicesOptions.plot_left_to_right = true;
  if (legacy_plot_option)
    allDevicesOptions.plot_style = nvtop_plot_style_line;
  if (legacy_bars_option)
    allDevicesOptions.meter_style = nvtop_meter_style_legacy;
  if (use_fahrenheit_option)
    allDevicesOptions.temperature_in_fahrenheit = true;
  if (update_interval_option_set)
    allDevicesOptions.update_interval = update_interval_option;
  allDevicesOptions.has_gpu_info_bar = allDevicesOptions.has_gpu_info_bar || show_gpu_info_bar;
  allDevicesOptions.has_all_info_bar = allDevicesOptions.has_all_info_bar || show_all_info_bar;
  allDevicesOptions.dynamic_memory_units = allDevicesOptions.dynamic_memory_units || dynamic_memory_units_option;

  gpuinfo_populate_static_infos(&monitoredGpus);
  // The system memory option is meaningful only for devices sharing their
  // memory with the host, so do not keep it set on dedicated devices.
  for (unsigned i = 0; i < allDevCount; ++i) {
    nvtop_interface_gpu_opts *gpu_opts = &allDevicesOptions.gpu_specific_opts[i];
    gpu_opts->show_system_memory =
        gpu_opts->linkedGpu->static_info.memory_shared_with_host &&
        (gpu_opts->show_system_memory || show_system_memory_option);
  }
  unsigned numMonitoredGpus =
      interface_check_and_fix_monitored_gpus(allDevCount, &monitoredGpus, &nonMonitoredGpus, &allDevicesOptions);

  // Probe for NVLink and ECC support before layout computation
  nvtop_probe_nvlink_list(&monitoredGpus);
  nvtop_probe_ecc_list(&monitoredGpus);
  nvtop_probe_mem_temp_list(&monitoredGpus);

  if (allDevicesOptions.show_startup_messages) {
    bool dont_show_again = show_information_messages(numWarningMessages, warningMessages);
    if (dont_show_again) {
      allDevicesOptions.show_startup_messages = false;
      save_interface_options_to_config_file(allDevCount, &allDevicesOptions);
    }
  }

  struct nvtop_interface *interface =
      initialize_curses(allDevCount, numMonitoredGpus, interface_largest_gpu_name(&monitoredGpus), allDevicesOptions);
  timeout(interface_update_interval(interface));

  double time_slept = interface_update_interval(interface);
  while (!signal_exit) {
    if (signal_resize_win) {
      signal_resize_win = 0;
      update_window_size_to_terminal_size(interface);
    }
    if (signal_cont_received) {
      signal_cont_received = 0;
      update_window_size_to_terminal_size(interface);
    }
    // Keep the NVLink, ECC and memory temperature probes up to date for the
    // current monitored set. When the monitored set changes, the check below
    // re-probes the new set itself before rebuilding the windows.
    nvtop_probe_nvlink_list(&monitoredGpus);
    nvtop_probe_ecc_list(&monitoredGpus);
    nvtop_probe_mem_temp_list(&monitoredGpus);
    interface_check_monitored_gpu_change(&interface, allDevCount, &numMonitoredGpus, &monitoredGpus, &nonMonitoredGpus);
    if (time_slept >= interface_update_interval(interface)) {
      gpuinfo_refresh_dynamic_info(&monitoredGpus);
      if (gpuinfo_exit_request())
        break;
      if (!interface_freeze_processes(interface)) {
        gpuinfo_refresh_processes(&monitoredGpus);
        gpuinfo_utilisation_rate(&monitoredGpus);
        gpuinfo_fix_dynamic_info_from_process_info(&monitoredGpus);
      } else {
        // Keep GPU allocations frozen with the kill menu's process list, while
        // still updating capacity from the current system memory availability.
        struct gpu_info *device;
        list_for_each_entry(device, &monitoredGpus, list)
          gpuinfo_fix_shared_memory_from_process_info(device);
      }
      save_current_data_to_ring(&monitoredGpus, interface);
      timeout(interface_update_interval(interface));
      time_slept = 0.;
    } else {
      int next_sleep = interface_update_interval(interface) - (int)time_slept;
      timeout(next_sleep);
    }
    draw_gpu_info_ncurses(numMonitoredGpus, &monitoredGpus, interface);

    nvtop_time time_before_sleep, time_after_sleep;
    nvtop_get_current_time(&time_before_sleep);
    int input_char = getch();
    nvtop_get_current_time(&time_after_sleep);
    time_slept += nvtop_difftime(time_before_sleep, time_after_sleep) * 1000;
    // An ESC followed by another key is an Alt combination: ignore it, also
    // while typing, so that it neither applies nor edits the text.
    if (input_char == 27) {
      timeout(0);
      int next = getch();
      // A resize right after ESC is not an Alt combination: keep it for the
      // next iteration and handle the ESC alone.
      if (next == KEY_RESIZE)
        ungetch(next);
      else if (next != ERR)
        continue;
    }
    // Text editors consume keys such as q before they reach the main shortcuts.
    if (interface_is_typing_text(interface) && input_char != ERR && input_char != KEY_RESIZE) {
      interface_key(input_char, interface);
      continue;
    }
    switch (input_char) {
    case 27: // ESC alone
      if (is_escape_for_quit(interface) && !interface_escape_clears_filter(interface))
        signal_exit = 1;
      else
        interface_key(27, interface);
      break;
    case KEY_F(10):
      if (is_escape_for_quit(interface))
        signal_exit = 1;
      break;
    case 'q':
      signal_exit = 1;
      break;
    case KEY_RESIZE:
      update_window_size_to_terminal_size(interface);
      break;
    case KEY_F(8):
      // Some drop-down terminals reserve F12 for showing or hiding the terminal.
      interface_key(KEY_F(12), interface);
      break;
    case KEY_F(2):
    case KEY_F(4):
    case '/':
    case KEY_F(5):
    case KEY_F(9):
    case KEY_F(6):
    case KEY_F(12):
    case '+':
    case '-':
    case 12: // Ctrl+L
    case '0':
    case '1':
    case '2':
    case '3':
    case '4':
    case '5':
    case '6':
    case '7':
    case '8':
    case '9':
      interface_key(input_char, interface);
      break;
    case 'k':
    case KEY_UP:
    case 'j':
    case KEY_DOWN:
    case 'h':
    case KEY_LEFT:
    case 'l':
    case KEY_RIGHT:
    case KEY_ENTER:
    case '\n':
      interface_key(input_char, interface);
      break;
    case ERR:
    default:
      break;
    }
  }

  clean_ncurses(interface);
  gpuinfo_shutdown_info_extraction(&monitoredGpus);

  if (gpuinfo_exit_request()) {
    fprintf(stderr, "%s\n", gpuinfo_exit_request());
    return EXIT_FAILURE;
  }
  return EXIT_SUCCESS;
}
