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
#include "nvtop/hostname.h"
#include "nvtop/info_messages.h"
#include "nvtop/interface.h"
#include "nvtop/interface_common.h"
#include "nvtop/interface_layout_selection.h"
#include "nvtop/interface_options.h"
#include "nvtop/json/nvtop_json.h"
#include "nvtop/time.h"
#include "nvtop/version.h"

#include <errno.h>
#include <fcntl.h>
#include <getopt.h>
#include <ncurses.h>
#include <signal.h>
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/select.h>
#include <sys/stat.h>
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
    "  -l --loop                 : Output the current gpu stats without ncurses in a loop, as a JSON text\n"
    "                              sequence (RFC 7464)\n"
    "  -R --replay <path>        : Show the stats written by -l, from a file, a named pipe or - for stdin,\n"
    "                              at the pace they were written\n"
    "                              (e.g. nvtop -R <(ssh -n host nvtop -l -d 10))\n"
    "  -t --type                 : Show only processes of this type: graphics, compute or all\n"
    "     --user                 : Show only the processes of this user\n"
    "  -U --hide-user            : Hide the processes of these comma separated users\n";

static const char versionString[] = "nvtop version " NVTOP_VERSION_STRING;

// Backends that provide HVX/HMX metrics get the NPU-specific default plots.
// Static info is not populated yet here, so match the gpu_vendor .name of
// extract_npuinfo_qualcomm.c and extract_npuinfo_qaic.c.
static const char *const npu_plot_vendor_names[] = {"QCOM-NPU", "Qualcomm Cloud AI"};

static bool vendor_uses_npu_plots(const char *vendor_name) {
  if (!vendor_name)
    return false;
  for (size_t i = 0; i < sizeof(npu_plot_vendor_names) / sizeof(npu_plot_vendor_names[0]); ++i) {
    if (strcmp(vendor_name, npu_plot_vendor_names[i]) == 0)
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
    {.name = "replay", .has_arg = required_argument, .flag = NULL, .val = 'R'},
    {.name = "type", .has_arg = required_argument, .flag = NULL, .val = 't'},
    {.name = "user", .has_arg = required_argument, .flag = NULL, .val = OPT_USER},
    {.name = "hide-user", .has_arg = required_argument, .flag = NULL, .val = 'U'},
    {0, 0, 0, 0},
};

static const char opts[] = "hvd:c:CfE:pPrislR:XuMLBt:U:";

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

// Everything the command line can ask for, before any mode is chosen
struct nvtop_cli_options {
  bool update_interval_set;
  int update_interval; // In milliseconds
  bool no_color;
  bool use_fahrenheit;
  bool hide_plot;
  bool hide_headers;
  bool hide_processes;
  bool show_system_memory;
  bool reverse_plot_direction;
  bool legacy_plot;
  bool legacy_bars;
  bool encode_decode_timer_set;
  double encode_decode_hide_time;
  bool show_gpu_info_bar;
  bool show_all_info_bar;
  bool dynamic_memory_units;
  bool show_snapshot;
  bool loop_snapshot;
  char *replay_path; // Path of the snapshots to show, "-" for stdin
  char *custom_config_file_path;
  char *filter_user;
  char *hide_users;
  bool filter_type_set;
  // Holds the parsed process type, user and hidden users filters
  nvtop_interface_option process_filter;
};

static void parse_command_line(int argc, char **argv, struct nvtop_cli_options *cli) {
  *cli = (struct nvtop_cli_options){
      .encode_decode_hide_time = -1.,
      .process_filter = {.show_graphical_processes = true, .show_compute_processes = true},
  };
  opterr = 0;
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
      cli->update_interval_set = true;
      cli->update_interval = (int)delay_val * 100u;
      if (cli->update_interval > 99900)
        cli->update_interval = 99900;
      if (cli->update_interval < 100)
        cli->update_interval = 100;
    } break;
    case 'v':
      printf("%s\n", versionString);
      exit(EXIT_SUCCESS);
    case 'h':
      printf("%s\n%s", versionString, helpstring);
      exit(EXIT_SUCCESS);
    case 'c':
      cli->custom_config_file_path = optarg;
      break;
    case 'C':
      cli->no_color = true;
      break;
    case 'f':
      cli->use_fahrenheit = true;
      break;
    case 'i':
      cli->show_gpu_info_bar = true;
      break;
    case 'X':
      cli->show_all_info_bar = true;
      break;
    case 'E': {
      if (sscanf(optarg, "%lf", &cli->encode_decode_hide_time) == EOF) {
        fprintf(stderr, "Invalid format for encode/decode hide time: %s\n", optarg);
        exit(EXIT_FAILURE);
      }
      cli->encode_decode_timer_set = true;
    } break;
    case 'p':
      cli->hide_plot = true;
      break;
    case 'H': // --no-headers
      cli->hide_headers = true;
      break;
    case 'P':
      cli->hide_processes = true;
      break;
    case 'M':
      cli->show_system_memory = true;
      break;
    case 'u':
      cli->dynamic_memory_units = true;
      break;
    case 'r':
      cli->reverse_plot_direction = true;
      break;
    case 'L':
      cli->legacy_plot = true;
      break;
    case 'B':
      cli->legacy_bars = true;
      break;
    case 's':
      cli->show_snapshot = true;
      break;
    case 'l':
      cli->loop_snapshot = true;
      break;
    case 'R':
      cli->replay_path = optarg;
      break;
    case 't':
      if (strcmp(optarg, "graphics") != 0 && strcmp(optarg, "compute") != 0 && strcmp(optarg, "all") != 0) {
        fprintf(stderr, "Error: The process type must be one of graphics, compute or all\n");
        exit(EXIT_FAILURE);
      }
      cli->process_filter.show_graphical_processes = strcmp(optarg, "compute") != 0;
      cli->process_filter.show_compute_processes = strcmp(optarg, "graphics") != 0;
      cli->filter_type_set = true;
      break;
    case OPT_USER:
      cli->filter_user = optarg;
      if (!interface_set_filter_user(&cli->process_filter, optarg)) {
        fprintf(stderr, "Error: --user requires a name without whitespace (maximum %zu characters)\n",
                sizeof(cli->process_filter.filter_user_name) - 1);
        exit(EXIT_FAILURE);
      }
      break;
    case 'U':
      cli->hide_users = optarg;
      if (!interface_set_hidden_users(&cli->process_filter, optarg)) {
        fprintf(stderr, "Error: --hide-user requires nonempty names separated by commas (maximum %zu characters)\n",
                sizeof(cli->process_filter.hide_user_names) - 1);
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
      case 'R':
        fprintf(stderr, "Error: --replay requires a file, a named pipe or - for stdin\n");
        break;
      default:
        fprintf(stderr, "Unhandled error in getopt missing argument\n");
        exit(EXIT_FAILURE);
        break;
      }
      exit(EXIT_FAILURE);
    }
  }
  if (cli->replay_path && (cli->show_snapshot || cli->loop_snapshot)) {
    fprintf(stderr, "Error: --replay shows the snapshots in the interface, it cannot be combined with -s or -l\n");
    exit(EXIT_FAILURE);
  }
}

static void install_signal_handlers(void) {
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
}

// -s writes one JSON text. -l writes a JSON text sequence (RFC 7464).
static void write_snapshot(FILE *output, const char *host, struct list_head *devices,
                           const struct nvtop_cli_options *cli) {
  // As run_snapshot_mode waits between two snapshots of -l
  struct snapshot_time time =
      snapshot_time_now(cli->loop_snapshot ? (unsigned)(cli->update_interval_set ? cli->update_interval : 100) : 0);
  if (cli->loop_snapshot)
    print_snapshot_record(output, &time, host, devices, cli->hide_processes, &cli->process_filter);
  else
    print_snapshot(output, &time, host, devices, cli->hide_processes, &cli->process_filter);
}

// Print the stats of the devices as JSON, once (-s) or at every interval (-l)
static int run_snapshot_mode(const struct nvtop_cli_options *cli) {
  raise_open_files_limit();
  FILE *snapshot_output = open_snapshot_output();
  if (!snapshot_output) {
    perror("Cannot prepare snapshot output");
    return EXIT_FAILURE;
  }
  unsigned allDevCount = 0;
  LIST_HEAD(monitoredGpus);
  if (!gpuinfo_init_info_extraction(&allDevCount, &monitoredGpus)) {
    close_snapshot_output(snapshot_output);
    return EXIT_FAILURE;
  }
  if (allDevCount == 0) {
    // Keep the output valid JSON: a snapshot without devices
    write_snapshot(snapshot_output, local_hostname(), &monitoredGpus, cli);
    fprintf(stderr, "No GPU to monitor.\n");
    close_snapshot_output(snapshot_output);
    return EXIT_SUCCESS;
  }

  struct gpu_info *device;
  list_for_each_entry(device, &monitoredGpus, list) gpuinfo_set_device_monitored(device, true);
  gpuinfo_populate_static_infos(&monitoredGpus);

  // Always do a refresh followed by a short sleep to have valid cycle based
  // metrics
  gpuinfo_refresh_dynamic_info(&monitoredGpus);
  gpuinfo_refresh_processes(&monitoredGpus);
  gpuinfo_utilisation_rate(&monitoredGpus);
  // Default to 0.1 sec
  int update_interval = cli->update_interval_set ? cli->update_interval : 100;

  do {
#if _POSIX_C_SOURCE >= 199309L
    struct timespec tv = {.tv_sec = update_interval / 1000, .tv_nsec = (update_interval % 1000) * 1000000};
    nanosleep(&tv, &tv);
#else
    int sec = update_interval / 1000;
    sleep(sec > 0 ? sec : 1);
#endif
    gpuinfo_refresh_dynamic_info(&monitoredGpus);
    if (gpuinfo_exit_request())
      break;
    gpuinfo_refresh_processes(&monitoredGpus);
    gpuinfo_utilisation_rate(&monitoredGpus);
    gpuinfo_fix_dynamic_info_from_process_info(&monitoredGpus);
    write_snapshot(snapshot_output, local_hostname(), &monitoredGpus, cli);
    // Deliver JSON to pipes before waiting for SDK workers during shutdown.
    fflush(snapshot_output);
  } while (cli->loop_snapshot && !signal_exit);

  gpuinfo_shutdown_info_extraction(&monitoredGpus);
  close_snapshot_output(snapshot_output);
  if (gpuinfo_exit_request()) {
    fprintf(stderr, "%s\n", gpuinfo_exit_request());
    return EXIT_FAILURE;
  }
  return EXIT_SUCCESS;
}

// Load the saved preferences of the devices, then apply the command line on
// top of them
static void setup_interface_options(const struct nvtop_cli_options *cli, unsigned allDevCount,
                                    struct list_head *monitoredGpus, nvtop_interface_option *allDevicesOptions) {
  alloc_interface_options_internals(cli->custom_config_file_path, allDevCount, monitoredGpus, allDevicesOptions);
  load_interface_options_from_config_file(allDevCount, allDevicesOptions);
  struct gpu_info *dev;
  unsigned dev_idx = 0;
  list_for_each_entry(dev, monitoredGpus, list) {
    // Nothing specified in the file
    if (!plot_isset_draw_info(plot_information_count, allDevicesOptions->gpu_specific_opts[dev_idx].to_draw)) {
      allDevicesOptions->gpu_specific_opts[dev_idx].to_draw =
          vendor_uses_npu_plots(gpuinfo_vendor_name(dev)) ? plot_npu_default_draw_info() : plot_default_draw_info();
    } else {
      allDevicesOptions->gpu_specific_opts[dev_idx].to_draw =
          plot_remove_draw_info(plot_information_count, allDevicesOptions->gpu_specific_opts[dev_idx].to_draw);
    }
    dev_idx++;
  }
  if (!process_is_field_displayed(process_field_count, allDevicesOptions->process_fields_displayed)) {
    allDevicesOptions->process_fields_displayed = process_default_displayed_field();
  } else {
    allDevicesOptions->process_fields_displayed =
        process_remove_field_to_display(process_field_count, allDevicesOptions->process_fields_displayed);
  }
  interface_normalize_process_sort(allDevicesOptions, allDevicesOptions->process_fields_displayed);
  if (cli->no_color)
    allDevicesOptions->use_color = false;
  if (cli->hide_plot)
    allDevicesOptions->hide_plots = true;
  if (cli->hide_headers)
    allDevicesOptions->hide_device_headers = true;
  if (cli->hide_processes)
    allDevicesOptions->hide_processes_list = true;
  if (cli->filter_type_set) {
    allDevicesOptions->show_graphical_processes = cli->process_filter.show_graphical_processes;
    allDevicesOptions->show_compute_processes = cli->process_filter.show_compute_processes;
  }
  if (cli->filter_user)
    snprintf(allDevicesOptions->filter_user_name, sizeof(allDevicesOptions->filter_user_name), "%s",
             cli->process_filter.filter_user_name);
  if (cli->hide_users)
    snprintf(allDevicesOptions->hide_user_names, sizeof(allDevicesOptions->hide_user_names), "%s",
             cli->process_filter.hide_user_names);
  if (cli->encode_decode_timer_set) {
    allDevicesOptions->encode_decode_hiding_timer = cli->encode_decode_hide_time;
    if (allDevicesOptions->encode_decode_hiding_timer < 0.)
      allDevicesOptions->encode_decode_hiding_timer = 0.;
  }
  if (cli->reverse_plot_direction)
    allDevicesOptions->plot_left_to_right = true;
  // A name given to this machine is shown, for this run: F12 saves the
  // choice of the configuration, or of the setup window
  if (hostname_overridden())
    allDevicesOptions->show_hostname = true;
  if (cli->legacy_plot)
    allDevicesOptions->plot_style = nvtop_plot_style_line;
  if (cli->legacy_bars)
    allDevicesOptions->meter_style = nvtop_meter_style_legacy;
  if (cli->use_fahrenheit)
    allDevicesOptions->temperature_in_fahrenheit = true;
  if (cli->replay_path)
    allDevicesOptions->saved_update_interval = allDevicesOptions->update_interval;
  if (cli->update_interval_set)
    allDevicesOptions->update_interval = cli->update_interval;
  allDevicesOptions->has_gpu_info_bar = allDevicesOptions->has_gpu_info_bar || cli->show_gpu_info_bar;
  allDevicesOptions->has_all_info_bar = allDevicesOptions->has_all_info_bar || cli->show_all_info_bar;
  allDevicesOptions->dynamic_memory_units = allDevicesOptions->dynamic_memory_units || cli->dynamic_memory_units;
}

// The system memory option is meaningful only for devices sharing their
// memory with the host, so do not keep it set on dedicated devices. Needs the
// static info of the devices.
static void apply_system_memory_option(const struct nvtop_cli_options *cli, unsigned allDevCount,
                                       nvtop_interface_option *allDevicesOptions) {
  for (unsigned i = 0; i < allDevCount; ++i) {
    nvtop_interface_gpu_opts *gpu_opts = &allDevicesOptions->gpu_specific_opts[i];
    gpu_opts->show_system_memory = gpu_opts->linkedGpu->static_info.memory_shared_with_host &&
                                   (gpu_opts->show_system_memory || cli->show_system_memory);
  }
}

// Apply a key read from the terminal. A key requesting to quit sets
// signal_exit.
static void handle_input_key(int input_char, struct nvtop_interface *interface) {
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
      return;
  }
  // Text editors consume keys such as q before they reach the main shortcuts.
  if (interface_is_typing_text(interface) && input_char != ERR && input_char != KEY_RESIZE) {
    interface_key(input_char, interface);
    return;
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

// Resize the windows after SIGWINCH, or after SIGCONT since the terminal may
// have changed while stopped
static void handle_pending_resize(struct nvtop_interface *interface) {
  if (signal_resize_win) {
    signal_resize_win = 0;
    update_window_size_to_terminal_size(interface);
  }
  if (signal_cont_received) {
    signal_cont_received = 0;
    update_window_size_to_terminal_size(interface);
  }
}

// The ncurses interface monitoring the local devices
static int run_interactive_mode(const struct nvtop_cli_options *cli) {
  raise_open_files_limit();
  unsigned allDevCount = 0;
  LIST_HEAD(monitoredGpus);
  LIST_HEAD(nonMonitoredGpus);
  if (!gpuinfo_init_info_extraction(&allDevCount, &monitoredGpus))
    return EXIT_FAILURE;
  if (allDevCount == 0) {
    fprintf(stdout, "No GPU to monitor.\n");
    return EXIT_SUCCESS;
  }

  unsigned numWarningMessages = 0;
  const char **warningMessages;
  get_info_messages(&monitoredGpus, &numWarningMessages, &warningMessages);

  nvtop_interface_option allDevicesOptions;
  setup_interface_options(cli, allDevCount, &monitoredGpus, &allDevicesOptions);

  gpuinfo_populate_static_infos(&monitoredGpus);
  apply_system_memory_option(cli, allDevCount, &allDevicesOptions);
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
    handle_pending_resize(interface);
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
        list_for_each_entry(device, &monitoredGpus, list) gpuinfo_fix_shared_memory_from_process_info(device);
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
    handle_input_key(input_char, interface);
  }

  clean_ncurses(interface);
  gpuinfo_shutdown_info_extraction(&monitoredGpus);

  if (gpuinfo_exit_request()) {
    fprintf(stderr, "%s\n", gpuinfo_exit_request());
    return EXIT_FAILURE;
  }
  return EXIT_SUCCESS;
}

/*
 * Replay mode: the interface shows the snapshots written by nvtop -l,
 * read from a file, a named pipe or stdin, instead of the local devices.
 */

// Largest update kept, far above what nvtop writes for real systems (about
// 360 KiB for 8 GPUs of 100 processes each), which bounds the memory a
// malformed or hostile input can take. Longer ones are skipped.
#define REPLAY_MAX_UPDATE_LENGTH (4u << 20)

// The layout has room for that many devices, the most an update can hold.
// They are the most shown over the whole replay, as devices join it.
#define REPLAY_MAX_DEVICES SNAPSHOT_MAX_DEVICES
_Static_assert(REPLAY_MAX_DEVICES <= MAX_CHARTS, "replayed devices must fit the layout");

// The name of the vendor of the replayed devices, which have no backend to
// call. It matches none of the backends, which some helpers test before
// handling a device. The name of the vendor in the snapshot is in
// gpu_info.imported.
static char replay_vendor_name[] = "Replay";

// The updates are shown at the pace their writer wrote them: the local time
// since the first update shown advances as much as the time of the updates
// since that of the first. At each interval, the latest update whose time has
// come is shown. One that comes late, after the writer or the network
// stalled, is due at once, so that the replay catches up rather than falls
// behind. An update without a time is due at once, or, from a file, which
// holds all of its updates already, at the next interval.
//
// The pace starts again from an update:
// - whose time went back, e.g. for two recordings one after the other;
// - that comes long after the previous one, more than REPLAY_GAP_INTERVALS
//   times the update_interval of the writer, e.g. a recording appended to
//   another after a reboot, which would otherwise wait out the gap;
// - that arrives early while the reader waited for the input: the writer
//   cannot be ahead of the live stream it sends, so its clock runs faster
//   than the local one, and the pace would fall behind more and more.
//   A file never makes the reader wait: it is paced from its times.
#define REPLAY_GAP_INTERVALS 10u
// The longest gap between two updates when the writer did not tell its
// update_interval
#define REPLAY_LONGEST_GAP_WITHOUT_INTERVAL 5000u

struct replay_input {
  int fd;
  const char *path;
  bool regular_file;
  // End of input, read error, or an input that is no JSON text sequence
  // (framer.not_sequence): nothing more will arrive
  bool ended;
  int read_errno;
  struct snapshot_framer framer;
  // Latest update due and not yet shown
  struct snapshot pending;
  bool has_pending;
  // The next update, not due yet. While there is one, no more input is read:
  // a writer that is ahead waits, and a file is not read whole into memory.
  struct snapshot held;
  bool has_held;
  // The local time and the time of the update the pace starts from: the first
  // with a time, or the first whose time went back, e.g. for two recordings
  // one after the other
  bool paced;
  nvtop_time local_start;
  unsigned long long stream_start, last_time;
  // The update_interval of the writer, 0 until an update tells it
  unsigned update_interval;
  // What was received is used up: the next update arrives live
  bool starved;
  // Problems reported once the terminal is restored
  unsigned invalid_updates, oversized_updates, unmatched_devices;
  const char *last_error;
  // The most left out of one update past the limits of snapshot_parse
  unsigned dropped_devices, dropped_processes, dropped_functions;
  // The newest nvtop_snapshot_format_version received
  unsigned newest_format_version;
  // The host of the latest update shown, empty for none
  char shown_host[sizeof(((struct snapshot *)0)->host)];
};

// Reads the keys from the terminal when stdin is something else, e.g. the
// pipe the updates come from, as less does
static bool replay_keyboard_from_terminal(void) {
  if (isatty(STDIN_FILENO))
    return true;
  int tty = open("/dev/tty", O_RDWR | O_CLOEXEC);
  if (tty < 0 || dup2(tty, STDIN_FILENO) < 0) {
    fprintf(stderr, "Error: cannot open the terminal to read the keyboard (/dev/tty): %s\n", strerror(errno));
    if (tty >= 0)
      close(tty);
    return false;
  }
  close(tty);
  return true;
}

// Returns false on error, or when interrupted (signal_exit set) while waiting
// for the writer of a named pipe
static bool replay_open(const char *path, struct replay_input *input) {
  *input = (struct replay_input){.fd = -1, .path = path};
  snapshot_framer_init(&input->framer, REPLAY_MAX_UPDATE_LENGTH);
  if (strcmp(path, "-") == 0) {
    if (isatty(STDIN_FILENO)) {
      fprintf(stderr, "Error: stdin is a terminal, pipe the output of nvtop -l into nvtop --replay -\n");
      return false;
    }
    input->fd = fcntl(STDIN_FILENO, F_DUPFD_CLOEXEC, 0);
    if (input->fd < 0) {
      perror("Cannot read stdin");
      return false;
    }
  } else {
    // Opening a named pipe waits for its writer. A resize or SIGCONT meanwhile
    // interrupts it: only an exit request stops waiting.
    do
      input->fd = open(path, O_RDONLY | O_CLOEXEC);
    while (input->fd < 0 && errno == EINTR && !signal_exit);
    if (input->fd < 0) {
      if (!(errno == EINTR && signal_exit))
        fprintf(stderr, "Error: cannot open %s: %s\n", path, strerror(errno));
      return false;
    }
    // E.g. /dev/stdin or /dev/tty from a terminal: the keys would be taken for
    // updates
    if (isatty(input->fd)) {
      fprintf(stderr, "Error: %s is a terminal, give nvtop --replay the output of nvtop -l\n", path);
      close(input->fd);
      input->fd = -1;
      return false;
    }
  }
  // Also when the path names stdin another way, e.g. /dev/stdin
  if (!replay_keyboard_from_terminal()) {
    close(input->fd);
    input->fd = -1;
    return false;
  }
  struct stat status;
  input->regular_file = fstat(input->fd, &status) == 0 && S_ISREG(status.st_mode);
  return true;
}

static void replay_close(struct replay_input *input) {
  if (input->has_pending)
    snapshot_free(&input->pending);
  input->has_pending = false;
  if (input->has_held)
    snapshot_free(&input->held);
  input->has_held = false;
  snapshot_framer_free(&input->framer);
  if (input->fd >= 0)
    close(input->fd);
  input->fd = -1;
}

// Nothing more will arrive. A clean end of the input ends the last update
// like an RS, for a writer that put none after it. After an error, reading or
// waiting for the input, the last update may be partial: it is dropped.
static void replay_end(struct replay_input *input, int read_errno) {
  static const char separator = NVTOP_SNAPSHOT_RECORD_SEPARATOR;
  input->read_errno = read_errno;
  input->ended = true;
  if (!read_errno && !snapshot_framer_append(&input->framer, &separator, 1))
    input->read_errno = ENOMEM;
}

// Reads what is available, which does not wait once select reported the
// input readable, nor ever for a file
static void replay_read(struct replay_input *input) {
  char chunk[65536];
  ssize_t size = read(input->fd, chunk, sizeof(chunk));
  if (size > 0) {
    if (!snapshot_framer_append(&input->framer, chunk, (size_t)size))
      replay_end(input, ENOMEM);
    return;
  }
  if (size < 0 && (errno == EINTR || errno == EAGAIN))
    return;
  replay_end(input, size < 0 ? errno : 0);
}

static void replay_keep_most(unsigned *most, unsigned value) {
  if (value > *most)
    *most = value;
}

// The next valid update received, into *update. An input that is no JSON
// text sequence ends the input.
static bool replay_next_update(struct replay_input *input, struct snapshot *update) {
  const char *document;
  size_t length;
  enum snapshot_frame_result result;
  while ((result = snapshot_framer_next(&input->framer, &document, &length)) != snapshot_frame_none) {
    if (result == snapshot_frame_not_sequence) {
      // Nothing of it can be shown: stop reading
      input->ended = true;
      return false;
    }
    if (result == snapshot_frame_too_large) {
      input->oversized_updates++;
      continue;
    }
    const char *error;
    if (!snapshot_parse(document, length, update, &error)) {
      input->invalid_updates++;
      input->last_error = error;
      continue;
    }
    replay_keep_most(&input->dropped_devices, update->dropped_devices);
    replay_keep_most(&input->dropped_processes, update->dropped_processes);
    replay_keep_most(&input->dropped_functions, update->dropped_functions);
    replay_keep_most(&input->newest_format_version, update->format_version);
    return true;
  }
  return false;
}

// Whether an update of that time is due at now
static bool replay_due(const struct replay_input *input, unsigned long long time, nvtop_time now) {
  // In integers: an exact due time is not missed by a rounding
  if (now.tv_sec < input->local_start.tv_sec ||
      (now.tv_sec == input->local_start.tv_sec && now.tv_nsec < input->local_start.tv_nsec))
    return false;
  uint64_t local_elapsed = nvtop_difftime_u64(input->local_start, now);
  return local_elapsed / UINT64_C(1000000) >= time - input->stream_start;
}

// Starts the pace again from the update, received at now, when it is the
// first with a time, or for the reasons told with struct replay_input
static void replay_pace_from(struct replay_input *input, const struct snapshot *update, nvtop_time now,
                             bool arrived_after_wait) {
  if (update->has_update_interval)
    input->update_interval = update->update_interval;
  if (!update->has_time)
    return;
  unsigned long long longest_gap = input->update_interval
                                       ? (unsigned long long)REPLAY_GAP_INTERVALS * input->update_interval
                                       : REPLAY_LONGEST_GAP_WITHOUT_INTERVAL;
  bool restart = !input->paced || update->time < input->last_time || update->time - input->last_time > longest_gap ||
                 (arrived_after_wait && !replay_due(input, update->time, now));
  if (restart) {
    input->paced = true;
    input->local_start = now;
    input->stream_start = update->time;
  }
  input->last_time = update->time;
}

static bool replay_held_due(const struct replay_input *input, nvtop_time now) {
  if (!input->held.has_time)
    return !(input->regular_file && input->has_pending);
  return replay_due(input, input->held.time, now);
}

// Whether a read would not wait: always for a file
static bool replay_readable_now(const struct replay_input *input) {
  if (input->regular_file)
    return true;
  fd_set readable;
  FD_ZERO(&readable);
  FD_SET(input->fd, &readable);
  struct timeval no_wait = {0};
  return select(input->fd + 1, &readable, NULL, NULL, &no_wait) > 0;
}

// Makes the latest update due at now pending, reading as much of the input as
// that takes, without waiting for it. A pipe is read once per call at most:
// one that is always readable, e.g. of updates without a time, would keep the
// interface from refreshing and from reading the keys.
static void replay_advance(struct replay_input *input, nvtop_time now) {
  bool read_once = false;
  while (!signal_exit) {
    if (input->has_held) {
      if (!replay_held_due(input, now))
        return;
      if (input->has_pending)
        snapshot_free(&input->pending);
      input->pending = input->held;
      input->has_pending = true;
      input->held = (struct snapshot){0};
      input->has_held = false;
      continue;
    }
    struct snapshot update;
    if (replay_next_update(input, &update)) {
      replay_pace_from(input, &update, now, input->starved);
      input->starved = false;
      input->held = update;
      input->has_held = true;
      continue;
    }
    if (input->ended)
      return;
    bool readable = replay_readable_now(input);
    if (!readable)
      input->starved = true;
    if (!readable || (read_once && !input->regular_file))
      return;
    replay_read(input);
    read_once = true;
  }
}

// Never more often than the stream, which would bring nothing new, and as
// often while the user chose none: with -d, or in the setup window
static void replay_follow_interval(const struct nvtop_cli_options *cli, struct nvtop_interface *interface,
                                   unsigned update_interval) {
  interface_set_stream_update_interval(interface, (int)update_interval);
  if (!cli->update_interval_set && !interface_update_interval_edited(interface))
    interface_set_update_interval(interface, (int)update_interval);
}

// A stream that got faster is followed once its updates are read, before
// they are shown: they do not wait for the longer interval of the previous
// ones. One that got slower is followed once shown.
static void replay_follow_faster(const struct nvtop_cli_options *cli, struct nvtop_interface *interface,
                                 const struct replay_input *input) {
  if (input->update_interval && (int)input->update_interval < interface_update_interval(interface))
    replay_follow_interval(cli, interface, input->update_interval);
}

// Waits until the input is readable, or a signal arrives
static void replay_wait_readable(struct replay_input *input) {
  fd_set readable;
  FD_ZERO(&readable);
  FD_SET(input->fd, &readable);
  int ready = select(input->fd + 1, &readable, NULL, NULL, NULL);
  if (ready > 0) {
    replay_read(input);
  } else if (ready < 0 && errno != EINTR) {
    replay_end(input, errno);
  }
}

// Waits for the first update listing devices, which sets the devices shown
// and starts the pace, and moves it to *first. Returns false if the input
// ended without one, or on exit request.
static bool replay_wait_first_update(struct replay_input *input, struct snapshot *first) {
  while (!signal_exit) {
    if (replay_next_update(input, first)) {
      if (first->device_count > 0) {
        nvtop_time now;
        nvtop_get_current_time(&now);
        replay_pace_from(input, first, now, false);
        return true;
      }
      snapshot_free(first);
      continue;
    }
    if (input->ended)
      return false;
    if (input->regular_file)
      replay_read(input);
    else
      replay_wait_readable(input);
  }
  return false;
}

// A device of an update is the same as a device shown when both have the same
// PCI address and name. Devices without a PCI address need a name: the
// aggregator lists those of each machine in turn, so once one joins, their
// position in the update is no longer the one they are shown at.
static bool replay_same_device(const struct gpu_info *shown, const struct gpu_info *update) {
  if (strcmp(shown->pdev, update->pdev) != 0)
    return false;
  bool shown_named = GPUINFO_STATIC_FIELD_VALID(&shown->static_info, device_name);
  bool update_named = GPUINFO_STATIC_FIELD_VALID(&update->static_info, device_name);
  if (!shown->pdev[0] && !shown_named)
    return false;
  return shown_named == update_named &&
         (!shown_named || strcmp(shown->static_info.device_name, update->static_info.device_name) == 0);
}

// The label the aggregator names a device with, after its last " @", or NULL
static const char *replay_label(const struct gpu_info *device) {
  if (!GPUINFO_STATIC_FIELD_VALID(&device->static_info, device_name))
    return NULL;
  const char *name = device->static_info.device_name;
  const char *label = NULL;
  for (const char *at = strstr(name, " @"); at; at = strstr(at + 1, " @"))
    label = at + 2;
  // A device without a name is named "@label"
  if (!label && name[0] == '@')
    label = name + 1;
  return label;
}

// Both devices come from the same machine of an aggregated replay, or neither
// is aggregated: a device of another machine never takes the place of one
// shown, even at the same position with the same PCI address
static bool replay_same_label(const struct gpu_info *shown, const struct gpu_info *update) {
  const char *shown_label = replay_label(shown), *update_label = replay_label(update);
  if (!shown_label || !update_label)
    return shown_label == update_label;
  return strcmp(shown_label, update_label) == 0;
}

// A device of an update without a single reading, such as one of a source
// the aggregator lost, is shown like a device missing from it: its charts
// wait rather than record zeros. The charts only draw readings: its process
// list, which the snapshot holds even when empty, does not count.
static void replay_take_device(struct gpu_info *destination, struct gpu_info *source) {
  snapshot_move_device(destination, source);
  bool has_readings = false;
  for (size_t i = 0; !has_readings && i < sizeof(destination->dynamic_info.valid); ++i)
    has_readings = destination->dynamic_info.valid[i] != 0;
  destination->imported->missing = !has_readings;
}

// Gives the devices shown the data of their device in the update: the one
// with the same PCI address and name, or else the one at the same position
// with the same PCI address (or none either) and from the same machine, for
// the devices without a match, such as one renamed.
// A device missing from the update shows no readings rather than old ones.
//
// The devices of the update that match none join those shown, in their order
// of the update, when may_add allows it: devices[] has room for
// REPLAY_MAX_DEVICES. They are added at its end, and *count grows. Those past
// the limit are counted, not shown. Returns the number of devices added.
static unsigned replay_apply_update(struct gpu_info *devices, unsigned *shown_count, bool may_add,
                                    struct snapshot *update, struct replay_input *input) {
  unsigned count = *shown_count;
  unsigned update_count = update->device_count;
  bool *taken = calloc(update_count ? update_count : 1, sizeof(*taken));
  unsigned *source = malloc(count * sizeof(*source));
  if (!taken || !source) {
    free(taken);
    free(source);
    return 0;
  }
  for (unsigned i = 0; i < count; ++i) {
    source[i] = update_count;
    for (unsigned j = 0; j < update_count; ++j) {
      if (!taken[j] && replay_same_device(&devices[i], &update->devices[j])) {
        source[i] = j;
        taken[j] = true;
        break;
      }
    }
  }
  for (unsigned i = 0; i < count; ++i) {
    if (source[i] == update_count && i < update_count && !taken[i] &&
        strcmp(devices[i].pdev, update->devices[i].pdev) == 0 && replay_same_label(&devices[i], &update->devices[i])) {
      source[i] = i;
      taken[i] = true;
    }
  }
  for (unsigned i = 0; i < count; ++i) {
    if (source[i] < update_count) {
      replay_take_device(&devices[i], &update->devices[source[i]]);
    } else {
      // What the vendor answered describes the device: keep it
      struct gpuinfo_imported *imported = devices[i].imported;
      devices[i].imported = NULL;
      snapshot_clear_device(&devices[i]);
      devices[i].imported = imported;
      if (imported)
        imported->missing = true;
      RESET_ALL(devices[i].dynamic_info.valid);
      devices[i].processes_query_succeeded = false;
    }
  }
  // Past the limit, the new devices are counted, also while may_add puts
  // off the others: they would join first
  unsigned added = 0, unmatched = 0, joining = 0;
  for (unsigned j = 0; j < update_count; ++j) {
    if (taken[j])
      continue;
    if (count + joining == REPLAY_MAX_DEVICES) {
      unmatched++;
      continue;
    }
    joining++;
    if (!may_add)
      continue;
    devices[count + added] = (struct gpu_info){0};
    replay_take_device(&devices[count + added], &update->devices[j]);
    added++;
  }
  if (unmatched > input->unmatched_devices)
    input->unmatched_devices = unmatched;
  *shown_count = count + added;
  free(taken);
  free(source);
  return added;
}

static const char *replay_source_name(const struct replay_input *input) {
  return strcmp(input->path, "-") == 0 ? "stdin" : input->path;
}

// The shortcut bar shows the host of the devices, or else where they are read
// from. An aggregated snapshot has no host: its devices name theirs.
static void replay_set_label(struct replay_input *input, const struct snapshot *update, bool force) {
  if (!force && strcmp(input->shown_host, update->host) == 0)
    return;
  snprintf(input->shown_host, sizeof(input->shown_host), "%s", update->host);
  char label[sizeof(input->shown_host) + 32];
  if (input->shown_host[0])
    snprintf(label, sizeof(label), "replaying @%s", input->shown_host);
  else
    snprintf(label, sizeof(label), "replay %s", replay_source_name(input));
  interface_set_shortcut_bar_label(label);
}

static void replay_report(const struct replay_input *input) {
  if (input->framer.not_sequence)
    fprintf(stderr,
            "Error: %s is not the output of nvtop -l, a JSON text sequence (RFC 7464) starting with an RS (0x1E)\n",
            replay_source_name(input));
  if (input->invalid_updates)
    fprintf(stderr, "%u update(s) of the replay could not be read: %s\n", input->invalid_updates, input->last_error);
  if (input->oversized_updates)
    fprintf(stderr, "%u update(s) of the replay longer than %u MiB were skipped\n", input->oversized_updates,
            REPLAY_MAX_UPDATE_LENGTH >> 20);
  if (input->unmatched_devices)
    fprintf(stderr, "%u device(s) past the first %u shown in the replay were not shown\n", input->unmatched_devices,
            REPLAY_MAX_DEVICES);
  if (input->dropped_devices)
    fprintf(stderr, "%u device(s) past the first %u of an update were not shown\n", input->dropped_devices,
            SNAPSHOT_MAX_DEVICES);
  if (input->dropped_processes)
    fprintf(stderr, "%u process(es) past the first %u of a device were not shown\n", input->dropped_processes,
            SNAPSHOT_MAX_PROCESSES);
  if (input->dropped_functions)
    fprintf(stderr, "%u SR-IOV function(s) past the first %u of a device were not shown\n", input->dropped_functions,
            SNAPSHOT_MAX_SRIOV_FUNCTIONS);
  if (input->newest_format_version > NVTOP_SNAPSHOT_FORMAT_VERSION)
    fprintf(
        stderr,
        "The replay was written by a newer nvtop (snapshot format %u, this one reads %d): some of it may not show\n",
        input->newest_format_version, NVTOP_SNAPSHOT_FORMAT_VERSION);
  if (input->read_errno)
    fprintf(stderr, "Reading the replay failed: %s\n", strerror(input->read_errno));
}

// The default options of a device that joins the replay: those of nvtop
// without a configuration for it
static nvtop_interface_gpu_opts replay_default_gpu_opts(const struct nvtop_cli_options *cli, struct gpu_info *device) {
  return (nvtop_interface_gpu_opts){
      .to_draw =
          vendor_uses_npu_plots(gpuinfo_vendor_name(device)) ? plot_npu_default_draw_info() : plot_default_draw_info(),
      .show_system_memory = device->static_info.memory_shared_with_host && cli->show_system_memory,
      .linkedGpu = device,
  };
}

// Shows the devices from first to count, which joined the replay. They are
// monitored after those already monitored, so that these keep their charts.
static bool replay_add_devices(const struct nvtop_cli_options *cli, struct gpu_info *devices,
                               struct gpu_vendor *vendors, unsigned first, unsigned count,
                               struct nvtop_interface **interface, unsigned *numMonitoredGpus,
                               struct list_head *monitoredGpus, struct list_head *nonMonitoredGpus) {
  nvtop_interface_gpu_opts added_opts[REPLAY_MAX_DEVICES];
  for (unsigned i = first; i < count; ++i) {
    vendors[i] =
        (struct gpu_vendor){.name = replay_vendor_name, .processing_unit = devices[i].imported->processing_unit};
    devices[i].vendor = &vendors[i];
    added_opts[i - first] = replay_default_gpu_opts(cli, &devices[i]);
  }
  return interface_add_monitored_devices(interface, added_opts, count - first, numMonitoredGpus, monitoredGpus,
                                         nonMonitoredGpus);
}

// The interface, showing the devices of the snapshots read from a file, a
// named pipe or stdin
static int run_replay_mode(const struct nvtop_cli_options *cli) {
  struct replay_input input;
  struct snapshot first;
  if (!replay_open(cli->replay_path, &input)) {
    snapshot_framer_free(&input.framer);
    return signal_exit ? EXIT_SUCCESS : EXIT_FAILURE;
  }
  if (!replay_wait_first_update(&input, &first)) {
    int status = signal_exit ? EXIT_SUCCESS : EXIT_FAILURE;
    if (!signal_exit && !input.framer.not_sequence)
      fprintf(stderr, "No device to show in %s\n", replay_source_name(&input));
    replay_report(&input);
    replay_close(&input);
    return status;
  }

  // The first update sets the devices shown, and the others join them. Each
  // has a vendor of its own, for the kind of processing unit the interface
  // reads from it. The room for all of them keeps their place in memory, which
  // the lists and options point to.
  unsigned allDevCount = first.device_count;
  struct gpu_info *devices = calloc(REPLAY_MAX_DEVICES, sizeof(*devices));
  struct gpu_vendor *vendors = calloc(REPLAY_MAX_DEVICES, sizeof(*vendors));
  if (!devices || !vendors) {
    perror("Cannot allocate the replayed devices");
    free(devices);
    free(vendors);
    snapshot_free(&first);
    replay_close(&input);
    return EXIT_FAILURE;
  }
  LIST_HEAD(monitoredGpus);
  LIST_HEAD(nonMonitoredGpus);
  for (unsigned i = 0; i < allDevCount; ++i) {
    replay_take_device(&devices[i], &first.devices[i]);
    vendors[i] =
        (struct gpu_vendor){.name = replay_vendor_name, .processing_unit = devices[i].imported->processing_unit};
    devices[i].vendor = &vendors[i];
    list_add_tail(&devices[i].list, &monitoredGpus);
  }

  // The startup messages are about the local drivers: none here
  nvtop_interface_option allDevicesOptions;
  setup_interface_options(cli, allDevCount, &monitoredGpus, &allDevicesOptions);
  allDevicesOptions.imported_processes = true;
  // The interface refreshes as often as the writer of the replay writes,
  // or less often if given a longer -d. The configuration keeps its own
  // interval.
  if (first.has_update_interval) {
    allDevicesOptions.stream_update_interval = (int)first.update_interval;
    if (!cli->update_interval_set)
      allDevicesOptions.update_interval = (int)first.update_interval;
  }
  apply_system_memory_option(cli, allDevCount, &allDevicesOptions);
  unsigned numMonitoredGpus =
      interface_check_and_fix_monitored_gpus(allDevCount, &monitoredGpus, &nonMonitoredGpus, &allDevicesOptions);
  nvtop_probe_ecc_list(&monitoredGpus);
  nvtop_probe_nvlink_list(&monitoredGpus);
  nvtop_probe_mem_temp_list(&monitoredGpus);

  struct nvtop_interface *interface =
      initialize_curses(allDevCount, numMonitoredGpus, interface_largest_gpu_name(&monitoredGpus), allDevicesOptions);
  replay_set_label(&input, &first, true);
  snapshot_free(&first);
  save_current_data_to_ring(&monitoredGpus, interface);

  nvtop_time last_update;
  nvtop_get_current_time(&last_update);
  bool ended = false, out_of_memory = false;
  bool redraw = true;
  while (!signal_exit) {
    if (signal_resize_win || signal_cont_received)
      redraw = true;
    handle_pending_resize(interface);
    struct nvtop_interface *previous_interface = interface;
    interface_check_monitored_gpu_change(&interface, allDevCount, &numMonitoredGpus, &monitoredGpus, &nonMonitoredGpus);
    // The new windows were laid out after probing the new monitored set
    if (interface != previous_interface)
      redraw = true;

    // At each interval, show the latest update due. Without one, the charts
    // wait rather than repeat old values. Once the input ended and its last
    // update was shown for an interval, exit.
    nvtop_time now;
    nvtop_get_current_time(&now);
    int interval = interface_update_interval(interface);
    double elapsed = nvtop_difftime(last_update, now) * 1000.;
    if (elapsed >= interval) {
      replay_advance(&input, now);
      bool updated = input.has_pending;
      if (updated) {
        unsigned shown = allDevCount;
        bool may_add = interface_can_add_devices(interface);
        if (replay_apply_update(devices, &allDevCount, may_add, &input.pending, &input) &&
            !replay_add_devices(cli, devices, vendors, shown, allDevCount, &interface, &numMonitoredGpus,
                                &monitoredGpus, &nonMonitoredGpus)) {
          out_of_memory = true;
          break;
        }
        replay_set_label(&input, &input.pending, false);
        if (input.pending.has_update_interval)
          replay_follow_interval(cli, interface, input.pending.update_interval);
        snapshot_free(&input.pending);
        input.has_pending = false;
        save_current_data_to_ring(&monitoredGpus, interface);
      }
      if (!updated && input.ended && !input.has_held) {
        ended = true;
        break;
      }
      last_update = now;
      elapsed = 0.;
      redraw = true;
    }
    if (redraw)
      draw_gpu_info_ncurses(numMonitoredGpus, &monitoredGpus, interface);
    redraw = false;

    replay_follow_faster(cli, interface, &input);

    // Wait for the next interval, a key or more input
    int remaining = interface_update_interval(interface) - (int)elapsed;
    if (remaining < 0)
      remaining = 0;
    fd_set readable;
    FD_ZERO(&readable);
    FD_SET(STDIN_FILENO, &readable);
    int max_fd = STDIN_FILENO;
    // An update held waits for its time: the next ones can wait to be read
    bool watch_input = !input.regular_file && !input.ended && !input.has_held;
    if (watch_input) {
      FD_SET(input.fd, &readable);
      if (input.fd > max_fd)
        max_fd = input.fd;
    }
    struct timeval wait = {.tv_sec = remaining / 1000, .tv_usec = (remaining % 1000) * 1000};
    int ready = select(max_fd + 1, &readable, NULL, NULL, &wait);
    if (ready > 0 && watch_input && FD_ISSET(input.fd, &readable)) {
      nvtop_get_current_time(&now);
      replay_advance(&input, now);
    }
    // ncurses may hold keys it already read from the terminal: always ask it
    timeout(0);
    int input_char;
    while (!signal_exit && (input_char = getch()) != ERR) {
      handle_input_key(input_char, interface);
      redraw = true;
    }
  }

  clean_ncurses(interface);
  if (ended)
    fprintf(stderr, "The replay of %s ended\n", replay_source_name(&input));
  if (out_of_memory)
    fprintf(stderr, "Cannot allocate the devices that joined the replay\n");
  replay_report(&input);
  int status = input.read_errno || out_of_memory ? EXIT_FAILURE : EXIT_SUCCESS;
  for (unsigned i = 0; i < allDevCount; ++i)
    snapshot_clear_device(&devices[i]);
  free(devices);
  free(vendors);
  replay_close(&input);
  return status;
}

int main(int argc, char **argv) {
  (void)setlocale(LC_CTYPE, "");

  struct nvtop_cli_options cli;
  parse_command_line(argc, argv, &cli);

  setenv("ESCDELAY", "10", 1);
  install_signal_handlers();

  if (cli.show_snapshot || cli.loop_snapshot)
    return run_snapshot_mode(&cli);
  if (cli.replay_path)
    return run_replay_mode(&cli);
  return run_interactive_mode(&cli);
}
