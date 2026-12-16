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

#include "nvtop/hostname.h"
#include "nvtop/interface.h"
#include "nvtop/interface_common.h"
#include "nvtop/interface_options.h"
#include "nvtop/nvtop_modes.h"
#include "nvtop/version.h"

#include <getopt.h>
#include <locale.h>
#include <math.h>
#include <ncurses.h>
#include <signal.h>
#include <stdbool.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

volatile sig_atomic_t signal_exit = 0;
volatile sig_atomic_t signal_resize_win = 0;
volatile sig_atomic_t signal_cont_received = 0;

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

bool vendor_uses_npu_plots(const char *vendor_name) {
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
      char *endptr;
      cli->encode_decode_hide_time = strtod(optarg, &endptr);
      if (endptr == optarg || *endptr != '\0' || !isfinite(cli->encode_decode_hide_time)) {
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

// Load the saved preferences of the devices, then apply the command line on
// top of them
void setup_interface_options(const struct nvtop_cli_options *cli, unsigned allDevCount, struct list_head *monitoredGpus,
                             nvtop_interface_option *allDevicesOptions) {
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
void apply_system_memory_option(const struct nvtop_cli_options *cli, unsigned allDevCount,
                                nvtop_interface_option *allDevicesOptions) {
  for (unsigned i = 0; i < allDevCount; ++i) {
    nvtop_interface_gpu_opts *gpu_opts = &allDevicesOptions->gpu_specific_opts[i];
    gpu_opts->show_system_memory = gpu_opts->linkedGpu->static_info.memory_shared_with_host &&
                                   (gpu_opts->show_system_memory || cli->show_system_memory);
  }
}

// Apply a key read from the terminal. A key requesting to quit sets
// signal_exit.
void handle_input_key(int input_char, struct nvtop_interface *interface) {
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
void handle_pending_resize(struct nvtop_interface *interface) {
  if (signal_resize_win) {
    signal_resize_win = 0;
    update_window_size_to_terminal_size(interface);
  }
  if (signal_cont_received) {
    signal_cont_received = 0;
    update_window_size_to_terminal_size(interface);
  }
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
