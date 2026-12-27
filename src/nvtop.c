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
#include "nvtop/interface.h"
#include "nvtop/interface_common.h"
#include "nvtop/interface_options.h"
#include "nvtop/nvtop_modes.h"
#include "nvtop/process_filter.h"
#include "nvtop/version.h"

#include <ctype.h>
#include <errno.h>
#include <getopt.h>
#include <limits.h>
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

static const char helpstring[] = "Usage: nvtop [options]\n"
                                 "\n"
                                 "Display:\n"
                                 "  -d, --delay=N               Refresh every N tenths of a second (10 = 1 s)\n"
                                 "  -c, --config-file=FILE      Load and save preferences at FILE\n"
                                 "  -p, --no-plot               Hide history charts\n"
                                 "      --no-headers            Hide device headers\n"
                                 "  -P, --no-processes          Hide the process list\n"
                                 "      --no-function-bar       Hide the main function bar\n"
                                 "      --no-mouse              Leave mouse input to the terminal\n"
                                 "  -C, --no-color              Use monochrome output\n"
                                 "  -u, --dynamic-memory-units  Scale process memory units automatically\n"
                                 "  -M, --system-memory         Show system RAM for shared-memory devices\n"
                                 "  -r, --reverse-abs           Show newest chart readings on the left\n"
                                 "  -f, --freedom-unit          Show temperatures in Fahrenheit\n"
                                 "  -i, --gpu-info              Show clock domains and NVLink errors\n"
                                 "  -X, --all-info              Also show static specs and secondary clocks\n"
                                 "  -E, --encode-hide=SECONDS   Hide idle encoder/decoder meters after SECONDS\n"
                                 "                              (default 30; negative keeps them visible)\n"
                                 "  -L, --legacy-plot           Use legacy line-drawing charts\n"
                                 "  -B, --legacy-bars           Use bracketed utilization meters\n"
                                 "      --amdgpu-pcie-bw        Read AMDGPU PCIe bandwidth (slow on older GPUs)\n"
                                 "      --sleep-after=SECONDS   Let idle devices sleep after SECONDS of inactivity\n"
                                 "                              (default 30); 'never' always reads them at the\n"
                                 "                              refresh rate\n"
                                 "\n"
                                 "Process filters:\n"
                                 "  -t, --type=TYPES            Show only these process types (comma separated):\n"
                                 "                              graphics, compute, video, idle, unknown or all\n"
                                 "      --user=NAME             Show only this user's processes\n"
                                 "  -U, --hide-user=NAMES       Hide these users' processes (comma separated)\n"
                                 "\n"
                                 "Output and replay:\n"
                                 "  -s, --snapshot              Print one JSON snapshot and exit\n"
                                 "  -l, --loop                  Write JSON snapshots continuously (RFC 7464)\n"
                                 "  -R, --replay=PATH           Display a stream written by -l, from a file,\n"
                                 "                              a named pipe or - for stdin\n"
                                 "                              e.g. nvtop -R <(ssh -n host nvtop -l -d 10)\n"
                                 "\n"
                                 "  -h, --help                  Print this help and exit\n"
                                 "  -v, --version               Print the version and exit\n"
                                 "\n"
                                 "Press F1 inside nvtop for interactive help.\n"
                                 "See 'man nvtop' for more information.\n";

static const char versionString[] = "nvtop version " NVTOP_VERSION_STRING;

// Long-only options take a value past any short option character
enum { OPT_USER = 256, OPT_NO_MOUSE, OPT_AMDGPU_PCIE_BW, OPT_NO_FUNCTION_BAR, OPT_SLEEP_AFTER };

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
    {.name = "no-function-bar", .has_arg = no_argument, .flag = NULL, .val = OPT_NO_FUNCTION_BAR},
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
    {.name = "no-mouse", .has_arg = no_argument, .flag = NULL, .val = OPT_NO_MOUSE},
    {.name = "amdgpu-pcie-bw", .has_arg = no_argument, .flag = NULL, .val = OPT_AMDGPU_PCIE_BW},
    {.name = "sleep-after", .has_arg = required_argument, .flag = NULL, .val = OPT_SLEEP_AFTER},
    {.name = "hide-user", .has_arg = required_argument, .flag = NULL, .val = 'U'},
    {0, 0, 0, 0},
};

static const char opts[] = "hvd:c:CfE:pPrislR:XuMLBt:U:";

static void parse_command_line(int argc, char **argv, struct nvtop_cli_options *cli) {
  *cli = (struct nvtop_cli_options){
      .encode_decode_hide_time = -1.,
      .process_filter = {.show_graphical_processes = true,
                         .show_compute_processes = true,
                         .show_video_processes = true,
                         .show_idle_processes = true,
                         .show_unknown_processes = true},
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
        fprintf(stderr, "nvtop: the delay must be a positive value "
                        "representing tenths of seconds\n");
        exit(EXIT_FAILURE);
      }
      if (delay_val < 0) {
        fprintf(stderr, "nvtop: a negative delay requires a time machine!\n");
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
      printf("nvtop " NVTOP_VERSION_STRING " - " NVTOP_COPYRIGHT "\n" NVTOP_LICENSE "\n\n%s", helpstring);
      exit(EXIT_SUCCESS);
    case 'c':
      cli->custom_config_file_path = optarg;
      break;
    case 'C':
      cli->no_color = true;
      break;
    case OPT_NO_MOUSE:
      cli->no_mouse = true;
      break;
    case OPT_AMDGPU_PCIE_BW:
      cli->enable_amdgpu_pcie_bw = true;
      break;
    case OPT_SLEEP_AFTER: {
      cli->sleep_after_set = true;
      cli->let_devices_sleep = strcmp(optarg, "never") != 0;
      if (!cli->let_devices_sleep)
        break;
      char *endptr;
      errno = 0;
      unsigned long seconds = strtoul(optarg, &endptr, 10);
      if (!isdigit((unsigned char)optarg[0]) || *endptr != '\0') {
        fprintf(stderr, "nvtop: --sleep-after requires a number of seconds or never\n");
        exit(EXIT_FAILURE);
      }
      cli->sleep_after = interface_clamp_sleep_after(errno || seconds > UINT_MAX ? UINT_MAX : (unsigned)seconds);
    } break;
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
        fprintf(stderr, "nvtop: invalid encode/decode hide time: %s\n", optarg);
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
    case OPT_NO_FUNCTION_BAR:
      cli->hide_function_bar = true;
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
      if (!process_filter_set_types(&cli->process_filter, optarg)) {
        fprintf(stderr, "nvtop: the process types must be a comma separated list of graphics, compute, video,"
                        " idle, unknown or all\n");
        exit(EXIT_FAILURE);
      }
      cli->filter_type_set = true;
      break;
    case OPT_USER:
      cli->filter_user = optarg;
      if (!interface_set_filter_user(&cli->process_filter, optarg)) {
        fprintf(stderr, "nvtop: --user requires a name without whitespace (maximum %zu characters)\n",
                sizeof(cli->process_filter.filter_user_name) - 1);
        exit(EXIT_FAILURE);
      }
      break;
    case 'U':
      cli->hide_users = optarg;
      if (!interface_set_hidden_users(&cli->process_filter, optarg)) {
        fprintf(stderr, "nvtop: --hide-user requires nonempty names separated by commas (maximum %zu characters)\n",
                sizeof(cli->process_filter.hide_user_names) - 1);
        exit(EXIT_FAILURE);
      }
      break;
    case ':':
    case '?':
      switch (optopt) {
      case 'd':
        fprintf(stderr, "nvtop: the delay option takes a positive value "
                        "representing tenths of seconds\n");
        break;
      case 't':
        fprintf(stderr, "nvtop: --type requires a comma separated list of graphics, compute, video, idle, unknown"
                        " or all\n");
        break;
      case OPT_USER:
        fprintf(stderr, "nvtop: --user requires a user name\n");
        break;
      case OPT_SLEEP_AFTER:
        fprintf(stderr, "nvtop: --sleep-after requires a number of seconds or never\n");
        break;
      case 'U':
        fprintf(stderr, "nvtop: --hide-user requires a comma separated list of user names\n");
        break;
      case 'R':
        fprintf(stderr, "nvtop: --replay requires a file, a named pipe or - for stdin\n");
        break;
      default: {
        // getopt went past the option: a long one is named there, a letter by optopt
        const char *argument = argv[optind - 1];
        bool is_long = strncmp(argument, "--", 2) == 0;
        bool missing = false, takes_none = false;
        if (is_long) {
          const char *equal = strchr(argument, '=');
          size_t name_length = equal ? (size_t)(equal - argument - 2) : strlen(argument + 2);
          for (const struct option *known = long_opts; known->name; ++known) {
            if (strlen(known->name) != name_length || strncmp(argument + 2, known->name, name_length) != 0)
              continue;
            takes_none = equal && known->has_arg == no_argument;
            missing = known->has_arg == required_argument;
          }
          if (takes_none)
            fprintf(stderr, "nvtop: option '%.*s' takes no argument\n", (int)(equal - argument), argument);
        } else if (optopt > 0 && optopt < 256) {
          const char *listed = strchr(opts, optopt);
          missing = listed && listed[1] == ':';
        }
        if (takes_none) {
          // Told above
        } else if (missing)
          fprintf(stderr, "nvtop: option '%s' requires an argument\n", argument);
        else if (is_long || optopt <= 0 || optopt >= 256)
          fprintf(stderr, "nvtop: unrecognized option '%s'\n", argument);
        else
          // Also a letter among others, such as the z of -pz
          fprintf(stderr, "nvtop: unrecognized option '-%c'\n", optopt);
      } break;
      }
      fprintf(stderr, "Try nvtop --help\n");
      exit(EXIT_FAILURE);
    }
  }
  if (cli->replay_path && (cli->show_snapshot || cli->loop_snapshot)) {
    fprintf(stderr, "nvtop: --replay shows the snapshots in the interface, it cannot be combined with -s or -l\n");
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
  // The [Device] sections of the configuration are those of this machine
  allDevicesOptions->foreign_devices = cli->replay_path != NULL;
  load_interface_options_from_config_file(allDevCount, allDevicesOptions);
  if (!process_is_field_displayed(process_field_count, allDevicesOptions->process_fields_displayed)) {
    allDevicesOptions->process_fields_displayed = process_default_displayed_field();
  } else {
    allDevicesOptions->process_fields_displayed =
        process_remove_field_to_display(process_field_count, allDevicesOptions->process_fields_displayed);
  }
  interface_normalize_process_sort(allDevicesOptions, allDevicesOptions->process_fields_displayed);
  interface_options_keep_configuration(allDevCount, allDevicesOptions);
  // The command line only changes the options of this run: saving keeps those
  // of the configuration, unless changed during the run. A new option set
  // here must be listed in RUN_ONLY_OPTIONS, see interface_options.c.
  if (cli->no_color)
    allDevicesOptions->use_color = false;
  if (cli->no_mouse)
    allDevicesOptions->mouse_support = false;
  if (cli->hide_plot)
    allDevicesOptions->hide_plots = true;
  if (cli->hide_headers)
    allDevicesOptions->hide_device_headers = true;
  if (cli->hide_processes)
    allDevicesOptions->hide_processes_list = true;
  if (cli->hide_function_bar)
    allDevicesOptions->hide_function_bar = true;
  if (cli->filter_type_set) {
    allDevicesOptions->show_graphical_processes = cli->process_filter.show_graphical_processes;
    allDevicesOptions->show_compute_processes = cli->process_filter.show_compute_processes;
    allDevicesOptions->show_video_processes = cli->process_filter.show_video_processes;
    allDevicesOptions->show_idle_processes = cli->process_filter.show_idle_processes;
    allDevicesOptions->show_unknown_processes = cli->process_filter.show_unknown_processes;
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
  // A name given to this machine is shown, for this run
  if (hostname_overridden())
    allDevicesOptions->show_hostname = true;
  if (cli->legacy_plot)
    allDevicesOptions->plot_style = nvtop_plot_style_line;
  if (cli->legacy_bars)
    allDevicesOptions->meter_style = nvtop_meter_style_legacy;
  if (cli->use_fahrenheit)
    allDevicesOptions->temperature_in_fahrenheit = true;
  if (cli->update_interval_set)
    allDevicesOptions->update_interval = cli->update_interval;
  if (cli->sleep_after_set) {
    allDevicesOptions->let_devices_sleep = cli->let_devices_sleep;
    if (cli->let_devices_sleep)
      allDevicesOptions->sleep_after = cli->sleep_after;
  }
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
    // A resize or a click right after ESC is not an Alt combination: keep it
    // for the next iteration and handle the ESC alone.
    if (next == KEY_RESIZE || next == KEY_MOUSE)
      ungetch(next);
    else if (next != ERR)
      return;
  }
  unsigned flags = interface_input_allow_signal;
  // A click can stand for a key, ESC included, which is then alone
  input_char = interface_decode_key(input_char, interface);
  if (interface_dispatch_key(input_char, interface, flags) == interface_input_quit)
    signal_exit = 1;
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
  gpuinfo_set_amdgpu_pcie_bw_enabled(cli.enable_amdgpu_pcie_bw);

  setenv("ESCDELAY", "10", 1);
  install_signal_handlers();

  if (cli.show_snapshot || cli.loop_snapshot)
    return run_snapshot_mode(&cli);
  if (cli.replay_path)
    return run_replay_mode(&cli);
  return run_interactive_mode(&cli);
}
