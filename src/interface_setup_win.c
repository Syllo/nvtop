/*
 *
 * Copyright (C) 2021 Maxime Schmitt <maxime.schmitt91@gmail.com>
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

#include "nvtop/interface_setup_win.h"
#include "nvtop/device_runtime_pm.h"
#include "nvtop/interface.h"
#include "nvtop/interface_internal_common.h"
#include "nvtop/interface_options.h"
#include "nvtop/interface_ring_buffer.h"
#include "nvtop/plot.h"
#include <ctype.h>
#include <stdarg.h>
#include <stdlib.h>
#include <string.h>

#include <ncurses.h>

static char *setup_window_category_names[setup_window_selection_count] = {"General", "Devices", "Chart", "Processes",
                                                                          "GPU Select"};

// All the windows used to display the setup
enum setup_window_type {
  setup_window_type_setup,
  setup_window_type_single,
  setup_window_type_split_left,
  setup_window_type_split_right,
  setup_window_type_count
};

// General Options

enum setup_general_options {
  setup_general_color,
  setup_general_update_interval,
  setup_general_group_headers_with_plots,
  setup_general_hide_device_headers,
  setup_general_hide_plots,
  setup_general_show_hostname,
  setup_general_mouse_support,
  setup_general_hide_function_bar,
  setup_general_let_devices_sleep,
  setup_general_sleep_after,
  setup_general_options_count
};

static const char *setup_general_option_description[setup_general_options_count] = {
    "Disable color (requires restart)",
    "Update interval (seconds)",
    "Group device headers with their plots",
    "Hide device headers",
    "Hide plots",
    "Show the hostname",
    "Mouse support (Shift and drag to select text)",
    "Hide main function bar",
    "Let idle devices sleep",
    "Sleep after inactivity (seconds)"};

// Header Options

enum setup_header_options {
  setup_header_toggle_fahrenheit,
  setup_header_toggle_hotspot,
  setup_header_enc_dec_timer,
  setup_header_gpu_info_bar,
  setup_header_all_info_bar,
  setup_header_meter_style,
  setup_header_meter_effective_load,
  setup_header_meter_yellow,
  setup_header_meter_red,
  setup_header_options_count
};

static const char *setup_header_sriov_details_description =
    "SR-IOV virtual functions in the headers (less when too small)";

static const char *setup_header_system_memory_all_description =
    "Show system RAM instead of device memory (shared-memory devices)";

static const char *setup_header_option_descriptions[setup_header_options_count] = {
    "Temperature in fahrenheit",
    "GPU temperature: show the hotspot when available (otherwise edge)",
    "Keep displaying Encoder/Decoder rate (after reaching an idle state)",
    "Display dynamic GPU info (clock domains, NVLink errors)",
    "Display static GPU info and secondary clock domains",
    "Graphical utilization bars (falls back on low-color terminals)",
    "Utilization bars: effective load overlay",
    "Utilization bars: yellow from",
    "Utilization bars: red from"};

// Chart Options

enum setup_chart_options {
  setup_chart_reverse,
  setup_chart_graph_style,
  setup_chart_legend_values,
  // One color row per plot line position, shown even when unused by the
  // current layout so every line color can be configured.
  setup_chart_color_start,
  setup_chart_all_gpu = setup_chart_color_start + MAX_LINES_PER_PLOT,
  setup_chart_start_gpu_list,
};

static const char *setup_chart_reverse_description = "Reverse plot direction";
static const char *setup_chart_graph_style_description = "Finer plot lines (falls back without Unicode)";
static const char *setup_chart_legend_values_description = "Show the latest value in the legend";
static const char *setup_chart_all_gpu_description  = "Displayed all GPUs";
static const char *setup_chart_gpu_description      = "Displayed GPU";
static const char *setup_chart_system_memory_description = "Show system RAM instead of device memory";

static const char *setup_chart_gpu_value_descriptions[plot_information_count] = {
    "%s utilization rate",  "%s memory utilization rate",    "%s encoder rate",   "%s decoder rate",
    "%s temperature",       "Power draw rate (current/max)", "Fan speed",         "%s clock rate",
    "%s memory clock rate", "Effective load rate",           "PCIe RX load rate", "PCIe TX load rate",
    "HVX utilization rate", "HMX utilization rate"};

// Formats the description of a plot metric for the given compute unit label.
// Descriptions without a unit placeholder (power, fan, ...) are returned as-is.
static void format_metric_description(char *buf, size_t buflen, enum plot_information info, const char *unit) {
  snprintf(buf, buflen, setup_chart_gpu_value_descriptions[info], unit);
}

static const char *chart_color_names[] = {"Red", "Cyan", "Green", "Yellow", "Blue", "Magenta", "White"};
static const unsigned chart_color_names_count = ARRAY_SIZE(chart_color_names);

// Process List Options

enum setup_proc_list_options {
  setup_proc_list_hide_process_list,
  setup_proc_list_hide_nvtop_process,
  setup_proc_list_dynamic_memory_units,
  setup_proc_list_process_tree,
  setup_proc_list_process_types,
  setup_proc_list_hide_users,
  setup_proc_list_filter_user,
  setup_proc_list_sort_ascending,
  setup_proc_list_sort_by,
  setup_proc_list_display,
  setup_proc_list_options_count
};

static const char *setup_proc_list_option_description[setup_proc_list_options_count] = {
    "Don't display the process list",
    "Hide nvtop in the process list",
    "Dynamic memory units",
    "Process tree (Auto: only with SR-IOV virtual functions)",
    "Process types shown",
    "Hide users",
    "Show only user",
    "Sort Ascending",
    "Sort by",
    "Field Displayed"};

static const char *setup_proc_list_value_descriptions[process_field_count] = {
    "Process Id",    "User name",           "Device Id", "Workload type", "Device usage",      "Encoder usage",
    "Decoder usage", "Device memory usage", "CPU usage", "CPU time",      "Host memory usage", "Elapsed time",
    "Command"};

// The process types to show, in the list of the Process types shown option
static const char *setup_proc_list_type_descriptions[] = {
    "Graphical processes", "Compute processes", "Video processes (encode, decode)",
    "Idle processes (device open, no work)", "Processes of unknown type"};

static bool *setup_proc_list_type_toggle(nvtop_interface_option *options, unsigned type) {
  bool *toggles[] = {&options->show_graphical_processes, &options->show_compute_processes,
                     &options->show_video_processes, &options->show_idle_processes, &options->show_unknown_processes};
  return toggles[type];
}

// The options that open a list of values on the right
static bool proc_list_option_has_values(unsigned option) {
  return option == setup_proc_list_process_types || option == setup_proc_list_sort_by ||
         option == setup_proc_list_display;
}

static unsigned int sizeof_setup_windows[setup_window_type_count] = {[setup_window_type_setup] = 11,
                                                                     [setup_window_type_single] = 0,
                                                                     [setup_window_type_split_left] = 26,
                                                                     [setup_window_type_split_right] = 0};

// For toggle options
// Show * if on, - if partial and nothing if off
enum option_state {
  option_off,
  option_on,
  option_partially_active,
};

// The devices sharing their memory with the host can show the system RAM
// instead of the device memory derived from their processes. The Devices section
// always offers to set it for every device; the Chart section of each device
// sharing its memory offers it for that device.
static unsigned shared_memory_device_count(const struct nvtop_interface *interface) {
  unsigned count = 0;
  for (unsigned i = 0; i < interface->monitored_dev_count; ++i)
    count += interface->options.gpu_specific_opts[i].linkedGpu->static_info.memory_shared_with_host;
  return count;
}

// The rows after the options always shown, each only when it applies: the
// SR-IOV virtual functions when a monitored device has some, then the system
// RAM when a monitored device shares its memory with the host.
static bool setup_header_offers_sriov(const struct nvtop_interface *interface) {
  for (unsigned i = 0; i < interface->monitored_dev_count; ++i)
    if (interface->options.gpu_specific_opts[i].linkedGpu->sriov_function_count)
      return true;
  return false;
}

static unsigned setup_header_sriov_option(void) { return setup_header_options_count; }

static unsigned setup_header_system_memory_option(const struct nvtop_interface *interface) {
  return setup_header_options_count + setup_header_offers_sriov(interface);
}

static unsigned setup_header_last_option(const struct nvtop_interface *interface) {
  return setup_header_system_memory_option(interface) + (shared_memory_device_count(interface) > 0) - 1;
}

// Whether the Chart section of the gpu-th monitored device offers to show the
// system RAM, after its metrics.
static bool chart_gpu_offers_system_memory(const struct nvtop_interface *interface, unsigned gpu) {
  return gpu < interface->monitored_dev_count &&
         interface->options.gpu_specific_opts[gpu].linkedGpu->static_info.memory_shared_with_host;
}

// The state shown for all devices follows the monitored devices sharing their
// memory with the host, or all devices when none does.
static enum option_state shared_memory_all_state(const struct nvtop_interface *interface) {
  unsigned shared_count = shared_memory_device_count(interface), count = 0, enabled = 0;
  for (unsigned i = 0; i < interface->total_dev_count; ++i) {
    const nvtop_interface_gpu_opts *gpu_opts = &interface->options.gpu_specific_opts[i];
    bool shared = i < interface->monitored_dev_count && gpu_opts->linkedGpu->static_info.memory_shared_with_host;
    if (shared_count && !shared)
      continue;
    count++;
    enabled += gpu_opts->show_system_memory;
  }
  return enabled == 0 ? option_off : enabled == count ? option_on : option_partially_active;
}

static char option_state_char(enum option_state state) {
  switch (state) {
  case option_on:
    return '*';
  case option_partially_active:
    return '-';
  case option_off:
    return ' ';
  default:
    return ' ';
  }
}

void alloc_setup_window(struct window_position *position, struct setup_window *setup_win) {
  if (!setup_win->editing_text)
    setup_win->visible = false;
  setup_win->clean_space = newwin(position->sizeY, position->sizeX, position->posY, position->posX);

  sizeof_setup_windows[setup_window_type_single] = position->sizeX - sizeof_setup_windows[setup_window_type_setup] - 1;
  if (sizeof_setup_windows[setup_window_type_single] > position->sizeX)
    sizeof_setup_windows[setup_window_type_single] = 0;

  sizeof_setup_windows[setup_window_type_split_right] = position->sizeX -
                                                        sizeof_setup_windows[setup_window_type_setup] -
                                                        sizeof_setup_windows[setup_window_type_split_left] - 2;
  if (sizeof_setup_windows[setup_window_type_split_right] > position->sizeX)
    sizeof_setup_windows[setup_window_type_split_right] = 0;

  setup_win->setup =
      newwin(position->sizeY, sizeof_setup_windows[setup_window_type_setup], position->posY, position->posX);

  setup_win->single = newwin(position->sizeY, sizeof_setup_windows[setup_window_type_single], position->posY,
                             position->posX + sizeof_setup_windows[setup_window_type_setup] + 1);

  setup_win->split[0] = newwin(position->sizeY, sizeof_setup_windows[setup_window_type_split_left], position->posY,
                               position->posX + sizeof_setup_windows[setup_window_type_setup] + 1);

  setup_win->split[1] = newwin(position->sizeY, sizeof_setup_windows[setup_window_type_split_right], position->posY,
                               position->posX + sizeof_setup_windows[setup_window_type_setup] +
                                   sizeof_setup_windows[setup_window_type_split_left] + 2);

  // At most one clickable entry per row of the four windows
  setup_win->region_capacity = position->sizeY > 0 ? 4 * (unsigned)position->sizeY : 0;
  setup_win->regions =
      setup_win->region_capacity ? calloc(setup_win->region_capacity, sizeof(*setup_win->regions)) : NULL;
  if (!setup_win->regions)
    setup_win->region_capacity = 0;
  setup_win->region_count = 0;
}

void free_setup_window(struct setup_window *setup_win) {
  delwin(setup_win->clean_space);
  delwin(setup_win->setup);
  delwin(setup_win->single);
  delwin(setup_win->split[0]);
  delwin(setup_win->split[1]);
  free(setup_win->regions);
  setup_win->regions = NULL;
  setup_win->region_count = 0;
  setup_win->region_capacity = 0;
}

static struct setup_region *setup_next_region(struct setup_window *setup) {
  if (setup->region_count == setup->region_capacity)
    return NULL;
  return &setup->regions[setup->region_count++];
}

static void setup_record_section(struct setup_window *setup, unsigned row, unsigned section) {
  if (row >= (unsigned)getmaxy(setup->setup))
    return;
  struct setup_region *region = setup_next_region(setup);
  if (!region)
    return;
  *region = (struct setup_region){
      .window = setup->setup,
      .row = (short)row,
      .kind = setup_region_section,
      .section = section,
  };
}

static void setup_record_option(struct nvtop_interface *interface, WINDOW *window, unsigned row, unsigned option,
                                int field_start, int field_end) {
  struct setup_window *setup = &interface->setup_win;
  if (!window || row >= (unsigned)getmaxy(window))
    return;
  struct setup_region *region = setup_next_region(setup);
  if (!region)
    return;
  if (field_start >= field_end)
    field_start = field_end = 0;
  *region = (struct setup_region){
      .window = window,
      .row = (short)row,
      .field_start = (short)field_start,
      .field_end = (short)field_end,
      .kind = setup_region_option,
      .section = setup->selected_section,
      .option = option,
  };
}

static void setup_record_value(struct nvtop_interface *interface, WINDOW *window, unsigned row, unsigned value) {
  struct setup_window *setup = &interface->setup_win;
  if (!window || row >= (unsigned)getmaxy(window))
    return;
  struct setup_region *region = setup_next_region(setup);
  if (!region)
    return;
  *region = (struct setup_region){
      .window = window,
      .row = (short)row,
      .kind = setup_region_value,
      .section = setup->selected_section,
      .option = setup->options_selected[0],
      .value = value,
  };
}

// Moves to where an option is drawn, and records it there. Not on the title
// row above the options, which one scrolled out of view would get.
static bool setup_move_to_option(struct nvtop_interface *interface, WINDOW *window, int row, int col, unsigned option) {
  if (row < 1 || wmove(window, row, col) == ERR)
    return false;
  setup_record_option(interface, window, (unsigned)getcury(window), option, 0, 0);
  return true;
}

// Prints an option on its row, and records it there. The text is cut at the
// edge of the window: wrapped, it would show through the next rows.
__attribute__((format(printf, 5, 6))) static void setup_print_option(struct nvtop_interface *interface, WINDOW *window,
                                                                     int row, unsigned option, const char *format,
                                                                     ...) {
  if (!setup_move_to_option(interface, window, row, 0, option))
    return;
  char text[256];
  va_list args;
  va_start(args, format);
  vsnprintf(text, sizeof(text), format, args);
  va_end(args);
  waddnstr(window, text, getmaxx(window));
}

// Prints a value on its row, cut at the edge of the window like the options:
// wrapped, it would show on a row the value is not clicked on
__attribute__((format(printf, 3, 4))) static void setup_print_value(WINDOW *window, int row, const char *format, ...) {
  if (wmove(window, row, 0) == ERR)
    return;
  char text[256];
  va_list args;
  va_start(args, format);
  vsnprintf(text, sizeof(text), format, args);
  va_end(args);
  waddnstr(window, text, getmaxx(window));
}

static void setup_clear_regions(struct setup_window *setup) { setup->region_count = 0; }

void show_setup_window(struct nvtop_interface *interface) {
  setup_clear_regions(&interface->setup_win);
  interface->setup_win.editing_text = false;
  interface->setup_win.visible = true;
  touchwin(interface->setup_win.clean_space);
  wnoutrefresh(interface->setup_win.clean_space);
  interface->setup_win.selected_section = setup_general_selected;
  interface->setup_win.indentation_level = 0;
  interface->setup_win.options_selected[0] = 0;
  interface->setup_win.options_selected[1] = 0;
  interface->setup_win.options_scroll[0] = 0;
  interface->setup_win.options_scroll[1] = 0;
}

void hide_setup_window(struct nvtop_interface *interface) {
  interface->setup_win.editing_text = false;
  interface->setup_win.visible = false;
}

static void draw_setup_window_setup(struct nvtop_interface *interface) {
  werase(interface->setup_win.setup);
  mvwprintw(interface->setup_win.setup, 0, 0, "Setup");
  mvwchgat(interface->setup_win.setup, 0, 0, sizeof_setup_windows[setup_window_type_setup], A_STANDOUT, green_color,
           NULL);
  for (enum setup_window_section category = setup_general_selected; category < setup_window_selection_count;
       ++category) {
    mvwprintw(interface->setup_win.setup, category + 1, 0, "%s", setup_window_category_names[category]);
    if (interface->setup_win.selected_section == category) {
      if (interface->setup_win.indentation_level == 0) {
        set_attribute_between(interface->setup_win.setup, category + 1, 0,
                              sizeof_setup_windows[setup_window_type_setup], A_STANDOUT, cyan_color);
      } else {
        mvwprintw(interface->setup_win.setup, category + 1, sizeof_setup_windows[setup_window_type_setup] - 1, ">");
        set_attribute_between(interface->setup_win.setup, category + 1, 0,
                              sizeof_setup_windows[setup_window_type_setup], A_BOLD, cyan_color);
      }
    }
    setup_record_section(&interface->setup_win, category + 1, category);
  }
  wnoutrefresh(interface->setup_win.setup);
}

// The options of a section (level 0), and the values of the option selected
// (level 1), scroll in a window too short for them all: the one selected, as
// options_selected, stays shown. Their window can have grown since: the list
// then scrolls back as far as the rows below its last entry allow.
static void setup_scroll_list(struct setup_window *setup, unsigned level, WINDOW *window, unsigned title_rows,
                              unsigned count) {
  unsigned *scroll = &setup->options_scroll[level];
  int shown = window ? getmaxy(window) - (int)title_rows : 0;
  if (shown <= 0 || count <= (unsigned)shown) {
    *scroll = 0;
    return;
  }
  unsigned selected = setup->options_selected[level] < count ? setup->options_selected[level] : count - 1;
  if (*scroll > count - (unsigned)shown)
    *scroll = count - (unsigned)shown;
  if (selected < *scroll)
    *scroll = selected;
  else if (selected >= *scroll + (unsigned)shown)
    *scroll = selected - (unsigned)shown + 1;
}

// The row of an entry of a list, below the titles of its window; above them
// when scrolled out of view, past the window when below it
static int setup_list_row(const struct setup_window *setup, unsigned level, unsigned title_rows, unsigned index) {
  return (int)title_rows + (int)index - (int)setup->options_scroll[level];
}

// The row of an option, below the title of its section
static int setup_option_row(const struct nvtop_interface *interface, unsigned option) {
  return setup_list_row(&interface->setup_win, 0, 1, option);
}

// Whether a row is shown in a window, below its titles
static bool setup_row_shown(WINDOW *window, unsigned title_rows, int row) {
  return row >= (int)title_rows && row < getmaxy(window);
}

// The row of a value of the option selected, below the titles of its window
static int setup_value_row(const struct nvtop_interface *interface, unsigned title_rows, unsigned value) {
  return setup_list_row(&interface->setup_win, 1, title_rows, value);
}

// Writes the arrow of an option, "─>", in the attributes set, then its text,
// from the cursor. Both are cut at the edge of the window, measured before
// any is written: once at the last column, the cursor would wrap to the row
// below. Returns the columns left after them.
static int setup_draw_arrow(WINDOW *window, const char *text) {
  int available = getmaxx(window) - getcurx(window);
  if (available > 0)
    waddch(window, ACS_HLINE);
  if (available > 1)
    waddch(window, '>');
  wstandend(window);
  available -= 2;
  if (available <= 0)
    return 0;
  int length = (int)strlen(text);
  waddnstr(window, text, available);
  return length < available ? available - length : 0;
}

// An option opening a list of values on the right: "─> Sort by"
static void draw_setup_values_option(WINDOW *window, struct nvtop_interface *interface, unsigned option,
                                     const char *label) {
  if (!setup_move_to_option(interface, window, setup_option_row(interface, option), 1, option))
    return;
  if (interface->setup_win.options_selected[0] == option) {
    if (interface->setup_win.indentation_level == 1)
      wattr_set(window, A_STANDOUT, cyan_color, NULL);
    if (interface->setup_win.indentation_level == 2)
      wattr_set(window, A_BOLD, cyan_color, NULL);
  }
  char text[256];
  snprintf(text, sizeof(text), " %s", label);
  setup_draw_arrow(window, text);
}

static void draw_setup_general_checkbox(struct nvtop_interface *interface, enum setup_general_options option,
                                        bool checked) {
  int row = setup_option_row(interface, option);
  if (!setup_row_shown(interface->setup_win.single, 1, row))
    return;
  setup_print_option(interface, interface->setup_win.single, row, option, "[%c] %s",
                     option_state_char(checked ? option_on : option_off), setup_general_option_description[option]);
  if (interface->setup_win.indentation_level == 1 && interface->setup_win.options_selected[0] == option)
    mvwchgat(interface->setup_win.single, row, 0, 3, A_STANDOUT, cyan_color, NULL);
}

// The values + and - step through for the seconds before an idle device sleeps
static const unsigned setup_sleep_after_steps[] = {10, 30, 60, 120, 300};

// The next value of the steps above seconds (up) or below it, seconds itself
// past the last one: a value typed between two steps goes to one of them
static unsigned setup_sleep_after_step(unsigned seconds, bool up) {
  for (size_t i = 0; i < ARRAY_SIZE(setup_sleep_after_steps); ++i) {
    unsigned step = setup_sleep_after_steps[up ? i : ARRAY_SIZE(setup_sleep_after_steps) - 1 - i];
    if (up ? step > seconds : step < seconds)
      return step;
  }
  return seconds;
}

static bool setup_editing_sleep_after(const struct setup_window *setup) {
  return setup->editing_text && setup->selected_section == setup_general_selected;
}

// "[  30] Sleep after inactivity (seconds)", the value typed in while edited,
// and a dimmed "[ off]" while idle devices are not let to sleep
static void draw_setup_sleep_after(struct nvtop_interface *interface) {
  struct setup_window *setup = &interface->setup_win;
  WINDOW *window = setup->single;
  int row = setup_option_row(interface, setup_general_sleep_after);
  if (!setup_row_shown(window, 1, row) || !setup_move_to_option(interface, window, row, 0, setup_general_sleep_after))
    return;
  int value_width = 6;
  if (setup_editing_sleep_after(setup)) {
    // Up to four digits and the cursor
    waddch(window, '[');
    interface_draw_text_entry(window, setup->text_edit, &setup->text_position, 5);
    waddch(window, ']');
    value_width = 7;
  } else if (interface->options.let_devices_sleep) {
    wprintw(window, "[%4u]", interface->options.sleep_after);
  } else {
    wattr_set(window, A_DIM, 0, NULL);
    waddstr(window, "[ off]");
    wstandend(window);
  }
  int available = getmaxx(window) - getcurx(window);
  if (available > 1) {
    waddch(window, ' ');
    waddnstr(window, setup_general_option_description[setup_general_sleep_after], available - 1);
  }
  if (setup->indentation_level == 1 && setup->options_selected[0] == setup_general_sleep_after &&
      !setup_editing_sleep_after(setup))
    mvwchgat(window, row, 0, value_width, interface->options.let_devices_sleep ? A_STANDOUT : A_STANDOUT | A_DIM,
             cyan_color, NULL);
  int hint_row = setup_general_options_count + 2;
  if (setup_editing_sleep_after(setup) && getmaxy(window) > hint_row) {
    if (setup->text_invalid)
      wattr_set(window, A_NORMAL, red_color, NULL);
    char hint[64];
    snprintf(hint, sizeof(hint), "%s%u to %u seconds.", setup->text_invalid ? "Invalid value: use " : "From ",
             DEVICE_PM_MIN_HOLD_S, DEVICE_PM_MAX_HOLD_S);
    mvwaddnstr(window, hint_row, 0, hint, getmaxx(window) - 1);
    wstandend(window);
  }
}

static void draw_setup_window_general(struct nvtop_interface *interface) {
  if (interface->setup_win.indentation_level > 1)
    interface->setup_win.indentation_level = 1;
  if (interface->setup_win.indentation_level == 1 &&
      interface->setup_win.options_selected[0] >= setup_general_options_count)
    interface->setup_win.options_selected[0] = setup_general_options_count - 1;
  setup_scroll_list(&interface->setup_win, 0, interface->setup_win.single, 1, setup_general_options_count);
  // Scrolled, the options are not on the rows they were last drawn on
  werase(interface->setup_win.single);

  wattr_set(interface->setup_win.single, A_STANDOUT, green_color, NULL);
  mvwprintw(interface->setup_win.single, 0, 0, "General Options");
  wstandend(interface->setup_win.single);

  unsigned int cur_col, maxcols, tmp;
  (void)tmp;
  getmaxyx(interface->setup_win.single, tmp, maxcols);
  getyx(interface->setup_win.single, tmp, cur_col);
  mvwchgat(interface->setup_win.single, 0, cur_col, maxcols - cur_col, A_STANDOUT, green_color, NULL);

  draw_setup_general_checkbox(interface, setup_general_color, !interface->options.use_color);

  int interval_row = setup_option_row(interface, setup_general_update_interval);
  if (setup_row_shown(interface->setup_win.single, 1, interval_row)) {
    int update_deciseconds = (interface->options.update_interval / 100) % 10;
    int update_seconds = interface->options.update_interval / 1000;
    setup_print_option(interface, interface->setup_win.single, interval_row, setup_general_update_interval,
                       "[%2u.%u] %s", update_seconds, update_deciseconds,
                       setup_general_option_description[setup_general_update_interval]);
    // A replay refreshes no more often than its stream: told when that is the
    // interval used
    int stream_interval = interface->options.stream_update_interval;
    if (stream_interval > interface->options.update_interval) {
      // In seconds, with the decimals it needs, at least one: the stream's
      // interval is in milliseconds, not in the tenths of the setup window
      unsigned milliseconds = (unsigned)stream_interval % 1000, decimals = 3, fraction = milliseconds;
      while (decimals > 1 && fraction % 10 == 0) {
        fraction /= 10;
        decimals--;
      }
      wattr_set(interface->setup_win.single, A_NORMAL, yellow_color, NULL);
      wprintw(interface->setup_win.single, " (using %u.%0*u, the stream's)", (unsigned)stream_interval / 1000,
              (int)decimals, fraction);
      wstandend(interface->setup_win.single);
    }
    if (interface->setup_win.indentation_level == 1 &&
        interface->setup_win.options_selected[0] == setup_general_update_interval) {
      mvwchgat(interface->setup_win.single, interval_row, 0, 6, A_STANDOUT, cyan_color, NULL);
    }
  }
  draw_setup_general_checkbox(interface, setup_general_group_headers_with_plots,
                              interface->options.group_headers_with_plots);
  draw_setup_general_checkbox(interface, setup_general_hide_device_headers, interface->options.hide_device_headers);
  draw_setup_general_checkbox(interface, setup_general_hide_plots, interface->options.hide_plots);
  draw_setup_general_checkbox(interface, setup_general_show_hostname, interface->options.show_hostname);
  draw_setup_general_checkbox(interface, setup_general_mouse_support, interface->options.mouse_support);
  draw_setup_general_checkbox(interface, setup_general_hide_function_bar, interface->options.hide_function_bar);
  draw_setup_general_checkbox(interface, setup_general_let_devices_sleep, interface->options.let_devices_sleep);
  draw_setup_sleep_after(interface);

  wnoutrefresh(interface->setup_win.single);
}

// The rows of the meter levels have two fields: whether the level is used,
// then its percentage. The second field is selected one indentation level
// deeper, with the right arrow.
static bool setup_header_is_meter_level(unsigned option) {
  return option == setup_header_meter_yellow || option == setup_header_meter_red;
}

// The percentage field of a meter level row: "[ 75%]"
static const int setup_meter_level_field_start = 3;
static const int setup_meter_level_field_width = 6;

// Whether the percentage of a meter level row is selected. Up and down then
// move to the next row: its percentage if it is the other level row, else its
// first field.
static bool setup_header_level_field_selected(const struct nvtop_interface *interface) {
  return interface->setup_win.selected_section == setup_header_selected &&
         interface->setup_win.indentation_level == 2 &&
         setup_header_is_meter_level(interface->setup_win.options_selected[0]);
}

static void setup_header_select_from_level_field(struct nvtop_interface *interface, unsigned option) {
  interface->setup_win.options_selected[0] = option;
  if (!setup_header_is_meter_level(option))
    interface->setup_win.indentation_level = 1;
}

static void draw_setup_window_header(struct nvtop_interface *interface) {
  if (interface->setup_win.indentation_level > 1 &&
      (interface->setup_win.indentation_level > 2 ||
       !setup_header_is_meter_level(interface->setup_win.options_selected[0])))
    interface->setup_win.indentation_level = 1;
  bool has_shared_memory = shared_memory_device_count(interface) > 0;
  unsigned last_option = setup_header_last_option(interface);
  if (interface->setup_win.options_selected[0] > last_option)
    interface->setup_win.options_selected[0] = last_option;

  WINDOW *options_win = interface->setup_win.single;
  setup_scroll_list(&interface->setup_win, 0, options_win, 1, last_option + 1);
  // Scrolled, the options are not on the rows they were last drawn on
  werase(options_win);

  wattr_set(options_win, A_STANDOUT, green_color, NULL);
  mvwprintw(options_win, 0, 0, "Devices Display Options");
  wstandend(options_win);

  unsigned int cur_col, maxcols, tmp;
  (void)tmp;
  getmaxyx(options_win, tmp, maxcols);
  getyx(options_win, tmp, cur_col);
  mvwchgat(options_win, 0, cur_col, maxcols - cur_col, A_STANDOUT, green_color, NULL);

  enum option_state option_state;

  // Fahrenheit Option
  option_state = interface->options.temperature_in_fahrenheit;
  setup_print_option(interface, options_win, setup_option_row(interface, setup_header_toggle_fahrenheit),
                     setup_header_toggle_fahrenheit, "[%c] %s", option_state_char(option_state),
                     setup_header_option_descriptions[setup_header_toggle_fahrenheit]);
  if (interface->setup_win.indentation_level == 1 &&
      interface->setup_win.options_selected[0] == setup_header_toggle_fahrenheit) {
    mvwchgat(options_win, setup_option_row(interface, setup_header_toggle_fahrenheit), 0, 3, A_STANDOUT, cyan_color,
             NULL);
  }

  // Hotspot or edge GPU temperature
  option_state = interface->options.show_hotspot_temperature;
  setup_print_option(interface, options_win, setup_option_row(interface, setup_header_toggle_hotspot),
                     setup_header_toggle_hotspot, "[%c] %s", option_state_char(option_state),
                     setup_header_option_descriptions[setup_header_toggle_hotspot]);
  if (interface->setup_win.indentation_level == 1 &&
      interface->setup_win.options_selected[0] == setup_header_toggle_hotspot) {
    mvwchgat(options_win, setup_option_row(interface, setup_header_toggle_hotspot), 0, 3, A_STANDOUT, cyan_color, NULL);
  }

  // Encode/Decode hiding timer
  if (interface->options.encode_decode_hiding_timer > 0) {
    setup_print_option(interface, options_win, setup_option_row(interface, setup_header_enc_dec_timer),
                       setup_header_enc_dec_timer, "[%3.0fsec] %s", interface->options.encode_decode_hiding_timer,
                       setup_header_option_descriptions[setup_header_enc_dec_timer]);
  } else {
    setup_print_option(interface, options_win, setup_option_row(interface, setup_header_enc_dec_timer),
                       setup_header_enc_dec_timer, "[always] %s",
                       setup_header_option_descriptions[setup_header_enc_dec_timer]);
  }
  if (interface->setup_win.indentation_level == 1 &&
      interface->setup_win.options_selected[0] == setup_header_enc_dec_timer) {
    mvwchgat(options_win, setup_option_row(interface, setup_header_enc_dec_timer), 0, 8, A_STANDOUT, cyan_color, NULL);
  }

  // Extra GPU info bar (dynamic parameters)
  option_state = interface->options.has_gpu_info_bar;
  setup_print_option(interface, options_win, setup_option_row(interface, setup_header_gpu_info_bar),
                     setup_header_gpu_info_bar, "[%c] %s", option_state_char(option_state),
                     setup_header_option_descriptions[setup_header_gpu_info_bar]);
  if (interface->setup_win.indentation_level == 1 &&
      interface->setup_win.options_selected[0] == setup_header_gpu_info_bar) {
    mvwchgat(options_win, setup_option_row(interface, setup_header_gpu_info_bar), 0, 3, A_STANDOUT, cyan_color, NULL);
  }

  // Static specs and secondary clock domains
  option_state = interface->options.has_all_info_bar;
  setup_print_option(interface, options_win, setup_option_row(interface, setup_header_all_info_bar),
                     setup_header_all_info_bar, "[%c] %s", option_state_char(option_state),
                     setup_header_option_descriptions[setup_header_all_info_bar]);
  if (interface->setup_win.indentation_level == 1 &&
      interface->setup_win.options_selected[0] == setup_header_all_info_bar) {
    mvwchgat(options_win, setup_option_row(interface, setup_header_all_info_bar), 0, 3, A_STANDOUT, cyan_color, NULL);
  }

  // Graphical utilization bars
  if (interface->options.meter_style == nvtop_meter_style_graphical)
    option_state = interface_supports_graphical_meters(interface) ? option_on : option_partially_active;
  else
    option_state = option_off;
  setup_print_option(interface, options_win, setup_option_row(interface, setup_header_meter_style),
                     setup_header_meter_style, "[%c] %s", option_state_char(option_state),
                     setup_header_option_descriptions[setup_header_meter_style]);
  if (interface->setup_win.indentation_level == 1 &&
      interface->setup_win.options_selected[0] == setup_header_meter_style) {
    mvwchgat(options_win, setup_option_row(interface, setup_header_meter_style), 0, 3, A_STANDOUT, cyan_color, NULL);
  }

  // Effective load overlay
  option_state = interface->options.meter_effective_load;
  setup_print_option(interface, options_win, setup_option_row(interface, setup_header_meter_effective_load),
                     setup_header_meter_effective_load, "[%c] %s", option_state_char(option_state),
                     setup_header_option_descriptions[setup_header_meter_effective_load]);
  if (interface->setup_win.indentation_level == 1 &&
      interface->setup_win.options_selected[0] == setup_header_meter_effective_load) {
    mvwchgat(options_win, setup_option_row(interface, setup_header_meter_effective_load), 0, 3, A_STANDOUT, cyan_color,
             NULL);
  }

  // Meter levels, used by the graphical bars only
  bool graphical_meters = interface_supports_graphical_meters(interface);
  for (unsigned option = setup_header_meter_yellow; option <= setup_header_meter_red; ++option) {
    bool enabled = option == setup_header_meter_yellow ? interface->options.meter_levels.yellow
                                                       : interface->options.meter_levels.red;
    unsigned from = option == setup_header_meter_yellow ? interface->options.meter_levels.yellow_from
                                                        : interface->options.meter_levels.red_from;
    option_state = enabled ? (graphical_meters ? option_on : option_partially_active) : option_off;
    // The percentage is a field of its own
    if (setup_row_shown(options_win, 1, setup_option_row(interface, option)) &&
        wmove(options_win, setup_option_row(interface, option), 0) == OK) {
      setup_record_option(interface, options_win, (unsigned)getcury(options_win), option, setup_meter_level_field_start,
                          setup_meter_level_field_start + setup_meter_level_field_width);
      wprintw(options_win, "[%c][%3u%%] %s", option_state_char(option_state), from,
              setup_header_option_descriptions[option]);
    }
    if (interface->setup_win.options_selected[0] == option) {
      if (interface->setup_win.indentation_level == 1)
        mvwchgat(options_win, setup_option_row(interface, option), 0, 3, A_STANDOUT, cyan_color, NULL);
      if (interface->setup_win.indentation_level == 2)
        mvwchgat(options_win, setup_option_row(interface, option), setup_meter_level_field_start,
                 setup_meter_level_field_width, A_STANDOUT, cyan_color, NULL);
    }
  }

  // SR-IOV virtual functions in the headers, when a monitored device has some
  if (setup_header_offers_sriov(interface)) {
    static const char *sriov_details_names[nvtop_sriov_details_count] = {"full", "compact", "off"};
    unsigned option = setup_header_sriov_option();
    setup_print_option(interface, options_win, setup_option_row(interface, option), option, "[%-7s] %s",
                       sriov_details_names[interface->options.sriov_details], setup_header_sriov_details_description);
    if (interface->setup_win.indentation_level == 1 && interface->setup_win.options_selected[0] == option)
      mvwchgat(options_win, setup_option_row(interface, option), 0, 9, A_STANDOUT, cyan_color, NULL);
  }

  // System RAM instead of the device memory, for every device sharing it. The
  // row is only meaningful, and only shown, when a monitored device shares
  // its memory with the host.
  if (has_shared_memory) {
    unsigned option = setup_header_system_memory_option(interface);
    setup_print_option(interface, options_win, setup_option_row(interface, option), option, "[%c] %s",
                       option_state_char(shared_memory_all_state(interface)),
                       setup_header_system_memory_all_description);
    if (interface->setup_win.indentation_level == 1 && interface->setup_win.options_selected[0] == option)
      mvwchgat(options_win, setup_option_row(interface, option), 0, 3, A_STANDOUT, cyan_color, NULL);
  }
  wnoutrefresh(options_win);
}

static void draw_setup_window_chart(unsigned devices_count, struct list_head *devices,
                                    struct nvtop_interface *interface) {
  WINDOW *option_list_win;

  // Clamp selected row
  if (interface->setup_win.options_selected[0] > setup_chart_start_gpu_list + devices_count - 1)
    interface->setup_win.options_selected[0] = setup_chart_start_gpu_list + devices_count - 1;

  if (interface->setup_win.options_selected[0] < setup_chart_all_gpu) {
    if (interface->setup_win.indentation_level > 1)
      interface->setup_win.indentation_level = 1;
    option_list_win = interface->setup_win.single;
  } else {
    // A device sharing its memory with the host lists one more option after its metrics.
    unsigned last_value = plot_information_count - 1;
    if (interface->setup_win.options_selected[0] > setup_chart_all_gpu &&
        chart_gpu_offers_system_memory(interface,
                                       interface->setup_win.options_selected[0] - setup_chart_start_gpu_list))
      last_value = plot_information_count;
    if (interface->setup_win.options_selected[1] > last_value)
      interface->setup_win.options_selected[1] = last_value;
    option_list_win = interface->setup_win.split[0];
  }
  setup_scroll_list(&interface->setup_win, 0, option_list_win, 1, setup_chart_start_gpu_list + devices_count);

  werase(interface->setup_win.single);
  wnoutrefresh(interface->setup_win.single);
  werase(interface->setup_win.split[0]);
  wnoutrefresh(interface->setup_win.split[0]);
  werase(interface->setup_win.split[1]);
  wnoutrefresh(interface->setup_win.split[1]);

  wattr_set(option_list_win, A_STANDOUT, green_color, NULL);
  mvwprintw(option_list_win, 0, 0, "Chart Options");
  wstandend(option_list_win);

  unsigned int cur_col, maxcols, tmp;
  (void)tmp;
  getmaxyx(option_list_win, tmp, maxcols);
  getyx(option_list_win, tmp, cur_col);
  mvwchgat(option_list_win, 0, cur_col, maxcols - cur_col, A_STANDOUT, green_color, NULL);

  enum option_state option_state;

  // Reverse plot
  option_state = interface->options.plot_left_to_right;
  setup_print_option(interface, option_list_win, setup_option_row(interface, setup_chart_reverse), setup_chart_reverse,
                     "[%c] %s", option_state_char(option_state), setup_chart_reverse_description);
  if (interface->setup_win.indentation_level == 1 &&
      interface->setup_win.options_selected[0] == setup_chart_reverse) {
    mvwchgat(option_list_win, setup_option_row(interface, setup_chart_reverse), 0, 3, A_STANDOUT, cyan_color, NULL);
  }

  // Finer plot lines (braille plot style)
  if (interface->options.plot_style == nvtop_plot_style_braille)
    option_state = nvtop_plot_supports_braille() ? option_on : option_partially_active;
  else
    option_state = option_off;
  setup_print_option(interface, option_list_win, setup_option_row(interface, setup_chart_graph_style),
                     setup_chart_graph_style, "[%c] %s", option_state_char(option_state),
                     setup_chart_graph_style_description);
  if (interface->setup_win.indentation_level == 1 &&
      interface->setup_win.options_selected[0] == setup_chart_graph_style) {
    mvwchgat(option_list_win, setup_option_row(interface, setup_chart_graph_style), 0, 3, A_STANDOUT, cyan_color, NULL);
  }

  // Latest value in the legend
  option_state = interface->options.plot_legend_values;
  setup_print_option(interface, option_list_win, setup_option_row(interface, setup_chart_legend_values),
                     setup_chart_legend_values, "[%c] %s", option_state_char(option_state),
                     setup_chart_legend_values_description);
  if (interface->setup_win.indentation_level == 1 &&
      interface->setup_win.options_selected[0] == setup_chart_legend_values) {
    mvwchgat(option_list_win, setup_option_row(interface, setup_chart_legend_values), 0, 3, A_STANDOUT, cyan_color,
             NULL);
  }

  // Colors apply to line positions within each plot. Different GPUs and
  // merged plots can associate the same color slot with different metrics.
  for (unsigned s = 0; s < MAX_LINES_PER_PLOT; ++s) {
    unsigned row = setup_chart_color_start + s;
    char color_row_buf[256];
    snprintf(color_row_buf, sizeof(color_row_buf), "[%s] Plot line %u",
             chart_color_names[interface->options.gpu_plot_color_idx[s]],
             s + 1);
    setup_print_option(interface, option_list_win, setup_option_row(interface, row), row, "%.*s", maxcols,
                       color_row_buf);

    if (interface->setup_win.indentation_level == 1 &&
        interface->setup_win.options_selected[0] == row) {
      mvwchgat(option_list_win, setup_option_row(interface, row), 0,
               (int)strlen(chart_color_names[interface->options.gpu_plot_color_idx[s]]) + 2, A_STANDOUT, cyan_color,
               NULL);
    }
  }

  // Set for all GPUs at once
  draw_setup_values_option(option_list_win, interface, setup_chart_all_gpu, setup_chart_all_gpu_description);

  // GPUs as a list
  for (unsigned i = 0; i < devices_count; ++i) {
    char label[64];
    snprintf(label, sizeof(label), "%s %u", setup_chart_gpu_description, i);
    draw_setup_values_option(option_list_win, interface, setup_chart_start_gpu_list + i, label);
  }
  wnoutrefresh(option_list_win);

  // Window of list of metric to display in chart (4 maximum)
  if (interface->setup_win.options_selected[0] >= setup_chart_all_gpu) {
    struct gpu_info *first_device;
    const char *unit = "GPU";
    list_for_each_entry(first_device, devices, list) {
      unit = DEVICE_UNIT_NAME(first_device);
      break;
    }
    WINDOW *value_list_win = interface->setup_win.split[1];
    unsigned selected_gpu = interface->setup_win.options_selected[0] - setup_chart_start_gpu_list;
    bool system_memory = interface->setup_win.options_selected[0] != setup_chart_all_gpu &&
                         chart_gpu_offers_system_memory(interface, selected_gpu);
    // Below the title and the maximum of metrics
    const unsigned title_rows = 2;
    setup_scroll_list(&interface->setup_win, 1, value_list_win, title_rows,
                      plot_information_count + (system_memory ? 1 : 0));
    wattr_set(value_list_win, A_STANDOUT, green_color, NULL);
    mvwprintw(value_list_win, 0, 0, "Metric Displayed in Graph");
    getmaxyx(value_list_win, tmp, maxcols);
    if (interface->setup_win.options_selected[0] == setup_chart_all_gpu) {
      wprintw(value_list_win, " (All GPUs)");
    } else {
      struct gpu_info *device;
      unsigned index = 0;
      list_for_each_entry(device, devices, list) {
        if (index == selected_gpu)
          break;
        index++;
      }
      unit = DEVICE_UNIT_NAME(device);
      if (IS_VALID(gpuinfo_device_name_valid, device->static_info.valid)) {
        getyx(value_list_win, tmp, cur_col);
        wprintw(value_list_win, " (%.*s)", maxcols - cur_col - 3, device->static_info.device_name);
      } else
        wprintw(value_list_win, " (%s %u)", unit, selected_gpu);
    }
    wclrtoeol(value_list_win);
    getyx(value_list_win, tmp, cur_col);
    mvwchgat(value_list_win, 0, cur_col, maxcols - cur_col, A_STANDOUT, green_color, NULL);
    wattr_set(value_list_win, A_NORMAL, magenta_color, NULL);
    mvwprintw(value_list_win, 1, 0, "Max 4 metrics per GPU and in defaults");
    wstandend(value_list_win);

    for (enum plot_information i = plot_gpu_rate; i < plot_information_count; ++i) {
      int row = setup_value_row(interface, title_rows, i);
      if (!setup_row_shown(value_list_win, title_rows, row))
        continue;
      if (interface->setup_win.options_selected[0] == setup_chart_all_gpu) {
        plot_info_to_draw draw_union = 0, draw_intersection = 0xffff;
        for (unsigned j = 0; j < devices_count; ++j) {
          draw_union |= interface->options.gpu_specific_opts[j].to_draw;
          draw_intersection = draw_intersection & interface->options.gpu_specific_opts[j].to_draw;
        }
        if (plot_isset_draw_info(i, draw_intersection)) {
          option_state = option_on;
        } else {
          if (plot_isset_draw_info(i, draw_union))
            option_state = option_partially_active;
          else
            option_state = option_off;
        }
      } else {
        option_state = plot_isset_draw_info(i, interface->options.gpu_specific_opts[selected_gpu].to_draw);
      }
      char description[64];
      format_metric_description(description, sizeof(description), i, unit);
      setup_print_value(value_list_win, row, "[%c] %s", option_state_char(option_state), description);
      setup_record_value(interface, value_list_win, row, i);
      if (interface->setup_win.indentation_level == 2 && interface->setup_win.options_selected[1] == i) {
        mvwchgat(value_list_win, row, 0, 3, A_STANDOUT, cyan_color, NULL);
      }
    }
    int row = setup_value_row(interface, title_rows, plot_information_count);
    if (system_memory && setup_row_shown(value_list_win, title_rows, row)) {
      setup_print_value(value_list_win, row, "[%c] %s",
                        option_state_char(interface->options.gpu_specific_opts[selected_gpu].show_system_memory),
                        setup_chart_system_memory_description);
      setup_record_value(interface, value_list_win, row, plot_information_count);
      if (interface->setup_win.indentation_level == 2 &&
          interface->setup_win.options_selected[1] == plot_information_count)
        mvwchgat(value_list_win, row, 0, 3, A_STANDOUT, cyan_color, NULL);
    }
    wnoutrefresh(value_list_win);
  }
}

static bool proc_list_is_text_option(unsigned option) {
  return option == setup_proc_list_hide_users || option == setup_proc_list_filter_user;
}

static const char *proc_list_text_option_value(const struct nvtop_interface *interface, unsigned option) {
  return option == setup_proc_list_hide_users ? interface->options.hide_user_names
                                              : interface->options.filter_user_name;
}

static const char *proc_list_text_option_hint(unsigned option, bool invalid) {
  if (option == setup_proc_list_hide_users)
    return invalid ? "Invalid list: use nonempty names separated by commas."
                   : "Comma separated names (root,alice); leave empty to hide no users.";
  return invalid ? "Invalid name: use a single name without whitespace."
                 : "A single user name; leave empty to show all users.";
}

static void draw_text_option(WINDOW *window, struct nvtop_interface *interface, unsigned option) {
  struct setup_window *setup = &interface->setup_win;
  bool selected = setup->indentation_level == 1 && setup->options_selected[0] == option;
  bool editing = setup->editing_text && setup->text_option == option;
  int row = setup_option_row(interface, option);
  if (!setup_row_shown(window, 1, row))
    return;
  if (selected)
    wattr_set(window, A_STANDOUT, cyan_color, NULL);
  setup_move_to_option(interface, window, row, 1, option);
  char label[256];
  snprintf(label, sizeof(label), " %s: ", setup_proc_list_option_description[option]);
  // The value leaves the last column free
  int available = setup_draw_arrow(window, label) - 1;
  int first_col = getcurx(window);
  const char *value = editing ? setup->text_edit : proc_list_text_option_value(interface, option);
  size_t length = strlen(value);
  if (available > 0) {
    if (editing) {
      interface_draw_text_entry(window, value, &setup->text_position, available);
    } else {
      waddnstr(window, length ? value : (option == setup_proc_list_hide_users ? "(none)" : "(all)"), available);
      if (length > (size_t)available && available >= 3)
        mvwhline(window, row, first_col + available - 3, '.', 3);
    }
  }
  if (selected && getmaxy(window) > setup_proc_list_options_count + 2) {
    bool invalid = editing && setup->text_invalid;
    if (invalid)
      wattr_set(window, A_NORMAL, red_color, NULL);
    mvwaddnstr(window, setup_proc_list_options_count + 2, 0, proc_list_text_option_hint(option, invalid),
               getmaxx(window) - 1);
    wstandend(window);
  }
}

static void draw_proc_list_values_option(WINDOW *option_list_win, struct nvtop_interface *interface,
                                         enum setup_proc_list_options option) {
  draw_setup_values_option(option_list_win, interface, option, setup_proc_list_option_description[option]);
}

static void draw_setup_window_proc_list(struct nvtop_interface *interface) {
  WINDOW *option_list_win;
  if (interface->setup_win.options_selected[0] >= setup_proc_list_options_count)
    interface->setup_win.options_selected[0] = setup_proc_list_options_count - 1;
  if (!proc_list_option_has_values(interface->setup_win.options_selected[0])) {
    option_list_win = interface->setup_win.single;
    if (interface->setup_win.indentation_level > 1)
      interface->setup_win.indentation_level = 1;
  } else {
    option_list_win = interface->setup_win.split[0];
    if (interface->setup_win.options_selected[0] == setup_proc_list_sort_by) {
      unsigned fields_count = process_field_displayed_count(interface->options.process_fields_displayed);
      if (!fields_count) {
        if (interface->setup_win.indentation_level > 1)
          interface->setup_win.indentation_level = 1;
      } else {
        if (interface->setup_win.options_selected[1] >= fields_count)
          interface->setup_win.options_selected[1] = fields_count - 1;
      }
    }
    if (interface->setup_win.options_selected[0] == setup_proc_list_display) {
      if (interface->setup_win.options_selected[1] >= process_field_count)
        interface->setup_win.options_selected[1] = process_field_count - 1;
    }
    if (interface->setup_win.options_selected[0] == setup_proc_list_process_types) {
      if (interface->setup_win.options_selected[1] >= ARRAY_SIZE(setup_proc_list_type_descriptions))
        interface->setup_win.options_selected[1] = ARRAY_SIZE(setup_proc_list_type_descriptions) - 1;
    }
  }

  setup_scroll_list(&interface->setup_win, 0, option_list_win, 1, setup_proc_list_options_count);

  werase(interface->setup_win.single);
  wnoutrefresh(interface->setup_win.single);
  touchwin(interface->setup_win.split[0]);
  touchwin(interface->setup_win.split[1]);
  // The options are redrawn: a longer text of a previous draw must not show
  // past a shorter one
  werase(option_list_win);

  wattr_set(option_list_win, A_STANDOUT, green_color, NULL);
  mvwprintw(option_list_win, 0, 0, "Process List Options");
  wstandend(option_list_win);
  unsigned int cur_col, maxcols, tmp;
  (void)tmp;
  getmaxyx(option_list_win, tmp, maxcols);
  getyx(option_list_win, tmp, cur_col);
  mvwchgat(option_list_win, 0, cur_col, maxcols - cur_col, A_STANDOUT, green_color, NULL);

  // Sort Ascending
  enum option_state option_state = interface->options.hide_processes_list;
  setup_print_option(interface, option_list_win, setup_option_row(interface, setup_proc_list_hide_process_list),
                     setup_proc_list_hide_process_list, "[%c] %s", option_state_char(option_state),
                     setup_proc_list_option_description[setup_proc_list_hide_process_list]);
  if (interface->setup_win.indentation_level == 1 &&
      interface->setup_win.options_selected[0] == setup_proc_list_hide_process_list) {
    mvwchgat(option_list_win, setup_option_row(interface, setup_proc_list_hide_process_list), 0, 3, A_STANDOUT,
             cyan_color, NULL);
  }
  option_state = interface->options.filter_nvtop_pid;
  setup_print_option(interface, option_list_win, setup_option_row(interface, setup_proc_list_hide_nvtop_process),
                     setup_proc_list_hide_nvtop_process, "[%c] %s", option_state_char(option_state),
                     setup_proc_list_option_description[setup_proc_list_hide_nvtop_process]);
  if (interface->setup_win.indentation_level == 1 &&
      interface->setup_win.options_selected[0] == setup_proc_list_hide_nvtop_process) {
    mvwchgat(option_list_win, setup_option_row(interface, setup_proc_list_hide_nvtop_process), 0, 3, A_STANDOUT,
             cyan_color, NULL);
  }
  option_state = interface->options.dynamic_memory_units;
  setup_print_option(interface, option_list_win, setup_option_row(interface, setup_proc_list_dynamic_memory_units),
                     setup_proc_list_dynamic_memory_units, "[%c] %s", option_state_char(option_state),
                     setup_proc_list_option_description[setup_proc_list_dynamic_memory_units]);
  if (interface->setup_win.indentation_level == 1 &&
      interface->setup_win.options_selected[0] == setup_proc_list_dynamic_memory_units) {
    mvwchgat(option_list_win, setup_option_row(interface, setup_proc_list_dynamic_memory_units), 0, 3, A_STANDOUT,
             cyan_color, NULL);
  }
  static const char *process_tree_names[nvtop_process_tree_count] = {"Auto", "Always"};
  setup_print_option(interface, option_list_win, setup_option_row(interface, setup_proc_list_process_tree),
                     setup_proc_list_process_tree, "[%-6s] %s", process_tree_names[interface->options.process_tree],
                     setup_proc_list_option_description[setup_proc_list_process_tree]);
  if (interface->setup_win.indentation_level == 1 &&
      interface->setup_win.options_selected[0] == setup_proc_list_process_tree) {
    mvwchgat(option_list_win, setup_option_row(interface, setup_proc_list_process_tree), 0, 8, A_STANDOUT, cyan_color,
             NULL);
  }
  draw_proc_list_values_option(option_list_win, interface, setup_proc_list_process_types);
  draw_text_option(option_list_win, interface, setup_proc_list_hide_users);
  draw_text_option(option_list_win, interface, setup_proc_list_filter_user);
  option_state = !interface->options.sort_descending_order;
  setup_print_option(interface, option_list_win, setup_option_row(interface, setup_proc_list_sort_ascending),
                     setup_proc_list_sort_ascending, "[%c] %s", option_state_char(option_state),
                     setup_proc_list_option_description[setup_proc_list_sort_ascending]);
  if (interface->setup_win.indentation_level == 1 &&
      interface->setup_win.options_selected[0] == setup_proc_list_sort_ascending) {
    mvwchgat(option_list_win, setup_option_row(interface, setup_proc_list_sort_ascending), 0, 3, A_STANDOUT, cyan_color,
             NULL);
  }

  draw_proc_list_values_option(option_list_win, interface, setup_proc_list_sort_by);
  draw_proc_list_values_option(option_list_win, interface, setup_proc_list_display);
  wnoutrefresh(option_list_win);

  if (proc_list_option_has_values(interface->setup_win.options_selected[0])) {
    WINDOW *value_list_win = interface->setup_win.split[1];
    unsigned values_count = ARRAY_SIZE(setup_proc_list_type_descriptions);
    if (interface->setup_win.options_selected[0] == setup_proc_list_sort_by)
      values_count = process_field_displayed_count(interface->options.process_fields_displayed);
    if (interface->setup_win.options_selected[0] == setup_proc_list_display)
      values_count = process_field_count;
    setup_scroll_list(&interface->setup_win, 1, value_list_win, 1, values_count);
    // The lists have different lengths: none may show through another, nor
    // a list through itself scrolled
    werase(value_list_win);
    // Process types shown
    if (interface->setup_win.options_selected[0] == setup_proc_list_process_types) {
      wattr_set(value_list_win, A_STANDOUT, green_color, NULL);
      mvwprintw(value_list_win, 0, 0, "Process types shown:");
      wstandend(value_list_win);
      wclrtoeol(value_list_win);
      getmaxyx(value_list_win, tmp, maxcols);
      getyx(value_list_win, tmp, cur_col);
      mvwchgat(value_list_win, 0, cur_col, maxcols - cur_col, A_STANDOUT, green_color, NULL);
      for (unsigned type = 0; type < ARRAY_SIZE(setup_proc_list_type_descriptions); ++type) {
        int row = setup_value_row(interface, 1, type);
        if (!setup_row_shown(value_list_win, 1, row))
          continue;
        option_state = *setup_proc_list_type_toggle(&interface->options, type);
        setup_print_value(value_list_win, row, "[%c] %s", option_state_char(option_state),
                          setup_proc_list_type_descriptions[type]);
        setup_record_value(interface, value_list_win, row, type);
        if (interface->setup_win.indentation_level == 2 && interface->setup_win.options_selected[1] == type)
          mvwchgat(value_list_win, row, 0, 3, A_STANDOUT, cyan_color, NULL);
      }
    }
    // Sort by
    if (interface->setup_win.options_selected[0] == setup_proc_list_sort_by) {
      wattr_set(value_list_win, A_STANDOUT, green_color, NULL);
      mvwprintw(value_list_win, 0, 0, "Processes are sorted by:");
      wstandend(value_list_win);
      wclrtoeol(value_list_win);
      getmaxyx(value_list_win, tmp, maxcols);
      getyx(value_list_win, tmp, cur_col);
      mvwchgat(value_list_win, 0, cur_col, maxcols - cur_col, A_STANDOUT, green_color, NULL);
      unsigned index = 0;
      for (enum process_field field = process_pid; field < process_field_count; ++field) {
        if (process_is_field_displayed(field, interface->options.process_fields_displayed)) {
          int row = setup_value_row(interface, 1, index);
          if (!setup_row_shown(value_list_win, 1, row)) {
            index++;
            continue;
          }
          unsigned priority = interface_process_sort_priority(&interface->options, field);
          int marker_width = interface->options.process_sort_count > 9 ? 4 : 3;
          if (priority && interface->options.process_sort_count > 1)
            setup_print_value(value_list_win, row, "[%*u] %s", marker_width - 2, priority,
                              setup_proc_list_value_descriptions[field]);
          else
            setup_print_value(value_list_win, row, "[%*c] %s", marker_width - 2, priority ? '*' : ' ',
                              setup_proc_list_value_descriptions[field]);
          if (interface->setup_win.indentation_level == 2 && interface->setup_win.options_selected[1] == index)
            mvwchgat(value_list_win, row, 0, marker_width, A_STANDOUT, cyan_color, NULL);
          setup_record_value(interface, value_list_win, row, index);
          index++;
        }
      }
      if (!index) {
        // Nothing displayed
        wcolor_set(value_list_win, magenta_color, NULL);
        mvwprintw(value_list_win, 1, 0, "Nothing to sort: none of the process fields are displayed");
        wstandend(value_list_win);
      } else if (getmaxy(value_list_win) > (int)index + 2) {
        mvwaddnstr(value_list_win, index + 2, 0, "Enter: add/remove; numbers show priority.", getmaxx(value_list_win) - 1);
      }
    }
    // Process field displayed
    if (interface->setup_win.options_selected[0] == setup_proc_list_display) {
      wattr_set(value_list_win, A_STANDOUT, green_color, NULL);
      mvwprintw(value_list_win, 0, 0, "Process Field Displayed:");
      wstandend(value_list_win);
      wclrtoeol(value_list_win);
      getmaxyx(value_list_win, tmp, maxcols);
      getyx(value_list_win, tmp, cur_col);
      mvwchgat(value_list_win, 0, cur_col, maxcols - cur_col, A_STANDOUT, green_color, NULL);
      for (enum process_field field = process_pid; field < process_field_count; ++field) {
        int row = setup_value_row(interface, 1, field);
        if (!setup_row_shown(value_list_win, 1, row))
          continue;
        option_state = process_is_field_displayed(field, interface->options.process_fields_displayed);
        setup_print_value(value_list_win, row, "[%c] %s", option_state_char(option_state),
                          setup_proc_list_value_descriptions[field]);
        setup_record_value(interface, value_list_win, row, field);
        if (interface->setup_win.indentation_level == 2 && interface->setup_win.options_selected[1] == field)
          mvwchgat(value_list_win, row, 0, 3, A_STANDOUT, cyan_color, NULL);
      }
    }
    wnoutrefresh(value_list_win);
  }
}

static void draw_setup_window_gpu_select(struct nvtop_interface *interface) {
  if (interface->setup_win.indentation_level > 1)
    interface->setup_win.indentation_level = 1;
  if (interface->setup_win.indentation_level == 1 &&
      interface->setup_win.options_selected[0] >= interface->total_dev_count)
    interface->setup_win.options_selected[0] = interface->total_dev_count - 1;
  setup_scroll_list(&interface->setup_win, 0, interface->setup_win.single, 1, interface->total_dev_count);
  // Scrolled, the devices are not on the rows they were last drawn on
  werase(interface->setup_win.single);

  wattr_set(interface->setup_win.single, A_STANDOUT, green_color, NULL);
  mvwprintw(interface->setup_win.single, 0, 0, "Select Monitored GPUs");
  wstandend(interface->setup_win.single);
  unsigned int cur_col, maxcols, tmp;
  (void)tmp;
  getmaxyx(interface->setup_win.single, tmp, maxcols);
  getyx(interface->setup_win.single, tmp, cur_col);
  mvwchgat(interface->setup_win.single, 0, cur_col, maxcols - cur_col, A_STANDOUT, green_color, NULL);

  for (unsigned devId = 0; devId < interface->total_dev_count; ++devId) {
    int row_index = setup_option_row(interface, devId);
    if (!setup_row_shown(interface->setup_win.single, 1, row_index))
      continue;
    const struct gpu_info *gpu = interface->options.gpu_specific_opts[devId].linkedGpu;
    // Keep each row within the window (minus the last column, where ncurses
    // would wrap the cursor) so a long row does not spill onto the next one
    int row_width = (int)maxcols - 1;
    if (row_width <= 0)
      break;
    char row[256];
    snprintf(row, sizeof(row), "[%c] %s", option_state_char(!interface->options.gpu_specific_opts[devId].doNotMonitor),
             gpu->static_info.device_name);
    setup_move_to_option(interface, interface->setup_win.single, row_index, 0, devId);
    waddnstr(interface->setup_win.single, row, row_width);
    // The SR-IOV details with the PCI address, which tells identical cards apart
    int used = (int)strlen(row);
    if (gpu->sriov_function_count && used < row_width) {
      char sriov[64];
      snprintf(sriov, sizeof(sriov), " PF+%uVF %s", gpu->sriov_function_count - 1, gpu->pdev);
      wcolor_set(interface->setup_win.single, magenta_color, NULL);
      waddnstr(interface->setup_win.single, sriov, row_width - used);
      wstandend(interface->setup_win.single);
    }
    if (interface->setup_win.indentation_level == 1 && interface->setup_win.options_selected[0] == devId)
      mvwchgat(interface->setup_win.single, row_index, 0, 3, A_STANDOUT, cyan_color, NULL);
  }

  wnoutrefresh(interface->setup_win.single);
}

static const char *setup_window_shortcuts[] = {"Enter", "ESC", "Arrow keys", "+/-"};
// The key a click on the shortcut stands for, ERR for none: the arrows and +/-
// are two keys each
static const int setup_window_shortcut_keys[] = {'\n', 27, ERR, ERR};

static const char *setup_window_shortcut_description[] = {"Toggle", "Exit", "Navigate Menu",
                                                          "Increment/Decrement Values"};

// The field under the cursor in the Sort by list, which shows the displayed fields.
static bool selected_sort_by_field(const struct nvtop_interface *interface, enum process_field *selected) {
  const struct setup_window *setup = &interface->setup_win;
  if (setup->selected_section != setup_process_list_selected || setup->indentation_level != 2 ||
      setup->options_selected[0] != setup_proc_list_sort_by)
    return false;
  unsigned index = 0;
  for (enum process_field field = process_pid; field < process_field_count; ++field) {
    if (!process_is_field_displayed(field, interface->options.process_fields_displayed))
      continue;
    if (index++ == setup->options_selected[1]) {
      *selected = field;
      return true;
    }
  }
  return false;
}

void draw_setup_window_shortcuts(struct nvtop_interface *interface) {
  WINDOW *window = interface->shortcut_window;
  interface_clear_shortcut_regions(interface);
  wmove(window, 0, 0);
  if (interface->setup_win.editing_text) {
    if (interface->setup_win.text_invalid) {
      wattr_set(window, A_NORMAL, red_color, NULL);
      waddnstr(window,
               setup_editing_sleep_after(&interface->setup_win)                 ? "Invalid value. "
               : interface->setup_win.text_option == setup_proc_list_hide_users ? "Invalid list. "
                                                                                : "Invalid name. ",
               getmaxx(window) - 1);
      wstandend(window);
    }
    int available = getmaxx(window) - getcurx(window) - 1;
    if (available > 0) {
      int start = getcurx(window);
      waddnstr(window, "ESC/Enter: Apply  Ctrl+U: Clear", available);
      int end = getcurx(window);
      interface_add_shortcut_region(interface, start, start + 16 < end ? start + 16 : end, '\n');
      if (start + 18 < end)
        interface_add_shortcut_region(interface, start + 18, end, 21); // Ctrl+U
    }
    wclrtoeol(window);
    wnoutrefresh(window);
    return;
  }
  for (size_t i = 0; i < ARRAY_SIZE(setup_window_shortcuts); ++i) {
    int start = getcurx(window);
    wprintw(window, "%s: ", setup_window_shortcuts[i]);
    wattr_set(window, A_NORMAL, cyan_color, NULL);
    unsigned selected = interface->setup_win.options_selected[0];
    bool edit_text =
        i == 0 && interface->setup_win.indentation_level == 1 &&
        ((interface->setup_win.selected_section == setup_process_list_selected && proc_list_is_text_option(selected)) ||
         (interface->setup_win.selected_section == setup_general_selected && selected == setup_general_sleep_after &&
          interface->options.let_devices_sleep));
    enum process_field sort_field;
    bool sort_priority = i == 3 && selected_sort_by_field(interface, &sort_field);
    wprintw(window, "%s ",
            edit_text       ? "Edit"
            : sort_priority ? "Raise/Lower Priority"
                            : setup_window_shortcut_description[i]);
    wstandend(window);
    // Up to the description, without the space after it
    if (setup_window_shortcut_keys[i] != ERR)
      interface_add_shortcut_region(interface, start, getcurx(window) - 1, setup_window_shortcut_keys[i]);
  }
  wclrtoeol(window);
  draw_shortcut_bar_hostname(window, interface->options.show_hostname);
  wnoutrefresh(window);
}

void draw_setup_window(unsigned devices_count, struct list_head *devices, struct nvtop_interface *interface) {
  setup_clear_regions(&interface->setup_win);
  draw_setup_window_setup(interface);
  switch (interface->setup_win.selected_section) {
  case setup_general_selected:
    draw_setup_window_general(interface);
    break;
  case setup_header_selected:
    draw_setup_window_header(interface);
    break;
  case setup_chart_selected:
    draw_setup_window_chart(devices_count, devices, interface);
    break;
  case setup_process_list_selected:
    draw_setup_window_proc_list(interface);
    break;
  case setup_monitored_gpu_list_selected:
    draw_setup_window_gpu_select(interface);
    break;
  default:
    break;
  }
}

// The seconds typed in for the inactivity before an idle device sleeps
static void handle_sleep_after_input(int key, struct nvtop_interface *interface) {
  struct setup_window *setup = &interface->setup_win;
  switch (key) {
  case '\n':
  case KEY_ENTER:
  case 27: {
    char *end;
    unsigned long seconds = strtoul(setup->text_edit, &end, 10);
    setup->text_invalid = !isdigit((unsigned char)setup->text_edit[0]) || *end || seconds < DEVICE_PM_MIN_HOLD_S ||
                          seconds > DEVICE_PM_MAX_HOLD_S;
    if (setup->text_invalid)
      break;
    interface->options.sleep_after = (unsigned)seconds;
    setup->editing_text = false;
  } break;
  default:
    // Digits only, as many as the largest value has
    if (key >= ' ' && key < 127 && !isdigit(key))
      break;
    if (interface_edit_text(setup->text_edit, 5, &setup->text_position, key))
      setup->text_invalid = false;
    break;
  }
}

static void handle_text_option_input(int key, struct nvtop_interface *interface) {
  struct setup_window *setup = &interface->setup_win;
  if (setup_editing_sleep_after(setup)) {
    handle_sleep_after_input(key, interface);
    return;
  }
  switch (key) {
  case '\n':
  case KEY_ENTER:
  case 27:
    setup->text_invalid = setup->text_option == setup_proc_list_hide_users
                              ? !interface_set_hidden_users(&interface->options, setup->text_edit)
                              : !interface_set_filter_user(&interface->options, setup->text_edit);
    if (setup->text_invalid)
      break;
    if (setup->text_option == setup_proc_list_hide_users)
      interface_options_note_hidden_users_choice(&interface->options);
    else
      interface_options_note_filter_user_choice(&interface->options);
    setup->editing_text = false;
    break;
  default:
    // Stop at the capacity of the edited setting, as there is no other way to
    // tell the user why a longer name would be rejected.
    if (interface_edit_text(setup->text_edit,
                            setup->text_option == setup_proc_list_hide_users
                                ? sizeof(interface->options.hide_user_names)
                                : sizeof(interface->options.filter_user_name),
                            &setup->text_position, key))
      setup->text_invalid = false;
    break;
  }
}

// Shows another section, from its first option
static void setup_select_section(struct nvtop_interface *interface, enum setup_window_section section) {
  if (interface->setup_win.selected_section == section)
    return;
  interface->setup_win.selected_section = section;
  interface->setup_win.options_selected[0] = 0;
  interface->setup_win.options_selected[1] = 0;
  interface->setup_win.options_scroll[0] = 0;
  interface->setup_win.options_scroll[1] = 0;
  werase(interface->setup_win.single);
  werase(interface->setup_win.split[0]);
  werase(interface->setup_win.split[1]);
  wnoutrefresh(interface->setup_win.single);
}

void handle_setup_win_keypress(int keyId, struct nvtop_interface *interface) {
  if (interface->setup_win.visible) {
    if (interface->setup_win.editing_text) {
      handle_text_option_input(keyId, interface);
      return;
    }
    // In Sort by, + raises the priority of the key under the cursor and - lowers it.
    enum process_field sort_field;
    if ((keyId == '+' || keyId == '-') && selected_sort_by_field(interface, &sort_field)) {
      interface_move_process_sort(&interface->options, sort_field, keyId == '+');
      return;
    }
    switch (keyId) {

    case 'l':
    case KEY_RIGHT:
      if (interface->setup_win.indentation_level < 2)
        interface->setup_win.indentation_level++;
      break;

    case 'h':
    case KEY_LEFT:
      if (interface->setup_win.indentation_level > 0)
        interface->setup_win.indentation_level--;
      break;

    case 'k':
    case KEY_UP:
      if (interface->setup_win.indentation_level == 0) {
        if (interface->setup_win.selected_section != setup_general_selected) {
          setup_select_section(interface, interface->setup_win.selected_section - 1);
        }
      } else if (setup_header_level_field_selected(interface)) {
        if (interface->setup_win.options_selected[0] != 0)
          setup_header_select_from_level_field(interface, interface->setup_win.options_selected[0] - 1);
      } else {
        if (interface->setup_win.indentation_level == 1)
          interface->setup_win.options_selected[1] = 0;
        if (interface->setup_win.options_selected[interface->setup_win.indentation_level - 1] != 0)
          interface->setup_win.options_selected[interface->setup_win.indentation_level - 1]--;
      }
      break;

    case 'j':
    case KEY_DOWN:
      if (interface->setup_win.indentation_level == 0) {
        if (interface->setup_win.selected_section + 1 != setup_window_selection_count) {
          setup_select_section(interface, interface->setup_win.selected_section + 1);
        }
      } else if (setup_header_level_field_selected(interface)) {
        unsigned last_option = setup_header_last_option(interface);
        if (interface->setup_win.options_selected[0] < last_option)
          setup_header_select_from_level_field(interface, interface->setup_win.options_selected[0] + 1);
      } else {
        if (interface->setup_win.indentation_level == 1)
          interface->setup_win.options_selected[1] = 0;
        interface->setup_win.options_selected[interface->setup_win.indentation_level - 1]++;
      }
      break;

    case '+':
      // General Options
      if (interface->setup_win.selected_section == setup_general_selected) {
        if (interface->setup_win.options_selected[0] == setup_general_update_interval) {
          if (interface->options.update_interval <= 99800) {
            interface->options.update_interval += 100;
            interface->options.update_interval_edited = true;
          }
        }
        if (interface->setup_win.options_selected[0] == setup_general_sleep_after &&
            interface->options.let_devices_sleep)
          interface->options.sleep_after = setup_sleep_after_step(interface->options.sleep_after, true);
      }
      // Header options
      if (interface->setup_win.selected_section == setup_header_selected) {
        if (interface->setup_win.indentation_level == 1) {
          if (interface->setup_win.options_selected[0] == setup_header_enc_dec_timer) {
            interface->options.encode_decode_hiding_timer += 5.;
          }
        }
        if (interface->setup_win.indentation_level == 2) {
          unsigned option = interface->setup_win.options_selected[0];
          if (setup_header_is_meter_level(option)) {
            unsigned *from = option == setup_header_meter_yellow ? &interface->options.meter_levels.yellow_from
                                                                 : &interface->options.meter_levels.red_from;
            *from = *from <= 95 ? *from + 5 : 100;
          }
        }
      }
      break;
    case '-':
      // General Options
      if (interface->setup_win.selected_section == setup_general_selected) {
        if (interface->setup_win.options_selected[0] == setup_general_update_interval) {
          if (interface->options.update_interval >= 200) {
            interface->options.update_interval -= 100;
            interface->options.update_interval_edited = true;
          }
        }
        if (interface->setup_win.options_selected[0] == setup_general_sleep_after &&
            interface->options.let_devices_sleep)
          interface->options.sleep_after = setup_sleep_after_step(interface->options.sleep_after, false);
      }
      // Header options
      if (interface->setup_win.selected_section == setup_header_selected) {
        if (interface->setup_win.indentation_level == 1) {
          if (interface->setup_win.options_selected[0] == setup_header_enc_dec_timer) {
            interface->options.encode_decode_hiding_timer -= 5.;
            if (interface->options.encode_decode_hiding_timer < 0.) {
              interface->options.encode_decode_hiding_timer = 0.;
            }
          }
        }
        if (interface->setup_win.indentation_level == 2) {
          unsigned option = interface->setup_win.options_selected[0];
          if (setup_header_is_meter_level(option)) {
            unsigned *from = option == setup_header_meter_yellow ? &interface->options.meter_levels.yellow_from
                                                                 : &interface->options.meter_levels.red_from;
            *from = *from >= 5 ? *from - 5 : 0;
          }
        }
      }
      break;
    case '\n':
    case KEY_ENTER:
      if (interface->setup_win.indentation_level == 0) {
        handle_setup_win_keypress(KEY_RIGHT, interface);
        return;
      }
      // General Options
      if (interface->setup_win.selected_section == setup_general_selected) {
        if (interface->setup_win.options_selected[0] == setup_general_color) {
          interface->options.use_color = !interface->options.use_color;
        }
        if (interface->setup_win.options_selected[0] == setup_general_let_devices_sleep)
          interface->options.let_devices_sleep = !interface->options.let_devices_sleep;
        if (interface->setup_win.options_selected[0] == setup_general_sleep_after &&
            interface->options.let_devices_sleep) {
          struct setup_window *setup = &interface->setup_win;
          snprintf(setup->text_edit, sizeof(setup->text_edit), "%u", interface->options.sleep_after);
          setup->text_invalid = false;
          setup->text_position = (struct text_entry_position){.cursor = strlen(setup->text_edit)};
          setup->editing_text = true;
        }
        if (interface->setup_win.options_selected[0] == setup_general_group_headers_with_plots)
          interface->options.group_headers_with_plots = !interface->options.group_headers_with_plots;
        if (interface->setup_win.options_selected[0] == setup_general_hide_device_headers)
          interface->options.hide_device_headers = !interface->options.hide_device_headers;
        if (interface->setup_win.options_selected[0] == setup_general_show_hostname)
          interface_toggle_show_hostname(interface);
        if (interface->setup_win.options_selected[0] == setup_general_mouse_support)
          interface_toggle_mouse_support(interface);
        if (interface->setup_win.options_selected[0] == setup_general_hide_function_bar)
          interface->options.hide_function_bar = !interface->options.hide_function_bar;
        if (interface->setup_win.options_selected[0] == setup_general_hide_plots) {
          interface->options.hide_plots = !interface->options.hide_plots;
          // No samples are kept while the charts are hidden, so drop the old
          // ones rather than join them to new samples across the gap.
          if (interface->options.hide_plots)
            for (unsigned i = 0; i < interface->monitored_dev_count; ++i)
              interface_ring_buffer_empty(&interface->saved_data_ring, i);
        }
      }
      // Header Options
      if (interface->setup_win.selected_section == setup_header_selected) {
        if (interface->setup_win.indentation_level == 1) {
          if (interface->setup_win.options_selected[0] == setup_header_toggle_fahrenheit) {
            interface->options.temperature_in_fahrenheit = !interface->options.temperature_in_fahrenheit;
          }
          if (interface->setup_win.options_selected[0] == setup_header_toggle_hotspot) {
            interface->options.show_hotspot_temperature = !interface->options.show_hotspot_temperature;
          }
          if (interface->setup_win.options_selected[0] == setup_header_enc_dec_timer) {
            if (interface->options.encode_decode_hiding_timer > 0.) {
              interface->options.encode_decode_hiding_timer = 0.;
            } else {
              interface->options.encode_decode_hiding_timer = 30.;
            }
          }
          if (interface->setup_win.options_selected[0] == setup_header_gpu_info_bar) {
            interface->options.has_gpu_info_bar = !interface->options.has_gpu_info_bar;
          }
          if (interface->setup_win.options_selected[0] == setup_header_all_info_bar) {
            interface->options.has_all_info_bar = !interface->options.has_all_info_bar;
          }
          if (setup_header_offers_sriov(interface) &&
              interface->setup_win.options_selected[0] == setup_header_sriov_option())
            interface->options.sriov_details =
                (enum nvtop_sriov_details)((interface->options.sriov_details + 1) % nvtop_sriov_details_count);
          if (interface->setup_win.options_selected[0] == setup_header_meter_style) {
            interface->options.meter_style = interface->options.meter_style == nvtop_meter_style_graphical
                                                 ? nvtop_meter_style_legacy
                                                 : nvtop_meter_style_graphical;
          }
          if (interface->setup_win.options_selected[0] == setup_header_meter_effective_load)
            interface->options.meter_effective_load = !interface->options.meter_effective_load;
          if (shared_memory_device_count(interface) > 0 &&
              interface->setup_win.options_selected[0] == setup_header_system_memory_option(interface)) {
            // Set it for every monitored device sharing its memory with the
            // host, unless all of them already have it.
            bool enable = shared_memory_all_state(interface) != option_on;
            for (unsigned i = 0; i < interface->monitored_dev_count; ++i) {
              nvtop_interface_gpu_opts *gpu_opts = &interface->options.gpu_specific_opts[i];
              if (gpu_opts->linkedGpu->static_info.memory_shared_with_host)
                gpu_opts->show_system_memory = enable;
            }
          }
        }
        // Either field of a meter level row turns it on or off.
        if (interface->setup_win.indentation_level >= 1) {
          if (interface->setup_win.options_selected[0] == setup_header_meter_yellow)
            interface->options.meter_levels.yellow = !interface->options.meter_levels.yellow;
          if (interface->setup_win.options_selected[0] == setup_header_meter_red)
            interface->options.meter_levels.red = !interface->options.meter_levels.red;
        }
      }
      // Chart Options
      if (interface->setup_win.selected_section == setup_chart_selected) {
        if (interface->setup_win.indentation_level == 1) {
          if (interface->setup_win.options_selected[0] == setup_chart_reverse) {
            interface->options.plot_left_to_right = !interface->options.plot_left_to_right;
          }
          if (interface->setup_win.options_selected[0] == setup_chart_graph_style) {
            interface->options.plot_style = interface->options.plot_style == nvtop_plot_style_braille
                                                ? nvtop_plot_style_line
                                                : nvtop_plot_style_braille;
          }
          if (interface->setup_win.options_selected[0] == setup_chart_legend_values) {
            interface->options.plot_legend_values = !interface->options.plot_legend_values;
          }
          // Color rows
          unsigned sel = interface->setup_win.options_selected[0];
          if (sel >= setup_chart_color_start && sel < setup_chart_all_gpu) {
            unsigned slot = sel - setup_chart_color_start;
            interface->options.gpu_plot_color_idx[slot] =
                (interface->options.gpu_plot_color_idx[slot] + 1) % chart_color_names_count;
            apply_plot_colors(interface->options.gpu_plot_color_idx);
          }
          if (interface->setup_win.options_selected[0] >= setup_chart_all_gpu) {
            handle_setup_win_keypress(KEY_RIGHT, interface);
          }
        } else if (interface->setup_win.indentation_level == 2) {
          if (interface->setup_win.options_selected[0] == setup_chart_all_gpu) {
            plot_info_to_draw draw_intersection = 0xffff;
            for (unsigned j = 0; j < interface->monitored_dev_count; ++j) {
              draw_intersection = draw_intersection & interface->options.gpu_specific_opts[j].to_draw;
            }
            // Unmonitored GPUs get the change too
            interface_options_change_plot_of_all_devices(
                &interface->options, interface->total_dev_count, interface->setup_win.options_selected[1],
                !plot_isset_draw_info(interface->setup_win.options_selected[1], draw_intersection));
            for (unsigned i = 0; i < interface->monitored_dev_count; ++i)
              interface_ring_buffer_empty(&interface->saved_data_ring, i);
          }
          if (interface->setup_win.options_selected[0] > setup_chart_all_gpu &&
              interface->setup_win.options_selected[1] == plot_information_count) {
            // The option listed after the metrics of a device sharing its memory
            nvtop_interface_gpu_opts *gpu_opts =
                &interface->options.gpu_specific_opts[interface->setup_win.options_selected[0] -
                                                      setup_chart_start_gpu_list];
            gpu_opts->show_system_memory = !gpu_opts->show_system_memory;
          } else if (interface->setup_win.options_selected[0] > setup_chart_all_gpu) {
            unsigned selected_gpu = interface->setup_win.options_selected[0] - setup_chart_start_gpu_list;
            if (plot_isset_draw_info(interface->setup_win.options_selected[1],
                                     interface->options.gpu_specific_opts[selected_gpu].to_draw))
              interface->options.gpu_specific_opts[selected_gpu].to_draw = plot_remove_draw_info(
                  interface->setup_win.options_selected[1], interface->options.gpu_specific_opts[selected_gpu].to_draw);
            else
              interface->options.gpu_specific_opts[selected_gpu].to_draw = plot_add_draw_info(
                  interface->setup_win.options_selected[1], interface->options.gpu_specific_opts[selected_gpu].to_draw);
            interface_ring_buffer_empty(&interface->saved_data_ring, selected_gpu);
          }
        }
      }
      // Process List Options
      if (interface->setup_win.selected_section == setup_process_list_selected) {
        if (interface->setup_win.indentation_level == 1) {
          if (interface->setup_win.options_selected[0] == setup_proc_list_sort_ascending) {
            interface->options.sort_descending_order = !interface->options.sort_descending_order;
          } else if (interface->setup_win.options_selected[0] == setup_proc_list_hide_nvtop_process) {
            interface->options.filter_nvtop_pid = !interface->options.filter_nvtop_pid;
          } else if (interface->setup_win.options_selected[0] == setup_proc_list_hide_process_list) {
            interface->options.hide_processes_list = !interface->options.hide_processes_list;
          } else if (interface->setup_win.options_selected[0] == setup_proc_list_dynamic_memory_units) {
            interface->options.dynamic_memory_units = !interface->options.dynamic_memory_units;
          } else if (interface->setup_win.options_selected[0] == setup_proc_list_process_tree) {
            interface->options.process_tree =
                (enum nvtop_process_tree)((interface->options.process_tree + 1) % nvtop_process_tree_count);
          } else if (proc_list_is_text_option(interface->setup_win.options_selected[0])) {
            struct setup_window *setup = &interface->setup_win;
            setup->text_option = setup->options_selected[0];
            snprintf(setup->text_edit, sizeof(setup->text_edit), "%s",
                     proc_list_text_option_value(interface, setup->text_option));
            setup->text_invalid = false;
            setup->text_position = (struct text_entry_position){.cursor = strlen(setup->text_edit)};
            setup->editing_text = true;
          } else if (interface->setup_win.options_selected[0] == setup_proc_list_sort_by ||
                     interface->setup_win.options_selected[0] == setup_proc_list_process_types) {
            handle_setup_win_keypress(KEY_RIGHT, interface);
          }
        } else if (interface->setup_win.indentation_level == 2) {
          enum process_field field;
          if (selected_sort_by_field(interface, &field))
            interface_toggle_process_sort(&interface->options, field);
          if (interface->setup_win.options_selected[0] == setup_proc_list_process_types &&
              interface->setup_win.options_selected[1] < ARRAY_SIZE(setup_proc_list_type_descriptions)) {
            bool *shown = setup_proc_list_type_toggle(&interface->options, interface->setup_win.options_selected[1]);
            *shown = !*shown;
          }
          if (interface->setup_win.options_selected[0] == setup_proc_list_display) {
            if (process_is_field_displayed(interface->setup_win.options_selected[1],
                                           interface->options.process_fields_displayed)) {
              interface->options.process_fields_displayed = process_remove_field_to_display(
                  interface->setup_win.options_selected[1], interface->options.process_fields_displayed);
            } else {
              interface->options.process_fields_displayed = process_add_field_to_display(
                  interface->setup_win.options_selected[1], interface->options.process_fields_displayed);
            }
            interface_normalize_process_sort(&interface->options, interface->options.process_fields_displayed);
          }
        }
      }
      if (interface->setup_win.selected_section == setup_monitored_gpu_list_selected) {
        if (interface->setup_win.indentation_level == 1) {
          interface->options.gpu_specific_opts[interface->setup_win.options_selected[0]].doNotMonitor =
              !interface->options.gpu_specific_opts[interface->setup_win.options_selected[0]].doNotMonitor;
          interface->options.has_monitored_set_changed = true;
        }
      }
      break;
    case KEY_F(2):
    case 27:
      interface->setup_win.visible = false;
      // The next draw lays the windows out once, after the extra info rows
      // have been updated for any header option changed in the setup window.
      interface->relayout_pending = true;
      break;
    default:
      break;
    }
  }
}

// Mouse

struct mouse_target handle_setup_win_click(struct nvtop_interface *interface, int y, int x) {
  const struct mouse_target none = {mouse_target_none};
  struct setup_window *setup = &interface->setup_win;
  if (!setup->visible || setup->editing_text)
    return none;
  for (unsigned i = 0; i < setup->region_count; ++i) {
    const struct setup_region *region = &setup->regions[i];
    if (!wenclose(region->window, y, x) || y - getbegy(region->window) != region->row)
      continue;
    switch (region->kind) {
    case setup_region_section:
      setup_select_section(interface, region->section);
      setup->indentation_level = 0;
      return (struct mouse_target){.kind = mouse_target_setup_section, .section = region->section};
    case setup_region_option: {
      bool field = false;
      if (region->field_end > region->field_start) {
        int col = x - getbegx(region->window);
        field = col >= region->field_start && col < region->field_end;
      }
      if (setup->options_selected[0] != region->option)
        setup->options_selected[1] = 0;
      setup->options_selected[0] = region->option;
      setup->indentation_level = field ? 2 : 1;
      return (struct mouse_target){.kind = field ? mouse_target_setup_field : mouse_target_setup_option,
                                   .section = region->section,
                                   .row = region->option};
    }
    case setup_region_value:
      setup->options_selected[1] = region->value;
      setup->indentation_level = 2;
      return (struct mouse_target){
          .kind = mouse_target_setup_value, .section = region->section, .row = region->option, .value = region->value};
    }
  }
  return none;
}

// Whether the option selected is a value that + and - change: the update
// interval, the encoder and decoder hiding timer, the percentage of a meter
// level, or the priority of a key of several to sort by
static bool setup_value_selected(const struct nvtop_interface *interface) {
  const struct setup_window *setup = &interface->setup_win;
  unsigned option = setup->options_selected[0];
  if (setup->selected_section == setup_general_selected)
    return setup->indentation_level == 1 &&
           (option == setup_general_update_interval ||
            (option == setup_general_sleep_after && interface->options.let_devices_sleep));
  if (setup->selected_section == setup_header_selected)
    return (setup->indentation_level == 1 && option == setup_header_enc_dec_timer) ||
           (setup->indentation_level == 2 && setup_header_is_meter_level(option));
  // A key of several to sort by, whose priority + and - change
  enum process_field field;
  return selected_sort_by_field(interface, &field) && interface->options.process_sort_count > 1 &&
         interface_process_sort_priority(&interface->options, field);
}

int setup_win_wheel_key(const struct nvtop_interface *interface, bool up) {
  if (setup_value_selected(interface))
    return up ? '+' : '-';
  return ERR;
}
