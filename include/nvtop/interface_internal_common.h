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

#ifndef INTERFACE_INTERNAL_COMMON_H__
#define INTERFACE_INTERNAL_COMMON_H__

#include "nvtop/common.h"
#include "nvtop/extract_gpuinfo_common.h"
#include "nvtop/interface_options.h"
#include "nvtop/interface_ring_buffer.h"
#include "nvtop/plot.h"
#include "nvtop/time.h"

#include <ncurses.h>
#include <stdbool.h>

#define max(a, b) ((a) > (b) ? (a) : (b))
#define min(a, b) ((a) < (b) ? (a) : (b))
#define ARRAY_SIZE(x) (sizeof(x) / sizeof((x)[0]))

// The extra GPU info bar is a generic grid; a cell is just a field with a name
// and a value, with no assumption about what it represents (a clock domain, a
// cache size, a core count...). The capacity is independent of any source.
#define MAX_EXTRA_INFO_ITEMS 16

enum nvtop_option_window_state {
  nvtop_option_state_hidden,
  nvtop_option_state_kill,
  nvtop_option_state_sort_by,
  nvtop_option_state_filter,
};

enum interface_color {
  cyan_color = 1,
  yellow_color,
  magenta_color,
  green_color,
  red_color,
  blue_color,
  gpu_util_plot_color,
  gpu_mem_plot_color,
  gpu_plot_color_3,
  gpu_plot_color_4,
  bar_effective_green_color,
  bar_effective_yellow_color,
  bar_effective_red_color,
};

struct device_window {
  WINDOW *name_win; // Name of the GPU
  // These utilization windows also serve the backend-selected HVX/HMX bars.
  WINDOW *gpu_util_enc_dec;
  WINDOW *gpu_util_no_enc_or_dec;
  WINDOW *gpu_util_no_enc_and_dec;
  WINDOW *mem_util_enc_dec;
  WINDOW *mem_util_no_enc_or_dec;
  WINDOW *mem_util_no_enc_and_dec;
  WINDOW *encode_util;
  WINDOW *decode_util;
  WINDOW *encdec_util;
  WINDOW *fan_speed;
  WINDOW *power_info;
  WINDOW *ecc_info;
  WINDOW *gpu_clock_info;
  WINDOW *mem_clock_info;
  WINDOW *pcie_info;
  WINDOW *nvlink_info;
  WINDOW *nvlink_errors;
  // Generic grid of extra GPU information (clock domains and static specs); each
  // cell holds one "NAME value" field. Unused slots are NULL.
  WINDOW *extra_info[MAX_EXTRA_INFO_ITEMS];
  // The SR-IOV functions of the device, below the rest of the header: one
  // cell per function, sriov_cells_per_row per row. In the full mode, each
  // cell has a utilization and a memory meter, windows within the block.
  WINDOW *sriov_block;
  unsigned sriov_cells_per_row, sriov_cell_cols;
  unsigned sriov_cell_count;
  struct sriov_cell_meters {
    WINDOW *gpu, *mem;
  } *sriov_cell_meters;
  bool enc_was_visible;
  bool dec_was_visible;
  // Kind of memory shown by the memory graph (system RAM fallback or GPU
  // memory), and the number of consecutive samples of the other kind.
  bool memory_plot_system_memory;
  unsigned memory_plot_switch_samples;
  // State of the user's system memory option when the graph was last updated.
  bool memory_plot_system_option;
  nvtop_time last_decode_seen;
  nvtop_time last_encode_seen;
};

static const unsigned int option_window_size = 13;
// The rows of the sort or signal window as last drawn: one option per row,
// consecutive, the first one on first_row. An option is the row index of
// selected_row.
struct option_rows_drawn {
  int first_row;
  unsigned first_option;
  unsigned count;
  bool double_click; // A second click applies an option, as Enter does
};

struct option_window {
  enum nvtop_option_window_state state;
  enum nvtop_option_window_state previous_state;
  // What the shortcuts were last drawn for besides the state: they change with
  // the process list visibility and the applied filter.
  bool previous_list_shown;
  bool previous_filter_shown;
  unsigned int selected_row;
  unsigned int offset;
  WINDOW *option_win;
  bool last_key_was_number;
  unsigned int input_number;
  struct option_rows_drawn rows_drawn;
};

struct text_entry_position {
  size_t cursor;
  size_t offset;
};

// Shared ASCII text editing and a viewport that keeps the cursor visible.
bool interface_edit_text(char *text, size_t capacity, struct text_entry_position *position, int key);
void interface_draw_text_entry(WINDOW *window, const char *text, struct text_entry_position *position, int width);

struct process_header_region {
  short start, end; // Columns of the process window, end excluded
  enum process_field field;
};

struct process_window {
  unsigned offset;
  unsigned offset_column;
  WINDOW *process_win;
  WINDOW *process_with_option_win;
  unsigned selected_row;
  unsigned displayed_count; // Rows of the list as last drawn, the devices and VFs included
  pid_t selected_pid;
  char filter[64]; // Live filter query, empty string when no process is filtered out
  struct text_entry_position filter_position;
  struct option_window option_window;
  struct process_header_region header_regions[process_field_count]; // As last drawn
  unsigned header_region_count;
};

struct plot_window {
  size_t num_data;
  double *data;
  struct nvtop_braille_plot braille; // Braille renderer state, sized for plot_window
  WINDOW *win;
  WINDOW *plot_window;
  unsigned num_devices_to_plot;
  unsigned devices_ids[MAX_LINES_PER_PLOT];
};

enum setup_window_section {
  setup_general_selected,
  setup_header_selected,
  setup_chart_selected,
  setup_process_list_selected,
  setup_monitored_gpu_list_selected,
  setup_window_selection_count
};

enum setup_region_kind {
  setup_region_section, // A section of the left column
  setup_region_option,  // An option of the section shown
  setup_region_value,   // A value listed for the option selected
};

// Something clickable in the setup window as last drawn.
struct setup_region {
  WINDOW *window;
  short row;                    // Row in the window
  short field_start, field_end; // Percentage field of a meter level option, [start, end)
  enum setup_region_kind kind;
  unsigned section;
  unsigned option; // For an option, or the option whose values are listed
  unsigned value;  // For a value
};

struct setup_window {
  unsigned indentation_level;
  enum setup_window_section selected_section;
  bool visible;
  WINDOW *clean_space;
  WINDOW *setup;
  WINDOW *single;
  WINDOW *split[2];
  unsigned options_selected[2];
  // The first of the options, then of the values, shown below the titles of
  // their window, when they do not all fit
  unsigned options_scroll[2];
  // Text option (Hide users, Show only user) being edited in the process list section
  bool editing_text;
  bool text_invalid;
  unsigned text_option;
  char text_edit[256];
  struct text_entry_position text_position;
  struct setup_region *regions; // As last drawn
  unsigned region_count;
  unsigned region_capacity;
};

// A clickable span of the shortcut bar, in the columns of its window, and the
// key a click on it stands for
struct shortcut_region {
  short start, end; // end excluded
  int key;
};

#define MAX_SHORTCUT_REGIONS 16

struct shortcut_regions {
  unsigned count;
  struct shortcut_region regions[MAX_SHORTCUT_REGIONS];
};

// What a click can land on and select, for a second click on the same target
// soon after to be a double-click
enum mouse_target_kind {
  mouse_target_none,          // Nothing a double-click applies
  mouse_target_sort_row,      // A row of the sort window
  mouse_target_setup_section, // A section of the setup window
  mouse_target_setup_option,  // An option of the section shown
  mouse_target_setup_field,   // The second field of an option, such as the percentage of a meter level
  mouse_target_setup_value,   // A value listed for the option selected
};

// The fields that do not apply to the kind are 0
struct mouse_target {
  enum mouse_target_kind kind;
  unsigned section; // Of the setup window
  unsigned row;     // In the sort window, or the option of the setup section
  unsigned value;   // Of the setup option
};

static inline bool mouse_target_equal(struct mouse_target a, struct mouse_target b) {
  return a.kind == b.kind && a.section == b.section && a.row == b.row && a.value == b.value;
}

struct mouse_click {
  struct mouse_target target;
  nvtop_time when;
};

struct bar_click {
  nvtop_time when;
  short start, end; // Columns of the shortcut clicked, as drawn then
  bool active;      // A click on a shortcut armed the double-click guard
};

// The order in which getmouse returns events read together: newest first
// before ncurses 6.5.20250913, oldest first since.
enum mouse_event_order {
  mouse_event_order_unknown,
  mouse_event_order_newest_first,
  mouse_event_order_oldest_first,
};

#define MAX_PENDING_MOUSE_EVENTS 16

// Keep gpu information every 1 second for 10 minutes
struct nvtop_interface {
  nvtop_interface_option options;
  // The options the windows were last laid out with: setup edits the options
  // directly, and they reach the layout once it closes. Its per-device options
  // are a copy, applied_gpu_opts, for every device.
  nvtop_interface_option applied_options;
  nvtop_interface_gpu_opts *applied_gpu_opts;
  unsigned total_dev_count;
  unsigned monitored_dev_count;
  struct device_window *devices_win;
  struct process_window process;
  WINDOW *shortcut_window;
  // The main function bar is hidden: the layout gave its row to the windows
  // above, and the bar is drawn over that row only while setup, the filter
  // prompt or a process menu is open
  bool bar_row_given;
  // The process windows are a row shorter while the bar is drawn over them
  bool process_row_lent;
  // The bar was drawn in the last frame
  bool bar_drawn;
  bool help_visible;
  unsigned help_offset;
  unsigned help_max_offset;
  WINDOW *help_saved_screen;                // Restore the screen beneath help without changing its selection or options
  bool help_screen_stale;                   // Help closed without a saved screen, and the monitor was not drawn since
  struct shortcut_regions shortcut_regions; // Of the shortcut bar as last drawn
  struct mouse_click last_click;
  // The last click on a shortcut, for the second click of a double-click on it
  // to be ignored
  struct bar_click last_bar_click;
  // The mouse events read but not handled yet, oldest first
  MEVENT pending_mouse[MAX_PENDING_MOUSE_EVENTS];
  unsigned pending_mouse_count;
  unsigned num_plots;
  unsigned extra_info_rows;            // Rows the current layout reserves for the extra GPU info bar
  // The SR-IOV functions shown in the device headers by the current layout,
  // the most it could fit up to the chosen option, and the rows they take
  enum nvtop_sriov_details sriov_details_shown;
  unsigned sriov_rows;
  unsigned char extra_info_option_sig; // Options the current extra info layout was built for
  bool relayout_pending;               // Lay the windows out again on the next draw (set when setup closes)
  struct plot_window *plots;
  interface_ring_buffer saved_data_ring;
  struct setup_window setup_win;
  bool colors_initialized; // Colors were set up at startup (changing the option needs a restart)
};

// Whether the graphical meter style can actually be drawn. The meters only use
// the 8 ANSI colors, so they need the colors set up at startup, at least 8
// terminal colors and enough initialized color pairs; otherwise the legacy
// meters are used.
static inline bool interface_supports_graphical_meters(const struct nvtop_interface *interface) {
  return interface->options.meter_style == nvtop_meter_style_graphical && interface->colors_initialized &&
         COLORS >= 8 && COLOR_PAIRS > bar_effective_red_color;
}

enum device_field {
  device_name = 0,
  device_fan_speed,
  device_power,
  device_ecc,
  device_pcie,
  device_clock,
  device_mem_clock,
  device_nvlink_errors,
  device_extra_info,
  device_field_count,
};

// Draw the hostname right-aligned in the shortcut bar, if there is room left for it
void draw_shortcut_bar_hostname(WINDOW *win, bool show_hostname);
// From the setup window: shows or hides the hostname, and saves the choice
void interface_toggle_show_hostname(struct nvtop_interface *interface);
// From the setup window: turns the mouse on or off, and saves the choice
void interface_toggle_mouse_support(struct nvtop_interface *interface);

// The process list is shown with room for a process, also under a hidden bar
// drawn over its last row: the filter, sort and kill menus act on it
bool interface_process_list_on_screen(const struct nvtop_interface *interface);
// Whether the function bar is drawn. When hidden in the main view, it is still
// drawn while setup, the filter prompt or a process menu is open.
bool interface_shortcut_bar_visible(const struct nvtop_interface *interface);
// The shortcut bar is drawn again: forget where its entries were
void interface_clear_shortcut_regions(struct nvtop_interface *interface);
// A click from column start (included) to end (excluded) of the shortcut bar
// stands for the key
void interface_add_shortcut_region(struct nvtop_interface *interface, int start, int end, int key);

// Tests: inspect or force how getmouse orders events read together.
enum mouse_event_order interface_mouse_event_order(void);
void interface_set_mouse_event_order(enum mouse_event_order order);

// Selects what the click at (y, x), in screen cells, landed on in the setup
// window, and returns it
struct mouse_target handle_setup_win_click(struct nvtop_interface *interface, int y, int x);
// The key a turn of the wheel stands for in the setup window: while a value
// that + and - change is selected, those keys (up for +), else ERR. The
// wheel does not move the selection there, or it would stop on such a value
// and change it.
int setup_win_wheel_key(const struct nvtop_interface *interface, bool up);

inline void set_attribute_between(WINDOW *win, int startY, int startX, int endX, attr_t attr, short pair) {
  int rows, cols;
  getmaxyx(win, rows, cols);
  (void)rows;
  if (startX >= cols || endX < 0)
    return;
  startX = startX < 0 ? 0 : startX;
  endX = endX > cols ? cols : endX;
  int size = endX - startX;
  mvwchgat(win, startY, startX, size, attr, pair, NULL);
}

#endif // INTERFACE_INTERNAL_COMMON_H__
