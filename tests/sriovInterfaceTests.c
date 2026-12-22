/* SPDX-License-Identifier: GPL-3.0-or-later */

// Check the tree of the process list: the order of its rows, the selection,
// which also goes over the rows of the devices and VFs, and how the rows are drawn.
#include "../src/hostname.c"
#include "../src/interface.c"
#include "../src/process_filter.c"

#include <locale.h>

#define CHECK(condition)                                                                                               \
  do {                                                                                                                 \
    if (!(condition)) {                                                                                                \
      fprintf(stderr, "%s:%d: %s\n", __FILE__, __LINE__, #condition);                                                  \
      return false;                                                                                                    \
    }                                                                                                                  \
  } while (0)

static struct gpu_vendor vendor = {.name = "Test"};
static struct gpu_info pf, regular;
static struct gpu_process pf_processes[3], regular_processes[1];
static struct gpu_sriov_function functions[3];
static LIST_HEAD(devices);

static void add_process(struct gpu_process *process, pid_t pid, unsigned function, unsigned gpu_usage,
                        const char *cmdline) {
  memset(process, 0, sizeof(*process));
  process->pid = pid;
  process->sriov_function = function;
  process->type = gpu_process_compute;
  SET_GPUINFO_PROCESS(process, gpu_usage, gpu_usage);
  SET_GPUINFO_PROCESS(process, cmdline, (char *)cmdline);
  SET_GPUINFO_PROCESS(process, user_name, (char *)"user");
}

// Device 0: a PF with 2 VFs, its processes 10 and 11 and process 20 on VF1.
// Device 1: a GPU without VFs and its process 30.
static void setup_devices(void) {
  INIT_LIST_HEAD(&devices);
  pf = (struct gpu_info){.vendor = &vendor};
  regular = (struct gpu_info){.vendor = &vendor};
  pf.static_info.encode_decode_shared = true;
  snprintf(pf.static_info.device_name, sizeof(pf.static_info.device_name), "Test PF");
  SET_VALID(gpuinfo_device_name_valid, pf.static_info.valid);
  add_process(&pf_processes[0], 10, 0, 5, "pf-small");
  add_process(&pf_processes[1], 20, 1, 70, "vf-job");
  add_process(&pf_processes[2], 11, 0, 50, "pf-big");
  pf.processes = pf_processes;
  pf.processes_count = 3;
  functions[0] = (struct gpu_sriov_function){.pdev = "0000:03:00.0", .driver = "xe"};
  functions[1] = (struct gpu_sriov_function){.pdev = "0000:03:00.1",
                                             .driver = "xe",
                                             .gpu_util_valid = true,
                                             .gpu_util_rate = 23,
                                             .decoder_valid = true,
                                             .decoder_rate = 4,
                                             .memory_valid = true,
                                             .total_memory_valid = true,
                                             .total_memory = 4ULL << 30,
                                             .used_memory = 1ULL << 30};
  functions[2] = (struct gpu_sriov_function){.pdev = "0000:03:00.2", .driver = ""};
  pf.sriov_functions = functions;
  pf.sriov_function_count = 3;
  add_process(&regular_processes[0], 30, 0, 90, "other-gpu");
  regular.processes = regular_processes;
  regular.processes_count = 1;
  list_add_tail(&pf.list, &devices);
  list_add_tail(&regular.list, &devices);
}

static struct nvtop_interface test_interface(bool descending) {
  struct nvtop_interface interface = {0};
  interface.options.process_sort_fields[0] = process_gpu_rate;
  interface.options.process_sort_count = 1;
  interface.options.sort_descending_order = descending;
  interface.options.show_graphical_processes = interface.options.show_compute_processes =
      interface.options.show_video_processes = interface.options.show_idle_processes =
          interface.options.show_unknown_processes = true;
  interface.options.process_fields_displayed = process_default_displayed_field();
  return interface;
}

// The rows, as their pid, 1000 + the VF of a VF row or 2000 + the device of a
// device row
static bool rows_are(const all_processes *all_procs, const int *expected, unsigned count) {
  CHECK(all_procs->processes_count == count);
  for (unsigned i = 0; i < count; ++i) {
    const struct gpuid_and_process *row = &all_procs->processes[i];
    int id = row->device_row     ? 2000 + (int)row->gpu_id
             : row->function_row ? 1000 + (int)row->sriov_function
                                 : row->process->pid;
    if (id != expected[i]) {
      fprintf(stderr, "row %u: %d instead of %d\n", i, id, expected[i]);
      return false;
    }
  }
  return true;
}

static all_processes build(struct nvtop_interface *interface) {
  all_processes all_procs = all_processes_array(&devices, interface);
  filter_processes(&all_procs, interface);
  sort_process(all_procs, &interface->options);
  return all_procs;
}

// The processes are only sorted within their device and function, in either
// direction. Every device has a row, the GPU without VFs too.
static bool tree_order(void) {
  setup_devices();
  struct nvtop_interface interface = test_interface(true);
  all_processes all_procs = build(&interface);
  CHECK(all_procs.tree);
  CHECK(rows_are(&all_procs, (int[]){2000, 11, 10, 1001, 20, 1002, 2001, 30}, 8));
  free_all_processes(&all_procs);
  interface = test_interface(false);
  all_procs = build(&interface);
  CHECK(rows_are(&all_procs, (int[]){2000, 10, 11, 1001, 20, 1002, 2001, 30}, 8));
  free_all_processes(&all_procs);
  // Without sort fields, the list keeps the order of the tree
  interface.options.process_sort_count = 0;
  all_procs = build(&interface);
  CHECK(rows_are(&all_procs, (int[]){2000, 10, 11, 1001, 20, 1002, 2001, 30}, 8));
  free_all_processes(&all_procs);
  return true;
}

// Without VFs, the processes of all the devices are sorted together, as
// before, unless the tree is always asked for
static bool flat_order(void) {
  setup_devices();
  pf.sriov_function_count = 0;
  pf.processes_count = 2;
  pf_processes[1] = pf_processes[2];
  struct nvtop_interface interface = test_interface(true);
  all_processes all_procs = build(&interface);
  CHECK(!all_procs.tree);
  CHECK(rows_are(&all_procs, (int[]){30, 11, 10}, 3));
  free_all_processes(&all_procs);
  interface.options.process_tree = nvtop_process_tree_always;
  all_procs = build(&interface);
  CHECK(all_procs.tree);
  CHECK(rows_are(&all_procs, (int[]){2000, 11, 10, 2001, 30}, 5));
  CHECK(!strcmp(process_tree_prefix(&all_procs.processes[0], true, true), ""));
  CHECK(!strcmp(process_tree_prefix(&all_procs.processes[1], true, true), "├─ "));
  CHECK(!strcmp(process_tree_prefix(&all_procs.processes[2], true, true), "└─ "));
  CHECK(!strcmp(process_tree_prefix(&all_procs.processes[4], true, false), "`- "));
  free_all_processes(&all_procs);
  return true;
}

// A filter keeps the rows of the devices and VFs, which show the VFs used
// from virtual machines
static bool filter_keeps_vfs(void) {
  setup_devices();
  struct nvtop_interface interface = test_interface(true);
  snprintf(interface.process.filter, sizeof(interface.process.filter), "pf-big");
  all_processes all_procs = build(&interface);
  CHECK(rows_are(&all_procs, (int[]){2000, 11, 1001, 1002, 2001}, 5));
  free_all_processes(&all_procs);
  return true;
}

static bool tree_glyphs(void) {
  setup_devices();
  struct nvtop_interface interface = test_interface(true);
  all_processes all_procs = build(&interface);
  const struct gpuid_and_process *rows = all_procs.processes;
  // The PF processes hang below the device, before its VFs
  CHECK(!strcmp(process_tree_prefix(&rows[0], true, true), ""));
  CHECK(!strcmp(process_tree_prefix(&rows[1], true, true), "├─ "));
  CHECK(!strcmp(process_tree_prefix(&rows[2], true, true), "├─ "));
  CHECK(!strcmp(process_tree_prefix(&rows[3], true, true), "├─"));
  CHECK(!strcmp(process_tree_prefix(&rows[4], true, true), "│ └─ "));
  CHECK(!strcmp(process_tree_prefix(&rows[5], true, true), "└─"));
  CHECK(!strcmp(process_tree_prefix(&rows[4], true, false), "| `- "));
  CHECK(!strcmp(process_tree_prefix(&rows[6], true, true), ""));
  CHECK(!strcmp(process_tree_prefix(&rows[7], true, true), "└─ "));
  // Out of the tree, no glyphs
  CHECK(!strcmp(process_tree_prefix(&rows[1], false, true), ""));
  // A process of the last VF hangs below it
  pf_processes[1].sriov_function = 2;
  free_all_processes(&all_procs);
  all_procs = build(&interface);
  CHECK(rows_are(&all_procs, (int[]){2000, 11, 10, 1001, 1002, 20, 2001, 30}, 8));
  CHECK(!strcmp(process_tree_prefix(&all_procs.processes[5], true, true), "  └─ "));
  free_all_processes(&all_procs);
  return true;
}

// The selection goes over the rows of the devices and VFs, which have no
// process to act on
static bool selection_over_vfs(void) {
  setup_devices();
  struct nvtop_interface interface = test_interface(true);
  all_processes all_procs = build(&interface);
  // Rows: device 0, 11, 10, VF1, 20, VF2, device 1, 30
  struct process_window *process = &interface.process;
  process->selected_row = 0;
  update_process_selection(&all_procs, process);
  CHECK(process->selected_row == 0 && process->selected_pid == -1);
  process->selected_row = 3;
  update_process_selection(&all_procs, process);
  CHECK(process->selected_row == 3 && process->selected_pid == -1);
  process->selected_row = 4;
  update_process_selection(&all_procs, process);
  CHECK(process->selected_pid == 20);
  // Past the end, the selection stays on the last row
  process->selected_row = 9;
  update_process_selection(&all_procs, process);
  CHECK(process->selected_row == 7 && process->selected_pid == 30);
  free_all_processes(&all_procs);
  return true;
}

#ifdef NVTOP_HAVE_WIDE_CURSES
static wchar_t cell_char(WINDOW *win, int y, int x) {
  cchar_t cell;
  wchar_t text[CCHARW_MAX + 1] = {0};
  attr_t attrs;
  short pair;
  mvwin_wch(win, y, x, &cell);
  getcchar(&cell, text, &attrs, &pair, NULL);
  return text[0];
}
#endif

// The line counts in columns on screen: the tree glyphs take several bytes
// each, and a wide character cut by the left edge leaves a blank
static bool line_columns(void) {
#ifdef NVTOP_HAVE_WIDE_CURSES
  if (!setlocale(LC_CTYPE, "C.UTF-8") && !setlocale(LC_CTYPE, "en_US.UTF-8"))
    return true;
  FILE *out = tmpfile(), *in = tmpfile();
  SCREEN *screen = out && in ? newterm("xterm", out, in) : NULL;
  if (!screen)
    return true;
  WINDOW *win = newwin(1, 20, 0, 0);
  CHECK(win);
  const char *line = "ab\u2502 \u2514\u2500 cdef";
  print_line_columns(win, 0, line, 0, 20);
  CHECK(getcurx(win) == 11);
  werase(win);
  print_line_columns(win, 0, line, 3, 5);
  CHECK(getcurx(win) == 5 && cell_char(win, 0, 1) == 0x2514 && cell_char(win, 0, 4) == L'c');
  werase(win);
  print_line_columns(win, 0, "a\u4e2db", 2, 5);
  CHECK(getcurx(win) == 2 && cell_char(win, 0, 0) == L' ' && cell_char(win, 0, 1) == L'b');
  werase(win);
  // A wide character that does not fit at the right edge stays out
  print_line_columns(win, 0, "ab\u4e2d", 0, 3);
  CHECK(getcurx(win) == 2);
  werase(win);
  // A character that does not print shows as an escape: a tab or a newline
  // does not move the cursor elsewhere
  print_line_columns(win, 0, "a\001b\377c", 0, 20);
  CHECK(getcurx(win) == 6 && cell_char(win, 0, 1) == L'^' && cell_char(win, 0, 2) == L'A' &&
        cell_char(win, 0, 4) == L'?');
  werase(win);
  print_line_columns(win, 0, "a\001b", 0, 2);
  CHECK(getcurx(win) == 1);
  werase(win);
  print_line_columns(win, 0, "a\tb\ncdefgh", 0, 5);
  CHECK(getcury(win) == 0 && getcurx(win) == 4 && cell_char(win, 0, 1) == L'^' && cell_char(win, 0, 2) == L'I');
  werase(win);
  print_line_columns(win, 0, "a\tb", 2, 5);
  CHECK(getcurx(win) == 2 && cell_char(win, 0, 0) == L' ' && cell_char(win, 0, 1) == L'b');
  delwin(win);
  endwin();
  delscreen(screen);
  fclose(out);
  fclose(in);
#endif
  return true;
}

static bool row_text(WINDOW *win, int row, const char *expected) {
  char text[256];
  mvwinnstr(win, row, 0, text, sizeof(text) - 1);
  for (int i = (int)strlen(text) - 1; i >= 0 && text[i] == ' '; --i)
    text[i] = '\0';
  if (strcmp(text, expected)) {
    fprintf(stderr, "row %d: \"%s\" instead of \"%s\"\n", row, text, expected);
    return false;
  }
  return true;
}

// The rows of a device and of a VF show their values, and the processes hang
// below them
static bool draw_rows(void) {
  FILE *out = tmpfile(), *in = tmpfile();
  SCREEN *screen = out && in ? newterm("xterm", out, in) : NULL;
  if (!screen)
    return true;
  setup_devices();
  SET_GPUINFO_DYNAMIC(&pf.dynamic_info, gpu_util_rate, 62);
  SET_GPUINFO_DYNAMIC(&pf.dynamic_info, decoder_rate, 4);
  SET_GPUINFO_DYNAMIC(&pf.dynamic_info, total_memory, 16ULL << 30);
  SET_GPUINFO_DYNAMIC(&pf.dynamic_info, used_memory, 4ULL << 30);
  struct nvtop_interface interface = test_interface(true);
  interface.options.process_fields_displayed = 0;
  enum process_field shown[] = {process_pid, process_type, process_gpu_rate, process_enc_rate, process_dec_rate,
                                process_memory, process_cpu_usage, process_command};
  for (unsigned i = 0; i < sizeof(shown) / sizeof(*shown); ++i)
    interface.options.process_fields_displayed =
        process_add_field_to_display(shown[i], interface.options.process_fields_displayed);
  interface.process.process_win = newwin(10, 120, 0, 0);
  CHECK(interface.process.process_win);
  all_processes all_procs = build(&interface);
  interface.process.selected_row = 0;
  print_processes_on_screen(all_procs, &interface.process, process_gpu_rate, interface.options.process_fields_displayed,
                            false, false);
  WINDOW *win = interface.process.process_win;
  CHECK(row_text(win, 1, "      -  DEV  62%  N/A   4%   4096MiB  25%        Test PF - PF+2VF -"));
  CHECK(row_text(win, 2, "     11  -C-  50%  N/A  N/A            N/A    N/A |- pf-big"));
  CHECK(row_text(win, 4, "      -  VF1  23%  N/A   4%   1024MiB  25%        |-VF1 xe"));
  CHECK(row_text(win, 5, "     20  -C-  70%  N/A  N/A            N/A    N/A | `- vf-job"));
  CHECK(row_text(win, 6, "      -  VF2  N/A  N/A  N/A            N/A        `-VF2 no driver"));
  CHECK(row_text(win, 7, "      -  DEV  N/A  N/A  N/A            N/A        N/A"));
  CHECK(row_text(win, 8, "     30  -C-  90%  N/A  N/A            N/A    N/A `- other-gpu"));
  free_all_processes(&all_procs);
  delwin(interface.process.process_win);
  endwin();
  delscreen(screen);
  fclose(out);
  fclose(in);
  return true;
}

// The type shows like permissions, with middle dots where the terminal has
// them: they take one column each, so the next columns stay in place
static bool draw_types(void) {
#ifdef NVTOP_HAVE_WIDE_CURSES
  // Before the glyphs are looked up, once
  if (!setlocale(LC_CTYPE, "C.UTF-8") && !setlocale(LC_CTYPE, "en_US.UTF-8"))
    return true;
  FILE *out = tmpfile(), *in = tmpfile();
  SCREEN *screen = out && in ? newterm("xterm", out, in) : NULL;
  if (!screen)
    return true;
  CHECK(nvtop_meter_available_glyphs().middle_dot);
  setup_devices();
  pf_processes[2].type = (enum gpu_process_type)(gpu_process_graphical | gpu_process_video); // pid 11
  pf_processes[0].type = gpu_process_idle;                                                   // pid 10
  pf_processes[1].type = gpu_process_unknown;                                                // pid 20
  regular_processes[0].type = gpu_process_all_work;                                          // pid 30
  struct nvtop_interface interface = test_interface(true);
  interface.options.process_fields_displayed = 0;
  enum process_field shown[] = {process_pid, process_type, process_gpu_rate, process_command};
  for (unsigned i = 0; i < sizeof(shown) / sizeof(*shown); ++i)
    interface.options.process_fields_displayed =
        process_add_field_to_display(shown[i], interface.options.process_fields_displayed);
  interface.process.process_win = newwin(10, 120, 0, 0);
  CHECK(interface.process.process_win);
  all_processes all_procs = build(&interface);
  interface.process.selected_row = 0;
  print_processes_on_screen(all_procs, &interface.process, process_gpu_rate, interface.options.process_fields_displayed,
                            false, false);
  WINDOW *win = interface.process.process_win;
  const struct {
    int row;
    wchar_t type[3];
    wchar_t usage; // First character of the next column
  } rows[] = {{2, {L'G', 0x00B7, L'V'}, L'5'},
              {3, {0x00B7, 0x00B7, 0x00B7}, L' '},
              {5, {L'N', L'/', L'A'}, L'7'},
              {8, {L'G', L'C', L'V'}, L'9'}};
  for (unsigned i = 0; i < sizeof(rows) / sizeof(*rows); ++i) {
    for (int column = 0; column < 3; ++column)
      CHECK(cell_char(win, rows[i].row, 9 + column) == rows[i].type[column]);
    CHECK(cell_char(win, rows[i].row, 12) == L' ' && cell_char(win, rows[i].row, 14) == rows[i].usage);
  }
  free_all_processes(&all_procs);
  delwin(interface.process.process_win);
  endwin();
  delscreen(screen);
  fclose(out);
  fclose(in);
#endif
  return true;
}

// A device row has the memory of its header: the same truncated percentage,
// and the system RAM where the header shows it
static bool device_row_like_header(void) {
  setup_devices();
  struct gpu_process row;
  SET_GPUINFO_DYNAMIC(&regular.dynamic_info, total_memory, 16ULL << 30);
  SET_GPUINFO_DYNAMIC(&regular.dynamic_info, used_memory, 4352ULL << 20); // 26.6%
  fill_device_row(&row, &regular, false);
  CHECK(GPUINFO_PROCESS_FIELD_VALID(&row, gpu_memory_percentage) && row.gpu_memory_percentage == 26);
  regular.static_info.memory_shared_with_host = true;
  SET_GPUINFO_DYNAMIC(&regular.dynamic_info, system_total_memory, 64ULL << 30);
  SET_GPUINFO_DYNAMIC(&regular.dynamic_info, system_free_memory, 48ULL << 30);
  fill_device_row(&row, &regular, true);
  CHECK(row.gpu_memory_usage == 16ULL << 30 && row.gpu_memory_percentage == 25);
  // Without a total, the header shows N/A, and so does the row
  regular.static_info.memory_shared_with_host = false;
  RESET_GPUINFO_DYNAMIC(&regular.dynamic_info, total_memory);
  fill_device_row(&row, &regular, false);
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(&row, gpu_memory_usage));
  return true;
}

// The rows each header gives to the functions, for the device with the most
static bool header_rows(void) {
  setup_devices();
  struct nvtop_interface interface = test_interface(true);
  nvtop_interface_gpu_opts opts[2] = {{.linkedGpu = &pf}, {.linkedGpu = &regular}};
  interface.options.gpu_specific_opts = opts;
  interface.monitored_dev_count = 2;
  // 2 full cells or 5 compact ones fit in 100 columns: 3 functions
  CHECK(sriov_block_rows(&interface, nvtop_sriov_details_full, 100) == 2);
  CHECK(sriov_block_rows(&interface, nvtop_sriov_details_compact, 100) == 1);
  CHECK(sriov_block_rows(&interface, nvtop_sriov_details_off, 100) == 0);
  CHECK(sriov_block_rows(&interface, nvtop_sriov_details_full, 40) == UINT_MAX);
  CHECK(sriov_block_rows(&interface, nvtop_sriov_details_compact, 40) == 2);
  // Without VFs, no rows at all
  interface.monitored_dev_count = 1;
  opts[0].linkedGpu = &regular;
  CHECK(sriov_block_rows(&interface, nvtop_sriov_details_full, 100) == 0);
  return true;
}

// The functions give way before the charts shrink below a comfortable height
static bool header_room(void) {
  struct window_position devices_without[1] = {{0, 0, 90, 3}}, devices_with[1] = {{0, 0, 90, 5}};
  struct window_position plots_without[MAX_CHARTS] = {{0, 3, 90, 20}}, plots_with[MAX_CHARTS] = {{0, 5, 90, 18}};
  struct interface_layout without = {.device_positions = devices_without,
                                     .plot_positions = plots_without,
                                     .num_plots = 1,
                                     .process_position = {0, 23, 90, 10}};
  struct interface_layout with = {.device_positions = devices_with,
                                  .plot_positions = plots_with,
                                  .num_plots = 1,
                                  .process_position = {0, 23, 90, 10}};
  CHECK(sriov_layout_keeps_room(&without, &with, 1, 33));
  // A chart may shrink down to 11 rows, not below the height it has without them
  plots_with[0].sizeY = 11;
  CHECK(sriov_layout_keeps_room(&without, &with, 1, 33));
  plots_with[0].sizeY = 10;
  CHECK(!sriov_layout_keeps_room(&without, &with, 1, 33));
  plots_without[0].sizeY = 9;
  plots_with[0].sizeY = 8;
  CHECK(!sriov_layout_keeps_room(&without, &with, 1, 33));
  plots_with[0].sizeY = 9;
  CHECK(sriov_layout_keeps_room(&without, &with, 1, 33));
  // No chart is lost, the process list keeps a few rows, the headers stay on screen
  with.num_plots = 0;
  CHECK(!sriov_layout_keeps_room(&without, &with, 1, 33));
  with.num_plots = 1;
  with.process_position.sizeY = 5;
  CHECK(!sriov_layout_keeps_room(&without, &with, 1, 33));
  with.process_position.sizeY = 6;
  CHECK(sriov_layout_keeps_room(&without, &with, 1, 33));
  CHECK(!sriov_layout_keeps_room(&without, &with, 1, 4));
  return true;
}

// The memory of a cell keeps to 6 characters, also where it rounds up
static bool sriov_memory_width(void) {
  static const struct {
    uint64_t bytes;
    const char *text;
  } cases[] = {{(uint64_t)(9.997 * (1 << 30)), "10.0Gi"},
               {(uint64_t)(99.97 * (1 << 30)), "100Gi"},
               {(uint64_t)(9.99 * (1 << 30)), "9.99Gi"},
               {(uint64_t)(999.7 * (1 << 20)), "1000Mi"},
               {999, "999 B"}};
  for (unsigned i = 0; i < sizeof(cases) / sizeof(*cases); ++i) {
    char text[16];
    format_sriov_memory(text, sizeof(text), cases[i].bytes);
    if (strcmp(text, cases[i].text)) {
      fprintf(stderr, "%s instead of %s\n", text, cases[i].text);
      return false;
    }
  }
  return true;
}

static bool draw_header_cells(void) {
  FILE *out = tmpfile(), *in = tmpfile();
  SCREEN *screen = out && in ? newterm("xterm", out, in) : NULL;
  if (!screen)
    return true;
  setup_devices();
  struct nvtop_meter_glyphs glyphs = {0};
  struct nvtop_meter_levels levels = {0};
  struct device_window dev = {0};
  CHECK(alloc_sriov_block(0, 0, 100, nvtop_sriov_details_compact, 1, 3, &dev));
  CHECK(dev.sriov_cells_per_row == 5 && dev.sriov_cell_count == 3 && !dev.sriov_cell_meters);
  draw_sriov_block(&dev, &pf, nvtop_sriov_details_compact, true, glyphs, levels);
  CHECK(row_text(dev.sriov_block, 0, "[PF     --     --] [VF1   23% 1.00Gi] [VF2    --     --]"));
  free_sriov_block(&dev);
  // Full cells share the header width, their meters between the label and the video
  CHECK(alloc_sriov_block(0, 0, 100, nvtop_sriov_details_full, 2, 3, &dev));
  CHECK(dev.sriov_cells_per_row == 2 && dev.sriov_cell_cols == 49 && dev.sriov_cell_meters);
  draw_sriov_block(&dev, &pf, nvtop_sriov_details_full, true, glyphs, levels);
  CHECK(
      row_text(dev.sriov_block, 0,
               "[PF   GPU[         --] MEM[         --] VID   --] [VF1  GPU[|||     23%] MEM[|||  1.00Gi] VID   4%]"));
  CHECK(row_text(dev.sriov_block, 1, "[VF2  GPU[         --] MEM[         --] VID   --]"));
  free_sriov_block(&dev);
  endwin();
  delscreen(screen);
  fclose(out);
  fclose(in);
  return true;
}

// The fdinfo sweep is not part of the test: the vendor lists the processes
void processinfo_sweep_fdinfos(void) {}

static struct gpu_process listed_processes[3];

static void list_processes(struct gpu_info *device) {
  memcpy(device->processes, listed_processes, sizeof(listed_processes));
  device->processes_count = 3;
}

// The memory of a process on a VF is a share of the memory of the VF, like
// the row of the VF
static bool process_memory_of_vf(void) {
  setup_devices();
  struct gpu_vendor listing = {.name = "Test", .refresh_running_processes = list_processes};
  pf.vendor = &listing;
  struct gpu_process processes[3];
  pf.processes = processes;
  pf.processes_array_size = 3;
  SET_GPUINFO_DYNAMIC(&pf.dynamic_info, total_memory, 16ULL << 30);
  for (unsigned i = 0; i < 3; ++i) {
    memset(&listed_processes[i], 0, sizeof(listed_processes[i]));
    listed_processes[i].pid = getpid();
    listed_processes[i].sriov_function = i;
    SET_GPUINFO_PROCESS(&listed_processes[i], gpu_memory_usage, 1ULL << 30);
  }
  LIST_HEAD(monitored);
  list_add_tail(&pf.list, &monitored);
  gpuinfo_refresh_processes(&monitored);
  CHECK(processes[0].gpu_memory_percentage == 6);
  CHECK(GPUINFO_PROCESS_FIELD_VALID(&processes[1], gpu_memory_percentage) && processes[1].gpu_memory_percentage == 25);
  // The memory of VF2 is not known
  CHECK(!GPUINFO_PROCESS_FIELD_VALID(&processes[2], gpu_memory_percentage));
  // The capacity of the VF alone is enough
  functions[1].memory_valid = false;
  gpuinfo_refresh_processes(&monitored);
  CHECK(GPUINFO_PROCESS_FIELD_VALID(&processes[1], gpu_memory_percentage) && processes[1].gpu_memory_percentage == 25);
  gpuinfo_clear_cache();
  return true;
}

// Without a used-memory counter, the PF counts the processes of its own and
// the VRAM it set aside for each VF, like the kernel does
static bool pf_memory_counts_vf_quotas(void) {
  setup_devices();
  functions[2].total_memory_valid = true;
  functions[2].total_memory = 2ULL << 30;
  SET_GPUINFO_DYNAMIC(&pf.dynamic_info, total_memory, 16ULL << 30);
  for (unsigned i = 0; i < 3; ++i)
    SET_GPUINFO_PROCESS(&pf_processes[i], gpu_memory_usage, 512ULL << 20);
  LIST_HEAD(monitored);
  list_add_tail(&pf.list, &monitored);
  gpuinfo_fix_dynamic_info_from_process_info(&monitored);
  // Processes 10 and 11 on the PF, the quotas of VF1 and VF2; process 20 runs
  // within the quota of VF1
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&pf.dynamic_info, used_memory));
  CHECK(pf.dynamic_info.used_memory == (1ULL << 30) + (4ULL << 30) + (2ULL << 30));
  // More than the total, e.g. a buffer counted twice: the PF shows full
  RESET_GPUINFO_DYNAMIC(&pf.dynamic_info, used_memory);
  RESET_GPUINFO_DYNAMIC(&pf.dynamic_info, free_memory);
  RESET_GPUINFO_DYNAMIC(&pf.dynamic_info, mem_util_rate);
  SET_GPUINFO_DYNAMIC(&pf.dynamic_info, total_memory, 6ULL << 30);
  gpuinfo_fix_dynamic_info_from_process_info(&monitored);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&pf.dynamic_info, used_memory) && pf.dynamic_info.used_memory == 6ULL << 30);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&pf.dynamic_info, free_memory) && pf.dynamic_info.free_memory == 0);
  CHECK(GPUINFO_DYNAMIC_FIELD_VALID(&pf.dynamic_info, mem_util_rate) && pf.dynamic_info.mem_util_rate == 100);
  return true;
}

int main(int argc, char **argv) {
  static const struct {
    const char *name;
    bool (*run)(void);
  } cases[] = {{"tree_order", tree_order},
               {"flat_order", flat_order},
               {"filter_keeps_vfs", filter_keeps_vfs},
               {"tree_glyphs", tree_glyphs},
               {"selection_over_vfs", selection_over_vfs},
               {"line_columns", line_columns},
               {"draw_rows", draw_rows},
               {"draw_types", draw_types},
               {"device_row_like_header", device_row_like_header},
               {"header_rows", header_rows},
               {"header_room", header_room},
               {"sriov_memory_width", sriov_memory_width},
               {"draw_header_cells", draw_header_cells},
               {"process_memory_of_vf", process_memory_of_vf},
               {"pf_memory_counts_vf_quotas", pf_memory_counts_vf_quotas}};
  if (argc != 2)
    return EXIT_FAILURE;
  for (unsigned i = 0; i < sizeof(cases) / sizeof(*cases); ++i)
    if (!strcmp(argv[1], cases[i].name))
      return cases[i].run() ? EXIT_SUCCESS : EXIT_FAILURE;
  return EXIT_FAILURE;
}
