/*
 *
 * Copyright (C) 2022 Maxime Schmitt <maxime.schmitt91@gmail.com>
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

#include <algorithm>
#include <cstdio>
#include <cstdlib>
#include <gtest/gtest.h>
#include <iostream>
#include <unistd.h>
#include <vector>

extern "C" {
#include "nvtop/extract_gpuinfo_common.h"
#include "nvtop/interface.h"
#include "nvtop/interface_layout_selection.h"
#include "nvtop/interface_options.h"
#include "nvtop/pcie_utilization.h"
}

static std::ostream &operator<<(std::ostream &os, const struct window_position &win) {
  os << "Win (" << win.posX << ", " << win.posY << ")--(" << win.posX + win.sizeX << "," << win.posY + win.sizeY << ")";
  return os;
}

namespace {

// Returns true if the two windows overlap, false otherwise.
bool window_position_overlap(struct window_position &w1, struct window_position &w2) {
  bool overlapX = w1.posX == w2.posX || (w1.posX < w2.posX && w1.posX + w1.sizeX - 1 >= w2.posX) ||
                  (w1.posX > w2.posX && w2.posX + w2.sizeX - 1 >= w1.posX);
  bool overlapY = w1.posY == w2.posY || (w1.posY < w2.posY && w1.posY + w1.sizeY - 1 >= w2.posY) ||
                  (w1.posY > w2.posY && w2.posY + w2.sizeY - 1 >= w1.posY);
  return overlapX && overlapY;
}

bool window_is_empty(const struct window_position &w1) { return w1.sizeX == 0 || w1.sizeY == 0; }

// Check that the window is not empty
// Returns true if the window is not empty
bool check_non_empty_window(const struct window_position &w1) {
  EXPECT_GT(w1.sizeX, 0) << "Window " << w1 << " should not be empty";
  EXPECT_GT(w1.sizeY, 0) << "Window " << w1 << " should not be empty";
  return not window_is_empty(w1);
}

// Check that the none of the windows overlap any other
bool check_no_windows_overlap(std::vector<struct window_position> &windows) {
  bool has_overlap = false;
  for (unsigned winId = 0; winId < windows.size(); ++winId) {
    struct window_position &currentWin = windows[winId];
    for (unsigned winCompareId = winId + 1; winCompareId < windows.size(); ++winCompareId) {
      struct window_position &compareTo = windows[winCompareId];
      bool overlaps = window_position_overlap(currentWin, compareTo);
      EXPECT_FALSE(overlaps) << "Between " << currentWin << " and " << compareTo;
      has_overlap = has_overlap || overlaps;
    }
  }
  return !has_overlap;
}

// Check that win does not extend past the container
// Returns true if win is contained inside the container
bool check_window_inside(const struct window_position &win, const struct window_position &container) {
  bool insideX = win.posX >= container.posX && win.posX + win.sizeX - 1 <= container.posX + container.sizeX - 1;
  EXPECT_TRUE(insideX) << win << " is not inside " << container;
  bool insideY = win.posY >= container.posY && win.posY + win.sizeY - 1 <= container.posY + container.sizeY - 1;
  EXPECT_TRUE(insideY) << win << " is not inside " << container;
  return insideX && insideY;
}

// Check that w1 is below w2
bool check_window_below(const struct window_position &w1, const struct window_position &w2) {
  EXPECT_GT(w1.posY, w2.posY + w2.sizeY - 1) << w1 << " is not below " << w2;
  return w1.posY > w2.posY + w2.sizeY - 1;
}

// Returns true if the layout is valid
bool check_layout(struct window_position screen, std::vector<struct window_position> &dev_pos,
                  std::vector<struct window_position> &plot_position, struct window_position process_position,
                  struct window_position setup_position) {
  bool layout_valid = true;

  // Header
  // A particularity of the header is that it can be bigger than the screen
  for (auto const &dev_win : dev_pos) {
    bool valid = check_non_empty_window(dev_win);
    if (!valid)
      std::cout << "Error with header window: " << dev_win << std::endl;
    layout_valid = layout_valid && valid;
  }
  layout_valid = layout_valid && check_no_windows_overlap(dev_pos);

  // Plots
  for (auto const &plot_win : plot_position) {
    bool valid = check_non_empty_window(plot_win);
    if (!valid)
      std::cout << "Error with plot window: " << plot_win << std::endl;
    layout_valid = layout_valid && valid;
  }
  for (auto const &dev_win : dev_pos) {
    for (auto const &plot_win : plot_position) {
      layout_valid = layout_valid && check_window_below(plot_win, dev_win);
      layout_valid = layout_valid && check_window_inside(plot_win, screen);
    }
  }
  layout_valid = layout_valid && check_no_windows_overlap(plot_position);

  // Processes
  for (auto const &plot_win : plot_position) {
    layout_valid = layout_valid && check_window_below(process_position, plot_win);
  }
  if (not window_is_empty(process_position))
    layout_valid = layout_valid && check_window_inside(process_position, screen);

  return layout_valid;
}

bool test_with_terminal_size(unsigned device_count, unsigned header_rows, unsigned header_cols, unsigned rows,
                             unsigned cols) {
  struct window_position screen = {.posX = 0, .posY = 0, .sizeX = cols, .sizeY = rows};

  nvtop_interface_gpu_opts to_draw_default = {.to_draw = plot_default_draw_info()};
  std::vector<nvtop_interface_gpu_opts> plot_display(device_count, to_draw_default);

  process_field_displayed proc_display = process_default_displayed_field();

  unsigned num_plots = 0;
  std::vector<struct window_position> dev_positions(device_count);
  std::vector<struct window_position> plot_positions(MAX_CHARTS);
  struct window_position process_position;
  struct window_position setup_position;
  std::vector<unsigned> map_dev_to_plot(device_count);
  compute_sizes_from_layout(device_count, header_rows, header_cols, rows, cols, plot_display.data(), proc_display,
                            dev_positions.data(), &num_plots, plot_positions.data(), map_dev_to_plot.data(),
                            &process_position, &setup_position, false);
  plot_positions.resize(num_plots);

  return check_layout(screen, dev_positions, plot_positions, process_position, setup_position);
}

} // namespace

TEST(InterfaceLayout, LayoutSelection_issue_147) { test_with_terminal_size(8, 3, 78, 26, 189); }

TEST(InterfaceLayout, CheckEmptyProcessWindow) {
  unsigned device_count = 3, header_rows = 3, header_cols = 55, rows = 4, cols = 120;
  struct window_position screen = {.posX = 0, .posY = 0, .sizeX = cols, .sizeY = rows};

  nvtop_interface_gpu_opts to_draw_default = {.to_draw = plot_default_draw_info()};
  std::vector<nvtop_interface_gpu_opts> plot_display(device_count, to_draw_default);

  process_field_displayed proc_display = process_default_displayed_field();

  unsigned num_plots = 0;
  std::vector<struct window_position> dev_positions(device_count);
  std::vector<struct window_position> plot_positions(MAX_CHARTS);
  struct window_position process_position;
  struct window_position setup_position;
  std::vector<unsigned> map_dev_to_plot(device_count);
  compute_sizes_from_layout(device_count, header_rows, header_cols, rows, cols, plot_display.data(), proc_display,
                            dev_positions.data(), &num_plots, plot_positions.data(), map_dev_to_plot.data(),
                            &process_position, &setup_position, false);
  plot_positions.resize(num_plots);
  EXPECT_EQ(num_plots, 0);
  EXPECT_TRUE(window_is_empty(process_position));
}

TEST(InterfaceLayout, FixInfiniteLoop) {
  unsigned device_count = 3, header_rows = 3, header_cols = 55, rows = 22, cols = 25;
  struct window_position screen = {.posX = 0, .posY = 0, .sizeX = cols, .sizeY = rows};

  nvtop_interface_gpu_opts to_draw_default = {.to_draw = plot_default_draw_info()};
  std::vector<nvtop_interface_gpu_opts> plot_display(device_count, to_draw_default);

  process_field_displayed proc_display = process_default_displayed_field();

  unsigned num_plots = 0;
  std::vector<struct window_position> dev_positions(device_count);
  std::vector<struct window_position> plot_positions(MAX_CHARTS);
  struct window_position process_position;
  struct window_position setup_position;
  std::vector<unsigned> map_dev_to_plot(device_count);
  compute_sizes_from_layout(device_count, header_rows, header_cols, rows, cols, plot_display.data(), proc_display,
                            dev_positions.data(), &num_plots, plot_positions.data(), map_dev_to_plot.data(),
                            &process_position, &setup_position, false);
  plot_positions.resize(num_plots);
}

TEST(InterfaceLayout, LayoutSelection_test_fail_case1) { test_with_terminal_size(32, 3, 55, 16, 1760); }

TEST(InterfaceLayout, BalancedPlotsKeepDeviceOrderAndWidths) {
  // Balancing the plot rows used to move a plot to the next row past the plots
  // following it, and the positions, stored in row order, then went to other
  // devices: GPU 6 got a 17-column chart for its four metrics.
  const unsigned counts[] = {1, 2, 2, 1, 4, 1, 4, 4, 1, 4, 2, 1};
  std::vector<nvtop_interface_gpu_opts> options(12);
  for (unsigned i = 0; i < 12; ++i)
    options[i].to_draw = (1 << counts[i]) - 1;
  std::vector<struct window_position> headers(12), plots(MAX_CHARTS);
  std::vector<unsigned> mapping(12);
  struct window_position process, setup;
  unsigned count = 0;
  compute_sizes_from_layout(12, 3, 68, 43, 186, options.data(), process_default_displayed_field(), headers.data(),
                            &count, plots.data(), mapping.data(), &process, &setup, false);
  ASSERT_EQ(count, 12u);
  for (unsigned i = 0; i < 12; ++i) {
    ASSERT_EQ(mapping[i], i);
    EXPECT_GE(plots[i].sizeX, 5 + 10 * counts[i]) << i;
    EXPECT_EQ((plots[i].sizeX - 5) % counts[i], 0u) << i;
    if (i)
      EXPECT_TRUE(plots[i].posY > plots[i - 1].posY ||
                  (plots[i].posY == plots[i - 1].posY && plots[i].posX > plots[i - 1].posX))
          << i;
  }
}

namespace {

// Build a gpuinfo_static_info with valid max PCIe gen / width fields.
struct gpuinfo_static_info make_static_info(unsigned gen, unsigned width) {
  struct gpuinfo_static_info info = {};
  SET_GPUINFO_STATIC(&info, max_pcie_gen, gen);
  SET_GPUINFO_STATIC(&info, max_pcie_link_width, width);
  return info;
}

} // namespace

TEST(PcieUtilization, MaxBandwidthPerGeneration) {
  // Per-lane effective rate (KB/s) multiplied by the link width.
  struct gpuinfo_static_info gen1 = make_static_info(1, 16);
  struct gpuinfo_static_info gen2 = make_static_info(2, 16);
  struct gpuinfo_static_info gen3 = make_static_info(3, 16);
  struct gpuinfo_static_info gen4 = make_static_info(4, 16);
  struct gpuinfo_static_info gen5 = make_static_info(5, 16);
  struct gpuinfo_static_info gen6 = make_static_info(6, 16);
  struct gpuinfo_static_info gen5x4 = make_static_info(5, 4);
  EXPECT_EQ(pcie_max_bandwidth_kbs(&gen1), 250000u * 16u);
  EXPECT_EQ(pcie_max_bandwidth_kbs(&gen2), 500000u * 16u);
  EXPECT_EQ(pcie_max_bandwidth_kbs(&gen3), 984600u * 16u);
  EXPECT_EQ(pcie_max_bandwidth_kbs(&gen4), 1969000u * 16u);
  EXPECT_EQ(pcie_max_bandwidth_kbs(&gen5), 3938000u * 16u);
  EXPECT_EQ(pcie_max_bandwidth_kbs(&gen6), 7563000u * 16u);
  // Width scales the bandwidth linearly.
  EXPECT_EQ(pcie_max_bandwidth_kbs(&gen5x4), 3938000u * 4u);
}

TEST(PcieUtilization, MaxBandwidthUnknownReturnsZero) {
  // Unsupported / unknown generation.
  struct gpuinfo_static_info gen7 = make_static_info(7, 16);
  EXPECT_EQ(pcie_max_bandwidth_kbs(&gen7), 0u);
  // Missing validity flags.
  struct gpuinfo_static_info no_info = {};
  EXPECT_EQ(pcie_max_bandwidth_kbs(&no_info), 0u);
}

TEST(PcieUtilization, LoadPercentClampsAndScales) {
  struct gpuinfo_static_info info = make_static_info(5, 16); // 63,008,000 KB/s max
  unsigned max_bw = 3938000u * 16u;
  EXPECT_EQ(pcie_load_percent(0u, &info), 0u);
  EXPECT_EQ(pcie_load_percent(max_bw / 2u, &info), 50u);
  EXPECT_EQ(pcie_load_percent(max_bw, &info), 100u);
  // Above the theoretical max is clamped to 100%.
  EXPECT_EQ(pcie_load_percent(max_bw * 2u, &info), 100u);
}

TEST(PcieUtilization, LoadPercentNoMaxReturnsZero) {
  struct gpuinfo_static_info no_info = {};
  EXPECT_EQ(pcie_load_percent(1000000u, &no_info), 0u);
}

TEST(BusyUsage, ScalesAndRounds) {
  const uint64_t second = UINT64_C(1000000000);
  EXPECT_EQ(busy_usage_from_time_usage_round(0, 0, second), 0u);
  EXPECT_EQ(busy_usage_from_time_usage_round(second / 2, 0, second), 50u);
  EXPECT_EQ(busy_usage_from_time_usage_round(3 * second + 994000000, 3 * second, second), 99u);
  EXPECT_EQ(busy_usage_from_time_usage_round(3 * second + 996000000, 3 * second, second), 100u);
  EXPECT_EQ(busy_usage_from_time_usage_round(second, 0, second), 100u);
}

TEST(BusyUsage, ClampsBusyTimeLongerThanInterval) {
  // i915 accounts the busy time in chunks: a fully busy engine can report e.g. 1.16s over a 1s interval.
  const uint64_t second = UINT64_C(1000000000);
  EXPECT_EQ(busy_usage_from_time_usage_round(second + 160000000, 0, second), 100u);
  EXPECT_EQ(busy_usage_from_time_usage_round(UINT64_C(10) * second, 0, second), 100u);
}

TEST(BusyUsage, ZeroIntervalReturnsZero) {
  // No elapsed time means no measurable rate; must not divide by zero.
  EXPECT_EQ(busy_usage_from_time_usage_round(0, 0, 0), 0u);
  EXPECT_EQ(busy_usage_from_time_usage_round(UINT64_C(1000000), 0, 0), 0u);
}

TEST(InterfaceOptions, NpuDefaultPlotsRespectMaxLines) {
  plot_info_to_draw npu = plot_npu_default_draw_info();
  // The NPU defaults add HVX/HMX on top of the GPU defaults.
  EXPECT_TRUE(plot_isset_draw_info(plot_hvx_util_rate, npu));
  EXPECT_TRUE(plot_isset_draw_info(plot_hmx_util_rate, npu));
  // They must never exceed the number of plot lines nvtop can draw.
  EXPECT_LE(plot_count_draw_info(npu), MAX_LINES_PER_PLOT);
}

TEST(InterfaceOptions, AddingManyPlotsRespectsMaxLines) {
  // Mirrors loading a config file that selects more metrics than can be drawn.
  plot_info_to_draw to_draw = 0;
  for (int i = plot_gpu_rate; i < plot_information_count; ++i)
    to_draw = plot_add_draw_info((enum plot_information)i, to_draw);
  EXPECT_LE(plot_count_draw_info(to_draw), MAX_LINES_PER_PLOT);
}

TEST(InterfaceOptions, ProcessingUnitNames) {
  EXPECT_STREQ(processing_unit_name(gpu_processing_unit_gpu), "GPU");
  EXPECT_STREQ(processing_unit_name(gpu_processing_unit_npu), "NPU");
  EXPECT_STREQ(processing_unit_name(gpu_processing_unit_ppu), "PPU");
  EXPECT_STREQ(processing_unit_name(gpu_processing_unit_hpu), "HPU");
  // Out-of-range values fall back to the default.
  EXPECT_STREQ(processing_unit_name((enum gpu_processing_unit)gpu_processing_unit_count), "GPU");
}

TEST(InterfaceOptions, PanelVisibilityConfigPreservesMetrics) {
  char config_path[] = "interface-visibility-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);
  struct gpu_info gpu = {};
  LIST_HEAD(devices);
  list_add_tail(&gpu.list, &devices);
  nvtop_interface_option options = {};
  alloc_interface_options_internals(config_path, 1, &devices, &options);
  ASSERT_TRUE(load_interface_options_from_config_file(1, &options));
  EXPECT_FALSE(options.hide_device_headers);
  EXPECT_FALSE(options.hide_plots);
  EXPECT_FALSE(options.hide_processes_list);
  options.process_fields_displayed = process_default_displayed_field();

  for (unsigned mask = 0; mask < 8; ++mask) {
    options.hide_device_headers = mask & 1;
    options.hide_plots = mask & 2;
    options.hide_processes_list = mask & 4;
    options.gpu_specific_opts[0].to_draw = plot_default_draw_info();
    ASSERT_TRUE(save_interface_options_to_config_file(1, &options));
    options.hide_device_headers = !options.hide_device_headers;
    options.hide_plots = !options.hide_plots;
    options.hide_processes_list = !options.hide_processes_list;
    options.gpu_specific_opts[0].to_draw = 0;
    ASSERT_TRUE(load_interface_options_from_config_file(1, &options));
    EXPECT_EQ(options.hide_device_headers, bool(mask & 1));
    EXPECT_EQ(options.hide_plots, bool(mask & 2));
    EXPECT_EQ(options.hide_processes_list, bool(mask & 4));
    EXPECT_EQ(plot_remove_draw_info(plot_information_count, options.gpu_specific_opts[0].to_draw),
              plot_default_draw_info());
  }
  FILE *config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  fprintf(config, "[GeneralOption]\nHideDeviceHeaders = invalid\nHidePlots = invalid\n");
  fclose(config);
  ASSERT_TRUE(load_interface_options_from_config_file(1, &options));
  EXPECT_TRUE(options.hide_device_headers);
  EXPECT_TRUE(options.hide_plots);
  free(options.gpu_specific_opts);
  free(options.config_file_location);
  EXPECT_EQ(std::remove(config_path), 0);
}

TEST(InterfaceOptions, DynamicMemoryUnitsConfig) {
  char config_path[] = "interface-options-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);

  nvtop_interface_option options = {};
  options.config_file_location = config_path;
  options.sort_processes_by = process_memory;
  options.process_fields_displayed = process_default_displayed_field();
  options.dynamic_memory_units = true;

  ASSERT_TRUE(save_interface_options_to_config_file(0, &options));
  options.dynamic_memory_units = false;
  ASSERT_TRUE(load_interface_options_from_config_file(0, &options));
  EXPECT_TRUE(options.dynamic_memory_units);

  EXPECT_EQ(std::remove(config_path), 0);
}

TEST(InterfaceOptions, GraphStyleNames) {
  char config_path[] = "interface-graph-style-names-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);

  nvtop_interface_option options = {};
  options.config_file_location = config_path;
  const struct {
    const char *name;
    enum nvtop_plot_style style;
  } names[] = {{"legacy", nvtop_plot_style_line}, {"fine", nvtop_plot_style_braille}};
  for (const auto &entry : names) {
    FILE *config = fopen(config_path, "w");
    ASSERT_NE(config, nullptr);
    fprintf(config, "[ChartOption]\nGraphStyle = %s\n", entry.name);
    fclose(config);
    options.plot_style = entry.style == nvtop_plot_style_line ? nvtop_plot_style_braille : nvtop_plot_style_line;
    ASSERT_TRUE(load_interface_options_from_config_file(0, &options));
    EXPECT_EQ(options.plot_style, entry.style) << entry.name;
  }

  EXPECT_EQ(std::remove(config_path), 0);
}

TEST(InterfaceOptions, GraphStyleConfig) {
  char config_path[] = "interface-graph-style-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);

  nvtop_interface_option options = {};
  options.config_file_location = config_path;
  options.sort_processes_by = process_memory;
  options.process_fields_displayed = process_default_displayed_field();
  options.plot_style = nvtop_plot_style_line;

  ASSERT_TRUE(save_interface_options_to_config_file(0, &options));
  options.plot_style = nvtop_plot_style_braille;
  ASSERT_TRUE(load_interface_options_from_config_file(0, &options));
  EXPECT_EQ(options.plot_style, nvtop_plot_style_line);

  EXPECT_EQ(std::remove(config_path), 0);
}

TEST(InterfaceOptions, MeterStyleConfig) {
  char config_path[] = "interface-meter-style-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);

  nvtop_interface_option options = {};
  options.config_file_location = config_path;
  options.sort_processes_by = process_memory;
  options.process_fields_displayed = process_default_displayed_field();
  options.meter_style = nvtop_meter_style_legacy;

  ASSERT_TRUE(save_interface_options_to_config_file(0, &options));
  options.meter_style = nvtop_meter_style_graphical;
  ASSERT_TRUE(load_interface_options_from_config_file(0, &options));
  EXPECT_EQ(options.meter_style, nvtop_meter_style_legacy);

  EXPECT_EQ(std::remove(config_path), 0);
}

TEST(InterfaceOptions, MeterLevelsAndEffectiveLoadConfig) {
  char config_path[] = "interface-meter-levels-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);

  nvtop_interface_option options = {};
  options.config_file_location = config_path;
  options.sort_processes_by = process_memory;
  options.process_fields_displayed = process_default_displayed_field();
  options.meter_levels = {.yellow = false, .red = true, .yellow_from = 35, .red_from = 100};
  options.meter_effective_load = false;

  ASSERT_TRUE(save_interface_options_to_config_file(0, &options));
  options.meter_levels = {.yellow = true, .red = false, .yellow_from = 75, .red_from = 90};
  options.meter_effective_load = true;
  ASSERT_TRUE(load_interface_options_from_config_file(0, &options));
  EXPECT_FALSE(options.meter_effective_load);
  EXPECT_FALSE(options.meter_levels.yellow);
  EXPECT_TRUE(options.meter_levels.red);
  EXPECT_EQ(options.meter_levels.yellow_from, 35u);
  EXPECT_EQ(options.meter_levels.red_from, 100u);

  // Levels that are not percentages keep the current ones.
  FILE *config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  fprintf(config, "[HeaderOption]\nMeterYellowFrom = 101\nMeterRedFrom = 50%%\nMeterYellow = maybe\n");
  fclose(config);
  ASSERT_TRUE(load_interface_options_from_config_file(0, &options));
  EXPECT_FALSE(options.meter_levels.yellow);
  EXPECT_EQ(options.meter_levels.yellow_from, 35u);
  EXPECT_EQ(options.meter_levels.red_from, 100u);

  EXPECT_EQ(std::remove(config_path), 0);
}

TEST(InterfaceOptions, InvalidGraphStyleConfigKeepsCurrent) {
  char config_path[] = "interface-invalid-graph-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);

  FILE *config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  fprintf(config, "[ChartOption]\nGraphStyle = garbage\n");
  fclose(config);

  nvtop_interface_option options = {};
  options.config_file_location = config_path;
  options.plot_style = nvtop_plot_style_braille;

  ASSERT_TRUE(load_interface_options_from_config_file(0, &options));
  EXPECT_EQ(options.plot_style, nvtop_plot_style_braille);

  EXPECT_EQ(std::remove(config_path), 0);
}

TEST(InterfaceOptions, InvalidMeterStyleConfigKeepsCurrent) {
  char config_path[] = "interface-invalid-meter-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);

  FILE *config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  fprintf(config, "[HeaderOption]\nMeterStyle = garbage\n");
  fclose(config);

  nvtop_interface_option options = {};
  options.config_file_location = config_path;
  options.meter_style = nvtop_meter_style_graphical;

  ASSERT_TRUE(load_interface_options_from_config_file(0, &options));
  EXPECT_EQ(options.meter_style, nvtop_meter_style_graphical);

  EXPECT_EQ(std::remove(config_path), 0);
}

TEST(InterfaceOptions, UnmonitoredGpusDropStaleProcesses) {
  // An unmonitored GPU is no longer refreshed, so its process entries would
  // otherwise keep pointers to process-cache strings freed by later refreshes.
  // They must be dropped when monitoring is disabled.
  struct gpu_info monitored = {};
  struct gpu_info unmonitored = {};
  monitored.processes_count = 3;
  unmonitored.processes_count = 2;

  LIST_HEAD(monitored_gpus);
  LIST_HEAD(non_monitored_gpus);
  list_add_tail(&monitored.list, &monitored_gpus);
  list_add_tail(&unmonitored.list, &non_monitored_gpus);

  nvtop_interface_option options = {};
  options.gpu_specific_opts = static_cast<nvtop_interface_gpu_opts *>(calloc(2, sizeof(*options.gpu_specific_opts)));
  ASSERT_NE(options.gpu_specific_opts, nullptr);
  options.gpu_specific_opts[0].doNotMonitor = false;
  options.gpu_specific_opts[1].doNotMonitor = true;

  EXPECT_EQ(interface_check_and_fix_monitored_gpus(2, &monitored_gpus, &non_monitored_gpus, &options), 1u);
  EXPECT_EQ(monitored.processes_count, 3u);
  EXPECT_EQ(unmonitored.processes_count, 0u);

  // Re-monitoring must not resurrect the dropped entries before the next refresh.
  options.gpu_specific_opts[1].doNotMonitor = false;
  EXPECT_EQ(interface_check_and_fix_monitored_gpus(2, &monitored_gpus, &non_monitored_gpus, &options), 2u);
  EXPECT_EQ(unmonitored.processes_count, 0u);

  free(options.gpu_specific_opts);
}

namespace {

// Builds the gpu_specific_opts of the given devices, the first num_monitored
// being the monitored ones, and returns their SR-IOV root numbers.
std::vector<int> sriov_roots(std::vector<struct gpu_info> &gpus, unsigned num_monitored, bool *has_monitored_vf) {
  std::vector<nvtop_interface_gpu_opts> opts(gpus.size());
  for (size_t i = 0; i < gpus.size(); ++i) {
    opts[i].linkedGpu = &gpus[i];
    opts[i].doNotMonitor = i >= num_monitored;
  }
  std::vector<int> roots(gpus.size());
  *has_monitored_vf = interface_compute_sriov_roots(gpus.size(), num_monitored, opts.data(), roots.data());
  return roots;
}

struct gpu_info sriov_device(const char *pdev, bool pf, unsigned vf_index = 0, const char *pf_pdev = "") {
  struct gpu_info gpu {};
  snprintf(gpu.pdev, sizeof(gpu.pdev), "%s", pdev);
  gpu.sriov_pf = pf;
  gpu.sriov_vf = vf_index > 0;
  gpu.sriov_vf_index = vf_index;
  snprintf(gpu.sriov_pf_pdev, sizeof(gpu.sriov_pf_pdev), "%s", pf_pdev);
  return gpu;
}

} // namespace

TEST(InterfaceSriov, MonitoredVfsPointToTheirPf) {
  std::vector<struct gpu_info> gpus = {
      sriov_device("0000:01:00.0", false),                    // regular GPU
      sriov_device("0000:03:00.0", true),                     // PF
      sriov_device("0000:03:00.1", false, 1, "0000:03:00.0"), // its VF1
      sriov_device("0000:03:00.3", false, 3, "0000:03:00.0"), // its VF3
  };
  bool has_vf;
  EXPECT_EQ(sriov_roots(gpus, 4, &has_vf), (std::vector<int>{0, 1, 1, 1}));
  EXPECT_TRUE(has_vf);
}

TEST(InterfaceSriov, UnmonitoredPfsGetNegativeNumbersInPciOrder) {
  std::vector<struct gpu_info> gpus = {
      sriov_device("0000:01:00.0", false),                    // monitored regular GPU
      sriov_device("0000:04:00.1", false, 1, "0000:04:00.0"), // monitored VF of the second PF
      sriov_device("0000:03:00.2", false, 2, "0000:03:00.0"), // monitored VF of the first PF
      sriov_device("0000:04:00.0", true),                     // second PF, not monitored
      sriov_device("0000:03:00.0", true),                     // first PF, not monitored
      sriov_device("0000:03:00.1", false, 1, "0000:03:00.0"), // VF of the first PF, not monitored
      sriov_device("0000:05:00.0", false),                    // regular GPU, not monitored
  };
  bool has_vf;
  EXPECT_EQ(sriov_roots(gpus, 3, &has_vf), (std::vector<int>{0, -2, -1, -2, -1, -1, SRIOV_ROOT_NONE}));
  EXPECT_TRUE(has_vf);
}

TEST(InterfaceSriov, OnlyUnmonitoredVfs) {
  std::vector<struct gpu_info> gpus = {
      sriov_device("0000:03:00.0", true),                     // monitored PF
      sriov_device("0000:03:00.1", false, 1, "0000:03:00.0"), // its VF, not monitored
  };
  bool has_vf;
  EXPECT_EQ(sriov_roots(gpus, 1, &has_vf), (std::vector<int>{0, 0}));
  EXPECT_FALSE(has_vf);
}

TEST(InterfaceSriov, VfWithoutItsPfInTheDeviceList) {
  // e.g. the PF is bound to another driver: it is still numbered
  std::vector<struct gpu_info> gpus = {
      sriov_device("0000:03:00.1", false, 1, "0000:03:00.0"),
      sriov_device("0000:03:00.2", false, 2, "0000:03:00.0"),
  };
  bool has_vf;
  EXPECT_EQ(sriov_roots(gpus, 2, &has_vf), (std::vector<int>{-1, -1}));
  EXPECT_TRUE(has_vf);
}

#ifdef THOROUGH_TESTING

TEST(InterfaceLayout, CheckManyTermSize) {
  const std::array<unsigned, 8> dev_count_to_test = {0, 1, 2, 3, 6, 16, 32, 64};
  const std::map<unsigned, unsigned> extra_increment = {{0, 0}, {1, 0},  {2, 0},  {3, 0},
                                                        {6, 4}, {16, 6}, {32, 8}, {64, 17}};
  for (unsigned dev_count : dev_count_to_test) {
    for (unsigned screen_rows = 1; screen_rows < 2048; screen_rows += 1 + extra_increment.at(dev_count)) {
      for (unsigned screen_cols = 1; screen_cols < 2048; screen_cols += 1 + extra_increment.at(dev_count)) {
        for (unsigned header_cols = 55; header_cols < 120; header_cols += 1 + extra_increment.at(dev_count)) {
          ASSERT_TRUE(test_with_terminal_size(dev_count, 3, header_cols, screen_rows, screen_cols))
              << "Problem found with " << dev_count << " devices, (" << 3 << ", header " << header_cols
              << "), terminal size (" << screen_rows << ", " << screen_cols << ")";
        }
      }
    }
  }
}

#endif // THOROUGH_TESTING
