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
#include <fstream>
#include <gtest/gtest.h>
#include <iostream>
#include <iterator>
#include <string>
#include <sys/stat.h>
#include <unistd.h>
#include <vector>

extern "C" {
#include "ini.h"
#include "nvtop/extract_gpuinfo_common.h"
#include "nvtop/interface.h"
#include "nvtop/interface_layout_selection.h"
#include "nvtop/interface_options.h"
#include "nvtop/pcie_utilization.h"
}

// Four plots, as an NPU shows by default
static plot_info_to_draw npu_default_draw_info(void) {
  plot_info_to_draw to_draw = plot_default_draw_info();
  to_draw = plot_add_draw_info(plot_hvx_util_rate, to_draw);
  return plot_add_draw_info(plot_hmx_util_rate, to_draw);
}

static std::ostream &operator<<(std::ostream &os, const struct window_position &win) {
  os << "Win (" << win.posX << ", " << win.posY << ")--(" << win.posX + win.sizeX << "," << win.posY + win.sizeY << ")";
  return os;
}

namespace {

// Returns true if the two windows overlap, false otherwise.
bool window_position_overlap(struct window_position &w1, struct window_position &w2) {
  if (!w1.sizeX || !w1.sizeY || !w2.sizeX || !w2.sizeY)
    return false;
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

namespace {

struct GroupedLayout {
  unsigned header_rows, header_cols;
  struct window_position screen, process, setup;
  std::vector<nvtop_interface_gpu_opts> options;
  std::vector<struct window_position> headers, plots;
  std::vector<unsigned> mapping;
  bool hide_processes = false;
  process_field_displayed process_fields = process_default_displayed_field();

  GroupedLayout(unsigned devices, unsigned rows, unsigned cols, unsigned header_rows = 3, unsigned header_cols = 55)
      : header_rows(header_rows), header_cols(header_cols), screen{0, 0, cols, rows},
        options(devices, nvtop_interface_gpu_opts{.to_draw = plot_default_draw_info()}), headers(devices),
        mapping(devices) {}

  void compute(bool grouped = true) {
    unsigned count = 0;
    plots.resize(MAX_CHARTS);
    auto layout = grouped ? compute_sizes_from_layout_grouped : compute_sizes_from_layout;
    layout(options.size(), header_rows, header_cols, screen.sizeY, screen.sizeX, options.data(), process_fields,
           headers.data(), &count, plots.data(), mapping.data(), &process, &setup, hide_processes);
    plots.resize(count);
  }

  void check(bool require_grouping = true) {
    std::vector<struct window_position> windows = headers;
    windows.insert(windows.end(), plots.begin(), plots.end());
    if (!window_is_empty(process)) {
      EXPECT_TRUE(check_window_inside(process, screen));
      windows.push_back(process);
    }
    EXPECT_TRUE(check_no_windows_overlap(windows));
    if (!window_is_empty(setup))
      EXPECT_TRUE(check_window_inside(setup, screen));

    std::vector<unsigned> metrics_per_plot(plots.size());
    unsigned devices_with_plots = 0;
    for (unsigned i = 0; i < options.size(); ++i) {
      EXPECT_EQ(headers[i].sizeY, header_rows);
      EXPECT_GE(headers[i].sizeX, header_cols);
      unsigned metrics = plot_count_draw_info(options[i].to_draw);
      if (!metrics) {
        EXPECT_EQ(mapping[i], UINT_MAX);
        continue;
      }
      devices_with_plots++;
      if (plots.empty())
        continue;
      ASSERT_LT(mapping[i], plots.size());
      metrics_per_plot[mapping[i]] += metrics;
      if (require_grouping) {
        const auto &plot = plots[mapping[i]];
        EXPECT_EQ(headers[i].posX, plot.posX);
        EXPECT_EQ(headers[i].sizeX, plot.sizeX);
        EXPECT_EQ(headers[i].posY + headers[i].sizeY, plot.posY);
        EXPECT_TRUE(check_window_inside(headers[i], screen));
      }
    }
    if (require_grouping)
      EXPECT_EQ(plots.size(), devices_with_plots);
    for (unsigned i = 0; i < plots.size(); ++i) {
      EXPECT_TRUE(check_window_inside(plots[i], screen));
      EXPECT_GE(plots[i].sizeY, 7u);
      EXPECT_GT(metrics_per_plot[i], 0u);
      EXPECT_LE(metrics_per_plot[i], MAX_LINES_PER_PLOT);
      unsigned frame_cols = 5;
      EXPECT_GE(plots[i].sizeX, frame_cols + 10 * metrics_per_plot[i]);
      ASSERT_GT(metrics_per_plot[i], 0u);
      EXPECT_EQ((plots[i].sizeX - frame_cols) % metrics_per_plot[i], 0u);
      EXPECT_TRUE(check_window_below(process, plots[i]));
    }
    if (hide_processes || !process_field_displayed_count(process_fields))
      EXPECT_TRUE(window_is_empty(process));
  }

  // Every header sits above its chart and overlaps it horizontally, as when
  // headers share a column above several charts.
  void check_headers_above_their_charts() {
    for (unsigned i = 0; i < options.size(); ++i) {
      if (mapping[i] == UINT_MAX)
        continue;
      ASSERT_LT(mapping[i], plots.size());
      const auto &plot = plots[mapping[i]];
      EXPECT_LE(headers[i].posY + headers[i].sizeY, plot.posY) << "GPU " << i;
      EXPECT_LT(headers[i].posX, plot.posX + plot.sizeX) << "GPU " << i;
      EXPECT_LT(plot.posX, headers[i].posX + headers[i].sizeX) << "GPU " << i;
    }
  }
};

} // namespace

TEST(InterfaceGroupedLayout, EachChartKeepsTicksInSmallTerminals) {
  for (bool grouped : {false, true}) {
    GroupedLayout layout(4, 7, 100, 0, 68);
    layout.hide_processes = true;
    layout.process_fields = 0;
    layout.compute(grouped);
    layout.check(false);
    ASSERT_EQ(layout.plots.size(), 4u);
    for (unsigned i = 0; i < layout.plots.size(); ++i) {
      EXPECT_EQ(layout.plots[i].posY, 0u);
      EXPECT_EQ(layout.plots[i].sizeY, 7u);
      EXPECT_EQ(layout.plots[i].sizeX, 25u);
      if (i)
        EXPECT_EQ(layout.plots[i].posX, layout.plots[i - 1].posX + layout.plots[i - 1].sizeX);
    }
  }
}

TEST(InterfaceGroupedLayout, StacksEachHeaderAboveItsPlot) {
  GroupedLayout layout(3, 52, 180);
  layout.compute();
  layout.check();
  for (unsigned i = 1; i < layout.headers.size(); ++i)
    EXPECT_TRUE(check_window_below(layout.headers[i], layout.plots[i - 1]));
}

TEST(InterfaceGroupedLayout, SharesRowsWhenHeightIsLimited) {
  GroupedLayout layout(4, 38, 180);
  layout.compute();
  layout.check();
  EXPECT_EQ(layout.headers[0].posY, layout.headers[1].posY);
  EXPECT_EQ(layout.plots[0].posY, layout.plots[1].posY);
  EXPECT_TRUE(check_window_below(layout.headers[2], layout.plots[0]));
  EXPECT_EQ(layout.headers[2].posY, layout.headers[3].posY);
  EXPECT_EQ(layout.plots[2].posY, layout.plots[3].posY);
}

TEST(InterfaceGroupedLayout, StackedHeadersShareAColumnAboveTheirCharts) {
  // Two headers per row only fit with 7-row charts. One band with two headers
  // stacked in each column gives every chart at least 11 rows.
  GroupedLayout layout(4, 30, 180);
  layout.compute();
  layout.check(false);
  layout.check_headers_above_their_charts();
  ASSERT_EQ(layout.plots.size(), 4u);
  for (unsigned i = 0; i < 4; ++i) {
    EXPECT_EQ(layout.headers[i].posX, i < 2 ? 0u : 90u);
    EXPECT_EQ(layout.headers[i].sizeX, 90u);
    EXPECT_EQ(layout.plots[i].posY, layout.plots[0].posY);
    EXPECT_GE(layout.plots[i].sizeY, 11u);
    // Charts keep the device order, each pair under its header column
    EXPECT_GE(layout.plots[i].posX, layout.headers[i].posX);
    EXPECT_LE(layout.plots[i].posX + layout.plots[i].sizeX, layout.headers[i].posX + layout.headers[i].sizeX);
    if (i)
      EXPECT_GT(layout.plots[i].posX, layout.plots[i - 1].posX);
  }
  // GPU 1 below GPU 0 and GPU 3 below GPU 2, separated by a blank row
  EXPECT_EQ(layout.headers[1].posY, layout.headers[0].posY + layout.headers[0].sizeY + 1);
  EXPECT_EQ(layout.headers[3].posY, layout.headers[1].posY);
  EXPECT_EQ(layout.headers[2].posY, layout.headers[0].posY);
  EXPECT_EQ(layout.plots[0].posY, layout.headers[1].posY + layout.headers[1].sizeY);
}

TEST(InterfaceGroupedLayout, FitsMoreThanTwoPlotsPerRow) {
  GroupedLayout layout(6, 38, 240);
  layout.compute();
  layout.check();
  for (unsigned i = 0; i < 3; ++i) {
    EXPECT_EQ(layout.headers[i].posY, layout.headers[0].posY);
    EXPECT_EQ(layout.plots[i].posY, layout.plots[0].posY);
  }
  EXPECT_TRUE(check_window_below(layout.headers[3], layout.plots[0]));
}

TEST(InterfaceGroupedLayout, BalancesUnevenRows) {
  GroupedLayout layout(5, 38, 230);
  layout.compute();
  layout.check();
  EXPECT_EQ(layout.headers[0].posY, layout.headers[2].posY);
  EXPECT_TRUE(check_window_below(layout.headers[3], layout.plots[2]));
  EXPECT_EQ(layout.headers[3].posY, layout.headers[4].posY);
}

TEST(InterfaceGroupedLayout, RoundedPlotsStillFitTheirHeaders) {
  GroupedLayout layout(2, 16, 114, 3, 56);
  layout.compute();
  layout.check();
  EXPECT_EQ(layout.headers[0].sizeX, 57u);
  EXPECT_EQ(layout.headers[1].sizeX, 57u);
}

TEST(InterfaceGroupedLayout, MinimumChartWidthCanExceedHeaderWidth) {
  GroupedLayout layout(2, 16, 90, 3, 15);
  for (auto &option : layout.options)
    option.to_draw = npu_default_draw_info();
  layout.compute();
  layout.check();
  for (const auto &plot : layout.plots)
    EXPECT_EQ(plot.sizeX, 45u);
}

TEST(InterfaceGroupedLayout, DisabledChartsDoNotShiftDeviceMapping) {
  GroupedLayout layout(4, 30, 180);
  layout.options[0].to_draw = 0;
  layout.options[2].to_draw = 0;
  layout.compute();
  layout.check(false);
  layout.check_headers_above_their_charts();
  EXPECT_EQ(layout.plots.size(), 2u);
  EXPECT_EQ(layout.mapping[1], 0u);
  EXPECT_EQ(layout.mapping[3], 1u);
}

TEST(InterfaceGroupedLayout, MixedMetricCountsKeepHeadersAligned) {
  // Wide enough for the four-metric chart below its own header to keep 18
  // history columns per line: sharing the width by line gives no more.
  GroupedLayout layout(4, 16, 320);
  for (unsigned i = 0; i < layout.options.size(); ++i) {
    layout.options[i].to_draw = 0;
    for (unsigned metric = 0; metric <= i; ++metric)
      layout.options[i].to_draw = plot_add_draw_info((enum plot_information)metric, layout.options[i].to_draw);
  }
  layout.compute();
  layout.check();
  for (const auto &header : layout.headers)
    EXPECT_EQ(header.posY, 0u);
}

TEST(InterfaceGroupedLayout, DisabledChartsKeepHeadersAndProcesses) {
  GroupedLayout layout(3, 26, 120, 5);
  for (auto &option : layout.options)
    option.to_draw = 0;
  layout.compute();
  layout.check(false);
  EXPECT_TRUE(layout.plots.empty());
  EXPECT_FALSE(window_is_empty(layout.process));
  for (const auto &header : layout.headers)
    EXPECT_TRUE(check_window_below(layout.process, header));
}

TEST(InterfaceGroupedLayout, TinyTerminalsDoNotAllocateChartsOrProcesses) {
  GroupedLayout layout(3, 4, 120, 5);
  layout.compute();
  layout.check(false);
  EXPECT_TRUE(layout.plots.empty());
  EXPECT_TRUE(window_is_empty(layout.process));
}

TEST(InterfaceGroupedLayout, PrefersSideBySideOverShortStackedCharts) {
  // Stacking four devices fits 60 rows only with 8 or 9 row charts, while two
  // columns give each chart about 20 rows.
  GroupedLayout layout(4, 59, 200);
  layout.compute();
  layout.check();
  EXPECT_EQ(layout.headers[0].posY, layout.headers[1].posY);
  for (const auto &plot : layout.plots)
    EXPECT_GE(plot.sizeY, 11u);
  // When only one header fits across, stacking the four devices one below
  // the other gives short charts again: two bands each stack two headers
  // above two charts instead.
  GroupedLayout narrow(4, 59, 100);
  narrow.compute();
  narrow.check(false);
  narrow.check_headers_above_their_charts();
  ASSERT_EQ(narrow.plots.size(), 4u);
  for (unsigned band = 0; band < 2; ++band) {
    unsigned first = 2 * band;
    EXPECT_EQ(narrow.headers[first].posX, narrow.headers[first + 1].posX);
    EXPECT_TRUE(check_window_below(narrow.headers[first + 1], narrow.headers[first]));
    EXPECT_EQ(narrow.plots[first].posY, narrow.plots[first + 1].posY);
    EXPECT_LT(narrow.plots[first].posX, narrow.plots[first + 1].posX);
    EXPECT_GE(narrow.plots[first].sizeY, 11u);
  }
  EXPECT_TRUE(check_window_below(narrow.headers[2], narrow.plots[0]));
}

TEST(InterfaceGroupedLayout, HiddenProcessesAllowMoreVerticalGroups) {
  GroupedLayout layout(2, 28, 120);
  layout.compute();
  layout.check();
  EXPECT_EQ(layout.headers[0].posY, layout.headers[1].posY);
  layout.hide_processes = true;
  layout.compute();
  layout.check();
  EXPECT_TRUE(check_window_below(layout.headers[1], layout.plots[0]));
}

TEST(InterfaceGroupedLayout, NoProcessFieldsGivesChartsFullHeight) {
  GroupedLayout layout(1, 80, 120);
  layout.process_fields = 0;
  layout.compute();
  layout.check();
  ASSERT_EQ(layout.plots.size(), 1u);
  EXPECT_EQ(layout.plots[0].posY + layout.plots[0].sizeY, layout.screen.sizeY);
}

TEST(InterfaceGroupedLayout, ExtraInfoRowsStayAboveTheirCharts) {
  // Base header, dynamic info, dynamic plus one static row, and larger grids.
  for (unsigned header_rows : {3u, 4u, 5u, 6u, 9u}) {
    SCOPED_TRACE(header_rows);
    GroupedLayout layout(4, 60, 240, header_rows, 78);
    layout.compute();
    layout.check();
  }
}

TEST(InterfaceGroupedLayout, ResizingRecomputesColumnsAndHeaderHeight) {
  GroupedLayout layout(4, 70, 180);
  layout.compute();
  layout.check();
  EXPECT_TRUE(check_window_below(layout.headers[1], layout.plots[0]));
  layout.screen.sizeY = 43;
  layout.header_rows = 5;
  layout.compute();
  layout.check();
  EXPECT_EQ(layout.headers[0].posY, layout.headers[1].posY);
  layout.screen.sizeY = 80;
  layout.compute();
  layout.check();
  EXPECT_TRUE(check_window_below(layout.headers[1], layout.plots[0]));
}

TEST(InterfaceGroupedLayout, CompactFallbackPreservesMergedCharts) {
  GroupedLayout grouped(8, 26, 189, 3, 78);
  GroupedLayout original = grouped;
  grouped.compute();
  original.compute(false);
  grouped.check(false);
  ASSERT_EQ(grouped.plots.size(), 5u);
  EXPECT_EQ(grouped.mapping, original.mapping);
  ASSERT_EQ(grouped.plots.size(), original.plots.size());
  for (unsigned i = 0; i < grouped.plots.size(); ++i) {
    EXPECT_EQ(grouped.plots[i].posX, original.plots[i].posX);
    EXPECT_EQ(grouped.plots[i].posY, original.plots[i].posY);
    EXPECT_EQ(grouped.plots[i].sizeX, original.plots[i].sizeX);
    EXPECT_EQ(grouped.plots[i].sizeY, original.plots[i].sizeY);
  }
}

TEST(InterfaceGroupedLayout, CompactHeadersFollowSingleRowPlotOrder) {
  // Reproduce the 30x136 preview report (one row belongs to the shortcuts).
  // One header above each chart fits only with 7-row charts, so two header
  // columns each stack two headers above two narrow charts. With one metric,
  // those still keep the most history columns per line asked for; two
  // metrics would prefer two bands of wider charts.
  for (unsigned extra_rows = 0; extra_rows <= 3; ++extra_rows) {
    SCOPED_TRACE(extra_rows);
    GroupedLayout grouped(4, 29 + 2 * extra_rows, 136, 3 + extra_rows, 68);
    for (auto &option : grouped.options)
      option.to_draw = 1;
    GroupedLayout original = grouped;
    grouped.compute();
    original.compute(false);
    grouped.check(false);
    ASSERT_EQ(grouped.plots.size(), 4u);
    EXPECT_EQ(grouped.mapping, original.mapping);
    for (unsigned i = 0; i < 4; ++i) {
      EXPECT_EQ(grouped.headers[i].posX, original.headers[i / 2].posX);
      EXPECT_EQ(grouped.headers[i].posY, original.headers[i % 2 ? 2 : 0].posY);
      EXPECT_EQ(grouped.headers[i].posX, i < 2 ? 0u : 68u);
      EXPECT_EQ(grouped.headers[i].posY, (i % 2) * (4 + extra_rows));
      EXPECT_EQ(grouped.headers[i].sizeX, 68u);
      EXPECT_EQ(grouped.headers[i].sizeY, 3 + extra_rows);
      EXPECT_EQ(grouped.plots[i].posX, original.plots[i].posX);
      EXPECT_EQ(grouped.plots[i].posY, original.plots[i].posY);
      EXPECT_EQ(grouped.plots[i].sizeX, original.plots[i].sizeX);
      EXPECT_EQ(grouped.plots[i].sizeY, original.plots[i].sizeY);
      EXPECT_TRUE(check_window_inside(grouped.headers[i], grouped.screen));
    }
    // The original layout retains its familiar row order: 0,1 above 2,3.
    EXPECT_EQ(original.headers[0].posY, original.headers[1].posY);
    EXPECT_EQ(original.headers[2].posY, original.headers[3].posY);
    EXPECT_EQ(grouped.process.posY, original.process.posY);
    EXPECT_EQ(grouped.process.sizeY, original.process.sizeY);
  }
}

TEST(InterfaceGroupedLayout, HeaderColumnsHandleUnevenStacksAndDisabledCharts) {
  GroupedLayout grouped(5, 29, 155, 3, 68);
  grouped.options[1].to_draw = 0;
  grouped.compute();
  grouped.check(false);
  grouped.check_headers_above_their_charts();
  ASSERT_EQ(grouped.plots.size(), 4u);
  EXPECT_EQ(grouped.mapping[1], UINT_MAX);
  // The GPU without a chart stays in device order, stacked between GPU 0 and
  // GPU 2 above their charts. GPU 3 and GPU 4 share the other column.
  for (unsigned i = 0; i < 5; ++i) {
    EXPECT_EQ(grouped.headers[i].posX, i < 3 ? 0u : grouped.headers[3].posX);
    EXPECT_TRUE(check_window_inside(grouped.headers[i], grouped.screen));
  }
  EXPECT_GT(grouped.headers[3].posX, 0u);
  EXPECT_TRUE(check_window_below(grouped.headers[1], grouped.headers[0]));
  EXPECT_TRUE(check_window_below(grouped.headers[2], grouped.headers[1]));
  EXPECT_TRUE(check_window_below(grouped.headers[4], grouped.headers[3]));
  EXPECT_EQ(grouped.headers[3].posY, grouped.headers[0].posY);
  for (unsigned i = 1; i < 4; ++i)
    EXPECT_EQ(grouped.plots[i].posY, grouped.plots[0].posY);
}

TEST(InterfaceGroupedLayout, HeaderColumnsWorkAcrossThreeColumnsAndMultiplePlotRows) {
  // Six GPUs use three header columns, each stacking two headers above two
  // charts, in one plot row: with one metric, those charts still keep the
  // most history columns per line asked for.
  GroupedLayout six(6, 29, 204, 3, 68);
  for (auto &option : six.options)
    option.to_draw = 1;
  GroupedLayout original = six;
  six.compute();
  original.compute(false);
  six.check(false);
  six.check_headers_above_their_charts();
  ASSERT_EQ(six.plots.size(), 6u);
  const unsigned three_column_slots[] = {0, 3, 1, 4, 2, 5};
  for (unsigned i = 0; i < 6; ++i) {
    const auto &slot = original.headers[three_column_slots[i]];
    EXPECT_EQ(six.headers[i].posX, slot.posX);
    EXPECT_EQ(six.headers[i].posY, slot.posY);
    EXPECT_TRUE(check_window_inside(six.headers[i], six.screen));
  }
  EXPECT_EQ(six.plots.front().posY, six.plots.back().posY);

  // Four GPUs with four metrics each: a 68-column header fits above each
  // 65-column chart, two per plot row.
  GroupedLayout four(4, 39, 136, 3, 68);
  for (auto &option : four.options)
    option.to_draw = npu_default_draw_info();
  four.compute();
  four.check(false);
  four.check_headers_above_their_charts();
  for (unsigned i = 0; i < 4; ++i) {
    EXPECT_EQ(four.headers[i].posX, four.plots[i].posX);
    EXPECT_EQ(four.headers[i].posY + four.headers[i].sizeY, four.plots[i].posY);
  }
  EXPECT_EQ(four.headers[0].posY, four.headers[1].posY);
  EXPECT_NE(four.plots.front().posY, four.plots.back().posY);
  for (const auto &plot : four.plots)
    EXPECT_GE(plot.sizeY, 11u);
}

TEST(InterfaceGroupedLayout, TerminalSizesDoNotOverlapOrMisplaceWindows) {
  for (unsigned devices : {0u, 1u, 2u, 3u, 6u, 16u, 32u, 64u}) {
    for (unsigned rows : {1u, 4u, 10u, 16u, 20u, 26u, 40u, 80u, 160u}) {
      for (unsigned cols : {1u, 25u, 55u, 79u, 110u, 120u, 189u, 240u, 512u, 1760u}) {
        for (unsigned header_rows : {3u, 4u, 5u, 9u}) {
          for (bool hide_processes : {false, true}) {
            SCOPED_TRACE(::testing::Message()
                         << devices << " devices, terminal " << rows << "x" << cols << ", header rows " << header_rows
                         << ", hide processes " << hide_processes);
            for (unsigned mode = 0; mode < 3; ++mode) {
              SCOPED_TRACE(mode);
              GroupedLayout layout(devices, rows, cols, header_rows);
              layout.hide_processes = hide_processes;
              for (unsigned i = 0; i < devices; ++i) {
                if (mode == 1 && i % 3 == 1) // Mix disabled and enabled charts.
                  layout.options[i].to_draw = 0;
                if (mode == 2) // Include completely disabled charts.
                  layout.options[i].to_draw = 0;
              }
              layout.compute();
              layout.check(false);
              ASSERT_FALSE(::testing::Test::HasFailure());
            }
          }
        }
      }
    }
  }
}

TEST(InterfaceGroupedLayout, CompactPlotRowsHaveTheirOwnHeaderBlocks) {
  for (unsigned extra_rows = 0; extra_rows <= 3; ++extra_rows) {
    SCOPED_TRACE(extra_rows);
    // The user's 52x83 preview, excluding its shortcut row. Only one header
    // fits across the screen, but each plot row can hold two charts.
    GroupedLayout grouped(4, 51 + 4 * extra_rows, 83, 3 + extra_rows, 68);
    GroupedLayout original = grouped;
    grouped.compute();
    original.compute(false);
    grouped.check(false);
    ASSERT_EQ(grouped.plots.size(), 4u);
    EXPECT_EQ(grouped.mapping, original.mapping);
    EXPECT_EQ(grouped.headers[0].posY, 0u);
    EXPECT_EQ(grouped.headers[1].posY, 4 + extra_rows);
    EXPECT_EQ(grouped.plots[0].posY, grouped.headers[1].posY + grouped.headers[1].sizeY);
    EXPECT_EQ(grouped.plots[1].posY, grouped.plots[0].posY);
    EXPECT_EQ(grouped.headers[2].posY, grouped.plots[0].posY + grouped.plots[0].sizeY + 1);
    EXPECT_EQ(grouped.headers[3].posY, grouped.headers[2].posY + grouped.headers[2].sizeY + 1);
    EXPECT_EQ(grouped.plots[2].posY, grouped.headers[3].posY + grouped.headers[3].sizeY);
    EXPECT_EQ(grouped.plots[3].posY, grouped.plots[2].posY);
    EXPECT_EQ(grouped.setup.posY, grouped.plots[0].posY);
    EXPECT_EQ(grouped.process.posY, original.process.posY);
    EXPECT_EQ(grouped.process.sizeY, original.process.sizeY);
    for (unsigned i = 0; i < 4; ++i) {
      EXPECT_EQ(grouped.plots[i].posX, original.plots[i].posX);
      EXPECT_EQ(grouped.plots[i].sizeX, original.plots[i].sizeX);
      EXPECT_EQ(grouped.plots[i].sizeY, original.plots[i].sizeY);
      EXPECT_TRUE(check_window_inside(grouped.headers[i], grouped.screen));
    }
  }
}

TEST(InterfaceGroupedLayout, CompactHeaderBlocksHandleMergedAndDisabledCharts) {
  GroupedLayout grouped(8, 60, 95, 3, 68);
  grouped.options[1].to_draw = 0;
  grouped.compute();
  grouped.check(false);
  ASSERT_GT(grouped.plots.size(), 1u);
  ASSERT_LT(grouped.plots.size(), 7u);
  EXPECT_EQ(grouped.mapping[1], UINT_MAX);
  EXPECT_NE(grouped.plots.front().posY, grouped.plots.back().posY);
  for (unsigned i = 0; i < 8; ++i) {
    EXPECT_TRUE(check_window_inside(grouped.headers[i], grouped.screen));
    if (i == 1)
      continue;
    const auto &plot = grouped.plots[grouped.mapping[i]];
    EXPECT_TRUE(check_window_below(plot, grouped.headers[i]));
    for (const auto &earlier_plot : grouped.plots) {
      if (earlier_plot.posY < plot.posY)
        EXPECT_TRUE(check_window_below(grouped.headers[i], earlier_plot));
    }
  }
}

TEST(InterfaceLayout, BalancedPlotsKeepDeviceOrderAndWidths) {
  // Balancing the plot rows used to move a plot to the next row past the plots
  // following it, and the positions, stored in row order, then went to other
  // devices: GPU 6 got a 17-column chart for its four metrics.
  GroupedLayout original(12, 43, 186, 3, 68);
  const unsigned counts[] = {1, 2, 2, 1, 4, 1, 4, 4, 1, 4, 2, 1};
  for (unsigned i = 0; i < 12; ++i)
    original.options[i].to_draw = (1 << counts[i]) - 1;
  original.compute(false);
  original.check(false);
  ASSERT_EQ(original.plots.size(), 12u);
  for (unsigned i = 1; i < 12; ++i) {
    const auto &previous = original.plots[i - 1], &plot = original.plots[i];
    EXPECT_TRUE(plot.posY > previous.posY || (plot.posY == previous.posY && plot.posX > previous.posX)) << i;
  }
}

namespace {

bool same_window(const struct window_position &first, const struct window_position &second) {
  return first.posX == second.posX && first.posY == second.posY && first.sizeX == second.sizeX &&
         first.sizeY == second.sizeY;
}

void set_metric_counts(GroupedLayout &layout, std::initializer_list<unsigned> counts) {
  unsigned i = 0;
  for (unsigned count : counts)
    layout.options[i++].to_draw = (1 << count) - 1;
}

} // namespace

TEST(InterfaceGroupedLayout, MergedChartsDoNotDrawDevicesWithoutCharts) {
  // GPU 0 and GPU 4 share a chart: the three GPUs between them have none,
  // keep their headers there, and must not be counted in the chart.
  GroupedLayout layout(6, 36, 80, 3, 68);
  set_metric_counts(layout, {2, 0, 0, 0, 2, 3});
  layout.compute();
  layout.check(false);
  layout.check_headers_above_their_charts();
  for (unsigned i : {1u, 2u, 3u})
    EXPECT_EQ(layout.mapping[i], UINT_MAX);
}

TEST(InterfaceGroupedLayout, TrailingDeviceWithoutChartFollowsTheLastChart) {
  // The 50x86 preview report, excluding its shortcut row. GPU 3 has no chart:
  // its header comes after the chart of GPU 2 rather than stacked above it.
  GroupedLayout layout(4, 49, 86, 3, 68);
  set_metric_counts(layout, {2, 3, 1, 0});
  layout.compute();
  layout.check(false);
  layout.check_headers_above_their_charts();
  ASSERT_EQ(layout.plots.size(), 3u);
  EXPECT_EQ(layout.mapping[3], UINT_MAX);
  EXPECT_TRUE(check_window_below(layout.headers[3], layout.plots[2]));
}

TEST(InterfaceGroupedLayout, DeviceWithoutChartLeavesNoEmptyChartSpace) {
  // The 52x138 preview report, excluding its shortcut row. GPU 1 has no
  // chart: rather than an empty space beside the chart of GPU 0, that chart
  // takes the whole width and GPU 1 follows it.
  GroupedLayout layout(4, 51, 138, 3, 68);
  set_metric_counts(layout, {2, 0, 2, 2});
  layout.compute();
  layout.check(false);
  layout.check_headers_above_their_charts();
  ASSERT_EQ(layout.plots.size(), 3u);
  EXPECT_EQ(layout.mapping[1], UINT_MAX);
  EXPECT_GE(layout.plots[0].sizeX, 137u);
  EXPECT_TRUE(check_window_below(layout.headers[1], layout.plots[0]));
  EXPECT_TRUE(check_window_below(layout.headers[2], layout.headers[1]));
  for (const auto &plot : layout.plots)
    EXPECT_GE(plot.sizeY, 11u);
}

TEST(InterfaceGroupedLayout, HeaderOnlyBandsUseTheColumnsOfTheirNeighbor) {
  // The 44x210 preview report, excluding its shortcut row. GPU 1 has no chart
  // and gets a band of its own: its header takes the column of GPU 2 below
  // it, so its meters line up with the headers there, rather than the whole
  // width.
  GroupedLayout layout(4, 43, 210, 3, 68);
  set_metric_counts(layout, {2, 0, 2, 2});
  layout.compute();
  layout.check(false);
  layout.check_headers_above_their_charts();
  EXPECT_EQ(layout.headers[1].posX, layout.headers[2].posX);
  EXPECT_EQ(layout.headers[1].sizeX, layout.headers[2].sizeX);
  EXPECT_LT(layout.headers[2].sizeX, layout.screen.sizeX);
  EXPECT_TRUE(check_window_below(layout.headers[2], layout.headers[1]));

  // A header-only band after the last chart takes the columns of the band
  // above it instead.
  GroupedLayout trailing(4, 49, 86, 3, 68);
  set_metric_counts(trailing, {2, 3, 1, 0});
  trailing.compute();
  trailing.check(false);
  EXPECT_EQ(trailing.headers[3].posX, trailing.headers[2].posX);
  EXPECT_EQ(trailing.headers[3].sizeX, trailing.headers[2].sizeX);
}

TEST(InterfaceGroupedLayout, CenteredHeadersStayAboveTheirCharts) {
  // Uneven chart widths: no header may end up in a column beside its chart.
  GroupedLayout layout(8, 36, 313, 5, 68);
  set_metric_counts(layout, {2, 1, 1, 2, 1, 1, 3, 4});
  layout.compute();
  layout.check(false);
  layout.check_headers_above_their_charts();
}

TEST(InterfaceGroupedLayout, ChartsAreNotMergedBeyondTheCompactLayout) {
  GroupedLayout grouped(12, 43, 186, 3, 68);
  set_metric_counts(grouped, {1, 2, 2, 1, 4, 1, 4, 4, 1, 4, 2, 1});
  GroupedLayout original = grouped;
  grouped.compute();
  original.compute(false);
  grouped.check(false);
  EXPECT_EQ(original.plots.size(), 12u);
  EXPECT_EQ(grouped.plots.size(), original.plots.size());
}

TEST(InterfaceGroupedLayout, MixedMetricCountsKeepChartsAndHeaders) {
  // Uneven metric counts give uneven chart widths, which drive the band
  // placement and the merges. Bands keep every header above its own chart;
  // only the compact fallback may not.
  unsigned seed = 12345;
  auto next = [&seed](unsigned range) {
    seed = seed * 1103515245u + 12345u;
    return (seed >> 16) % range;
  };
  for (unsigned iteration = 0; iteration < 20000; ++iteration) {
    unsigned devices = 1 + next(16), rows = 8 + next(90), cols = 30 + next(330);
    unsigned header_rows = 3 + next(4), header_cols = 55 + next(30);
    GroupedLayout grouped(devices, rows, cols, header_rows, header_cols);
    grouped.hide_processes = next(3) == 0;
    for (auto &option : grouped.options)
      option.to_draw = (1 << next(5)) - 1;
    SCOPED_TRACE(::testing::Message() << devices << " devices, terminal " << rows << "x" << cols << ", header "
                                      << header_rows << "x" << header_cols << ", hide processes "
                                      << grouped.hide_processes << ", iteration " << iteration);
    GroupedLayout original = grouped;
    grouped.compute();
    original.compute(false);
    grouped.check(false);
    EXPECT_GE(grouped.plots.size(), original.plots.size());
    // The compact fallback keeps the charts and header slots. Any
    // other layout is made of bands, single ones included.
    bool compact_fallback = grouped.plots.size() == original.plots.size();
    for (unsigned i = 0; i < grouped.plots.size() && compact_fallback; ++i)
      compact_fallback = same_window(grouped.plots[i], original.plots[i]);
    for (const auto &header : grouped.headers)
      compact_fallback &= std::any_of(original.headers.begin(), original.headers.end(),
                                      [&](const auto &slot) { return same_window(header, slot); });
    if (!compact_fallback)
      grouped.check_headers_above_their_charts();
    ASSERT_FALSE(::testing::Test::HasFailure());
  }
}

namespace {

// History columns of the narrowest line of the charts
unsigned narrowest_series_cols(const GroupedLayout &layout) {
  unsigned narrowest = UINT_MAX;
  for (unsigned i = 0; i < layout.options.size(); ++i)
    if (layout.mapping[i] < layout.plots.size())
      narrowest = std::min(narrowest, (layout.plots[layout.mapping[i]].sizeX - 5) /
                                          plot_count_draw_info(layout.options[i].to_draw));
  return narrowest;
}

} // namespace

TEST(InterfaceGroupedLayout, PrefersWideChartsToTallerOnes) {
  // One metric: one band of five charts reaches the preferred height but
  // leaves 10 history columns; two bands (three charts above two) are
  // shorter but leave 20.
  GroupedLayout one(5, 49, 76, 3, 76);
  for (auto &option : one.options)
    option.to_draw = 1;
  one.compute();
  one.check(false);
  one.check_headers_above_their_charts();
  ASSERT_EQ(one.plots.size(), 5u);
  EXPECT_GE(narrowest_series_cols(one), 18u);
  EXPECT_EQ(one.plots[0].posY, one.plots[2].posY);
  EXPECT_EQ(one.plots[3].posY, one.plots[4].posY);
  EXPECT_LT(one.plots[0].posY, one.plots[3].posY);
  // Two metrics: three charts per band leave each line 10 columns, two per
  // band 16, so three bands of 7-row charts (two, two and one) win.
  for (unsigned rows : {49u, 50u}) {
    SCOPED_TRACE(rows);
    GroupedLayout two(5, rows, 76, 3, 76);
    two.compute();
    two.check(false);
    two.check_headers_above_their_charts();
    ASSERT_EQ(two.plots.size(), 5u);
    EXPECT_GE(narrowest_series_cols(two), 16u);
    EXPECT_EQ(two.plots[0].posY, two.plots[1].posY);
    EXPECT_EQ(two.plots[2].posY, two.plots[3].posY);
    EXPECT_LT(two.plots[1].posY, two.plots[2].posY);
    EXPECT_LT(two.plots[3].posY, two.plots[4].posY);
  }
}

TEST(InterfaceGroupedLayout, RandomLayoutsKeepTheMostHistoryColumns) {
  // With m metrics on every device and headers too wide to sit side by side,
  // a band of k charts gives each line floor((cols - 5k) / k) / m columns of
  // history. The layout must reach the most of them any band size fitting
  // with 7-row charts reaches (up to 18), and among those band sizes, the
  // tallest charts (up to the preferred 11 rows).
  unsigned seed = 4242;
  auto next = [&seed](unsigned range) {
    seed = seed * 1103515245u + 12345u;
    return (seed >> 16) % range;
  };
  unsigned checked = 0;
  for (unsigned iteration = 0; iteration < 20000; ++iteration) {
    unsigned devices = 1 + next(16), rows = 8 + next(100), cols = 23 + next(250), metrics = 1 + next(4);
    unsigned header_rows = 1 + next(6), header_cols = cols / 2 + 1 + next(cols - cols / 2);
    GroupedLayout grouped(devices, rows, cols, header_rows, header_cols);
    grouped.hide_processes = next(3) == 0;
    for (auto &option : grouped.options)
      option.to_draw = (1 << metrics) - 1;
    SCOPED_TRACE(::testing::Message() << devices << " devices, " << metrics << " metrics, terminal " << rows << "x"
                                      << cols << ", header " << header_rows << "x" << header_cols << ", hide processes "
                                      << grouped.hide_processes << ", iteration " << iteration);
    grouped.compute();
    grouped.check(false);
    unsigned process_rows = grouped.hide_processes ? 0 : 1 + std::max(5u, std::min(rows / 4, devices * 3));
    unsigned best_series = 0, best_height = 0;
    for (unsigned k = 1; k <= devices && 5 * k < cols; ++k) {
      unsigned series = std::min(18u, (cols - 5 * k) / k / metrics), bands = (devices + k - 1) / k;
      if (series < 10 || rows < process_rows + header_rows * devices + bands * 7)
        continue;
      unsigned height = std::min(11u, (rows - process_rows - header_rows * devices) / bands);
      if (series > best_series || (series == best_series && height > best_height)) {
        best_series = series;
        best_height = height;
      }
    }
    if (!best_series)
      continue;
    checked++;
    grouped.check_headers_above_their_charts();
    ASSERT_EQ(grouped.plots.size(), devices);
    EXPECT_GE(narrowest_series_cols(grouped), best_series);
    for (const auto &plot : grouped.plots)
      EXPECT_GE(plot.sizeY, best_height);
    ASSERT_FALSE(::testing::Test::HasFailure());
  }
  EXPECT_GT(checked, 1000u);
}

TEST(InterfaceGroupedLayout, HeaderBlocksFallBackWhenMinimumPlotsWouldNotFit) {
  GroupedLayout grouped(5, 38, 95, 3, 31);
  for (auto &option : grouped.options)
    option.to_draw = npu_default_draw_info();
  GroupedLayout original = grouped;
  grouped.compute();
  original.compute(false);
  grouped.check(false);
  ASSERT_EQ(grouped.plots.size(), 5u);
  EXPECT_EQ(grouped.mapping, original.mapping);
  // Three plot rows need three header rows, but only two fit along with the
  // minimum chart heights. Retain the compact geometry and nearest matching.
  for (unsigned i = 0; i < grouped.plots.size(); ++i) {
    EXPECT_EQ(grouped.plots[i].posY, original.plots[i].posY);
    EXPECT_EQ(grouped.plots[i].sizeY, 7u);
  }
  for (const auto &header : grouped.headers) {
    EXPECT_TRUE(std::any_of(original.headers.begin(), original.headers.end(), [&](const auto &slot) {
      return header.posX == slot.posX && header.posY == slot.posY && header.sizeX == slot.sizeX &&
             header.sizeY == slot.sizeY;
    }));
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
  plot_info_to_draw npu = npu_default_draw_info();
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

TEST(InterfaceOptions, GroupedLayoutDefaultAndConfig) {
  char config_path[] = "interface-layout-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);

  struct gpu_info gpu = {};
  LIST_HEAD(devices);
  list_add_tail(&gpu.list, &devices);
  nvtop_interface_option options = {};
  alloc_interface_options_internals(config_path, 1, &devices, &options);
  EXPECT_TRUE(options.group_headers_with_plots);
  ASSERT_TRUE(load_interface_options_from_config_file(1, &options));
  EXPECT_TRUE(options.group_headers_with_plots); // An old config keeps the default.

  for (bool grouped : {false, true}) {
    options.group_headers_with_plots = grouped;
    ASSERT_TRUE(save_interface_options_to_config_file(1, &options));
    options.group_headers_with_plots = !grouped;
    ASSERT_TRUE(load_interface_options_from_config_file(1, &options));
    EXPECT_EQ(options.group_headers_with_plots, grouped);
  }

  FILE *config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  fprintf(config, "[GeneralOption]\nGroupHeadersWithPlots = invalid\n");
  fclose(config);
  for (bool grouped : {false, true}) {
    options.group_headers_with_plots = grouped;
    ASSERT_TRUE(load_interface_options_from_config_file(1, &options));
    EXPECT_EQ(options.group_headers_with_plots, grouped);
  }
  free_interface_options_internals(&options);
  EXPECT_EQ(std::remove(config_path), 0);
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

  EXPECT_FALSE(options.plot_legend_values);
  for (unsigned mask = 0; mask < 16; ++mask) {
    options.hide_device_headers = mask & 1;
    options.hide_plots = mask & 2;
    options.hide_processes_list = mask & 4;
    options.plot_legend_values = mask & 8;
    options.gpu_specific_opts[0].to_draw = plot_default_draw_info();
    ASSERT_TRUE(save_interface_options_to_config_file(1, &options));
    options.hide_device_headers = !options.hide_device_headers;
    options.hide_plots = !options.hide_plots;
    options.hide_processes_list = !options.hide_processes_list;
    options.plot_legend_values = !options.plot_legend_values;
    options.gpu_specific_opts[0].to_draw = 0;
    ASSERT_TRUE(load_interface_options_from_config_file(1, &options));
    EXPECT_EQ(options.hide_device_headers, bool(mask & 1));
    EXPECT_EQ(options.hide_plots, bool(mask & 2));
    EXPECT_EQ(options.hide_processes_list, bool(mask & 4));
    EXPECT_EQ(options.plot_legend_values, bool(mask & 8));
    EXPECT_EQ(options.gpu_specific_opts[0].to_draw, plot_default_draw_info());
  }
  FILE *config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  fprintf(config, "[GeneralOption]\nHideDeviceHeaders = invalid\nHidePlots = invalid\n");
  fclose(config);
  ASSERT_TRUE(load_interface_options_from_config_file(1, &options));
  EXPECT_TRUE(options.hide_device_headers);
  EXPECT_TRUE(options.hide_plots);
  free_interface_options_internals(&options);
  EXPECT_EQ(std::remove(config_path), 0);
}

TEST(InterfaceGroupedLayout, HiddenHeadersDoNotReserveRowsOrOverlapPanels) {
  for (bool grouped : {false, true}) {
    for (unsigned devices : {1u, 4u, 6u, 64u}) {
      for (unsigned rows : {12u, 20u, 35u, 52u, 80u}) {
        for (unsigned cols : {20u, 45u, 68u, 90u, 136u, 240u}) {
          for (unsigned metric_count = 0; metric_count <= MAX_LINES_PER_PLOT; ++metric_count) {
            for (bool hide_processes : {false, true}) {
              SCOPED_TRACE(testing::Message()
                           << "grouped " << grouped << ", GPUs " << devices << ", size " << rows << "x" << cols
                           << ", metrics " << metric_count << ", hide processes " << hide_processes);
              GroupedLayout layout(devices, rows, cols, 0, 68);
              for (auto &gpu : layout.options)
                gpu.to_draw = metric_count ? (1 << metric_count) - 1 : 0;
              layout.hide_processes = hide_processes;
              if (hide_processes)
                layout.process_fields = 0;
              layout.compute(grouped);
              for (const auto &header : layout.headers) {
                EXPECT_EQ(header.sizeY, 0u);
                if (cols >= 68)
                  EXPECT_LE(header.posX + header.sizeX, cols);
              }
              auto panels = layout.plots;
              if (!window_is_empty(layout.process)) {
                EXPECT_TRUE(check_window_inside(layout.process, layout.screen));
                panels.push_back(layout.process);
              }
              EXPECT_TRUE(check_no_windows_overlap(panels));
              for (const auto &plot : layout.plots) {
                EXPECT_TRUE(check_window_inside(plot, layout.screen));
                EXPECT_GE(plot.sizeY, 7u);
                EXPECT_TRUE(check_window_below(layout.process, plot));
              }
              if (!layout.plots.empty())
                EXPECT_EQ(layout.plots[0].posY, 0u);
              else if (!hide_processes)
                EXPECT_LE(layout.process.posY, 1u);
              if (hide_processes)
                EXPECT_TRUE(window_is_empty(layout.process));
              EXPECT_EQ(layout.setup.posY, 0u);
              EXPECT_TRUE(check_window_inside(layout.setup, layout.screen));
            }
          }
        }
      }
    }
  }
}

TEST(InterfaceOptions, FunctionBarConfig) {
  char config_path[] = "interface-function-bar-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);

  struct gpu_info gpu = {};
  LIST_HEAD(devices);
  list_add_tail(&gpu.list, &devices);
  nvtop_interface_option options = {};
  alloc_interface_options_internals(config_path, 1, &devices, &options);
  EXPECT_FALSE(options.hide_function_bar);
  options.process_fields_displayed = process_default_displayed_field();
  options.hide_function_bar = true;
  ASSERT_TRUE(save_interface_options_to_config_file(1, &options));
  options.hide_function_bar = false;
  ASSERT_TRUE(load_interface_options_from_config_file(1, &options));
  EXPECT_TRUE(options.hide_function_bar);

  FILE *config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  fprintf(config, "[GeneralOption]\nHideFunctionBar = invalid\n");
  fclose(config);
  ASSERT_TRUE(load_interface_options_from_config_file(1, &options));
  EXPECT_TRUE(options.hide_function_bar);
  free_interface_options_internals(&options);
  EXPECT_EQ(std::remove(config_path), 0);
}

TEST(InterfaceOptions, DynamicMemoryUnitsConfig) {
  char config_path[] = "interface-options-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);

  nvtop_interface_option options = {};
  options.config_file_location = config_path;
  interface_set_process_sort(&options, process_memory);
  options.process_fields_displayed = process_default_displayed_field();
  options.dynamic_memory_units = true;

  ASSERT_TRUE(save_interface_options_to_config_file(0, &options));
  options.dynamic_memory_units = false;
  ASSERT_TRUE(load_interface_options_from_config_file(0, &options));
  EXPECT_TRUE(options.dynamic_memory_units);

  options.config_file_location = nullptr;
  free_interface_options_internals(&options);
  EXPECT_EQ(std::remove(config_path), 0);
}

// The command line changes options for the run only: saving keeps those of
// the configuration, unless changed during the run. Nothing is written when
// nothing changed.
TEST(InterfaceOptions, CommandLineOptionsAreNotSaved) {
  char config_path[] = "interface-options-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);
  FILE *config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  fprintf(config, "[GeneralOption]\nUpdateInterval = 2000\nUseColor = true\nShowHostname = false\n");
  fclose(config);

  struct gpu_info gpu = {};
  LIST_HEAD(devices);
  list_add_tail(&gpu.list, &devices);
  nvtop_interface_option options = {};
  alloc_interface_options_internals(config_path, 1, &devices, &options);
  ASSERT_TRUE(load_interface_options_from_config_file(1, &options));
  interface_options_keep_configuration(1, &options);
  // -d, --no-color and NVTOP_HOSTNAME
  options.update_interval = 100;
  options.use_color = false;
  options.show_hostname = true;
  interface_options_keep_command_line(1, &options);
  ASSERT_TRUE(save_interface_options_to_config_file(1, &options));
  struct stat config_stat;
  ASSERT_EQ(stat(config_path, &config_stat), 0);
  EXPECT_EQ(config_stat.st_size, (off_t)strlen("[GeneralOption]\nUpdateInterval = 2000\nUseColor = true\n"
                                                "ShowHostname = false\n"));

  // A preference changed during the run is saved, the others stay those of
  // the configuration. An interval that a replay follows is not saved.
  options.temperature_in_fahrenheit = !options.temperature_in_fahrenheit;
  options.update_interval = 300;
  ASSERT_TRUE(save_interface_options_to_config_file(1, &options));
  nvtop_interface_option loaded = {};
  alloc_interface_options_internals(config_path, 1, &devices, &loaded);
  ASSERT_TRUE(load_interface_options_from_config_file(1, &loaded));
  EXPECT_EQ(loaded.temperature_in_fahrenheit, options.temperature_in_fahrenheit);
  EXPECT_EQ(loaded.update_interval, 2000);
  EXPECT_TRUE(loaded.use_color);
  EXPECT_FALSE(loaded.show_hostname);

  // The setup window replaces what the command line set, even when it ends at
  // the same value
  for (unsigned i = 0; i < 2; ++i) {
    nvtop_interface_option before = interface_options_before_setup_change(1, &options);
    options.use_color = !options.use_color;
    interface_options_note_setup_change(1, &before, &options);
  }
  options.update_interval = 400;
  options.update_interval_edited = true;
  ASSERT_TRUE(save_interface_options_to_config_file(1, &options));
  ASSERT_TRUE(load_interface_options_from_config_file(1, &loaded));
  EXPECT_FALSE(loaded.use_color);
  EXPECT_EQ(loaded.update_interval, 400);
  EXPECT_FALSE(loaded.show_hostname);

  free_interface_options_internals(&options);
  free_interface_options_internals(&loaded);
  EXPECT_EQ(std::remove(config_path), 0);
}

// Which devices are monitored is saved only once changed in the setup window:
// nvtop monitoring a device when none of those present is monitored is for the
// run. A filter confirmed in the setup window is saved, even at the value of
// the command line.
TEST(InterfaceOptions, RunOnlyChangesOfDevicesAndFilters) {
  char config_path[] = "interface-options-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);
  static const char configured[] = "[ProcessListOption]\nFilterUser = demo\n\n"
                                   "[Device]\nPdev = 0000:01:00.0\nMonitor = false\n";
  FILE *config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  fputs(configured, config);
  fclose(config);

  struct gpu_info gpu = {};
  snprintf(gpu.pdev, sizeof(gpu.pdev), "0000:01:00.0");
  LIST_HEAD(devices);
  list_add_tail(&gpu.list, &devices);
  nvtop_interface_option options = {}, loaded = {};
  alloc_interface_options_internals(config_path, 1, &devices, &options);
  alloc_interface_options_internals(config_path, 1, &devices, &loaded);
  ASSERT_TRUE(load_interface_options_from_config_file(1, &options));
  ASSERT_TRUE(options.gpu_specific_opts[0].doNotMonitor);
  interface_options_keep_configuration(1, &options);
  ASSERT_TRUE(interface_set_filter_user(&options, "root")); // --user root
  interface_options_keep_command_line(1, &options);
  // As interface_check_and_fix_monitored_gpus does, with no device monitored
  options.gpu_specific_opts[0].doNotMonitor = false;
  ASSERT_TRUE(save_interface_options_to_config_file(1, &options));
  struct stat config_stat;
  ASSERT_EQ(stat(config_path, &config_stat), 0);
  EXPECT_EQ(config_stat.st_size, (off_t)strlen(configured));

  // Confirmed in the setup window at the value of --user
  interface_options_note_filter_user_choice(&options);
  ASSERT_TRUE(save_interface_options_to_config_file(1, &options));
  ASSERT_TRUE(load_interface_options_from_config_file(1, &loaded));
  EXPECT_STREQ(loaded.filter_user_name, "root");
  EXPECT_TRUE(loaded.gpu_specific_opts[0].doNotMonitor);

  // Monitored from the setup window
  nvtop_interface_option before = interface_options_before_setup_change(1, &options);
  options.gpu_specific_opts[0].doNotMonitor = true;
  interface_options_note_setup_change(1, &before, &options);
  before = interface_options_before_setup_change(1, &options);
  options.gpu_specific_opts[0].doNotMonitor = false;
  interface_options_note_setup_change(1, &before, &options);
  ASSERT_TRUE(save_interface_options_to_config_file(1, &options));
  ASSERT_TRUE(load_interface_options_from_config_file(1, &loaded));
  EXPECT_FALSE(loaded.gpu_specific_opts[0].doNotMonitor);

  free_interface_options_internals(&options);
  free_interface_options_internals(&loaded);
  EXPECT_EQ(std::remove(config_path), 0);
}

// The [Device] sections of the devices not loaded are saved back, and with
// foreign devices (replay) none is applied nor replaced. They are parsed as
// those of the devices loaded, and written back with only their valid keys:
// a section without any is dropped.
static const char other_devices_config[] =
    "[Device]\nPdev = 0000:01:00.0\nMonitor = false\n\n"
    "[Device]\nPdev = 0000:02:00.0\nMonitor = false\nShownInfo = temperature\nShownInfo = bogus\n\n"
    // No valid key
    "[Device]\nPdev = 0000:03:00.0\nMonitor = maybe\nUnknown = value\n\n"
    // Twice, merged as for a device loaded
    "[Device]\nPdev = 0000:05:00.0\nShownInfo = temperature\n\n"
    "[Device]\nPdev = 0000:05:00.0\nMonitor = false\nShownInfo = fanSpeed\n\n"
    "[Device]\nPdev = 0000:06:00.0\nShownInfo = none\nShowSystemMemory = true\n\n"
    // Too long to be the address of a device
    "[Device]\nPdev = 0000:07:00.0.too.long\nMonitor = false\n\n"
    "[Device]\nPdev = 0000:04:00.0\nMonitor = false\n";

TEST(InterfaceOptions, OtherDeviceSectionsAreKept) {
  char config_path[] = "interface-options-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);
  for (bool foreign : {false, true}) {
    SCOPED_TRACE(foreign ? "foreign" : "local");
    // The same configuration for both, as saving rewrites it
    FILE *config = fopen(config_path, "w");
    ASSERT_NE(config, nullptr);
    fputs(other_devices_config, config);
    fclose(config);
    struct gpu_info gpu = {};
    snprintf(gpu.pdev, sizeof(gpu.pdev), "0000:01:00.0");
    LIST_HEAD(devices);
    list_add_tail(&gpu.list, &devices);
    nvtop_interface_option options = {};
    alloc_interface_options_internals(config_path, 1, &devices, &options);
    options.foreign_devices = foreign;
    ASSERT_TRUE(load_interface_options_from_config_file(1, &options));
    EXPECT_EQ(options.gpu_specific_opts[0].doNotMonitor, !foreign);
    options.process_fields_displayed = process_default_displayed_field();
    options.gpu_specific_opts[0].to_draw = plot_default_draw_info();
    ASSERT_TRUE(save_interface_options_to_config_file(1, &options));
    free_interface_options_internals(&options);

    std::ifstream saved_file(config_path);
    std::string saved((std::istreambuf_iterator<char>(saved_file)), std::istreambuf_iterator<char>());
    EXPECT_NE(saved.find("Pdev = 0000:01:00.0\nMonitor = false\n"), std::string::npos);
    EXPECT_NE(saved.find("Pdev = 0000:02:00.0\nMonitor = false\nShownInfo = temperature\n\n"), std::string::npos);
    EXPECT_EQ(saved.find("bogus"), std::string::npos);
    EXPECT_EQ(saved.find("0000:03:00.0"), std::string::npos);
    EXPECT_NE(saved.find("Pdev = 0000:05:00.0\nMonitor = false\nShownInfo = temperature\nShownInfo = fanSpeed\n\n"),
              std::string::npos);
    EXPECT_NE(saved.find("Pdev = 0000:06:00.0\nShowSystemMemory = true\nShownInfo = none\n\n"), std::string::npos);
    EXPECT_EQ(saved.find("too.long"), std::string::npos);
    // Last, and only with its key
    const std::string last = "\n[Device]\nPdev = 0000:04:00.0\nMonitor = false\n";
    ASSERT_GE(saved.size(), last.size()) << saved;
    EXPECT_EQ(saved.compare(saved.size() - last.size(), last.size(), last), 0) << saved;
    size_t sections = 0;
    for (size_t at = saved.find("[Device]"); at != std::string::npos; at = saved.find("[Device]", at + 1))
      ++sections;
    EXPECT_EQ(sections, 5u);
  }

  // Nothing changed during the run: the configuration is left as written
  for (bool foreign : {false, true}) {
    SCOPED_TRACE(foreign ? "foreign, unchanged" : "local, unchanged");
    FILE *config = fopen(config_path, "w");
    ASSERT_NE(config, nullptr);
    fputs(other_devices_config, config);
    fclose(config);
    struct gpu_info gpu = {};
    snprintf(gpu.pdev, sizeof(gpu.pdev), "0000:01:00.0");
    LIST_HEAD(devices);
    list_add_tail(&gpu.list, &devices);
    nvtop_interface_option options = {};
    alloc_interface_options_internals(config_path, 1, &devices, &options);
    options.foreign_devices = foreign;
    ASSERT_TRUE(load_interface_options_from_config_file(1, &options));
    interface_options_keep_configuration(1, &options);
    interface_options_keep_command_line(1, &options);
    ASSERT_TRUE(save_interface_options_to_config_file(1, &options));
    free_interface_options_internals(&options);
    std::ifstream saved_file(config_path);
    std::string saved((std::istreambuf_iterator<char>(saved_file)), std::istreambuf_iterator<char>());
    EXPECT_EQ(saved, other_devices_config);
  }
  EXPECT_EQ(std::remove(config_path), 0);
}

// A [Device] section without Pdev sets the options of the loaded devices that
// their own section does not set.
TEST(InterfaceOptions, DefaultDeviceSectionAppliesToUnmatchedDevices) {
  char config_path[] = "interface-default-device-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);
  FILE *config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  fputs("[Device]\nMonitor = false\nShowSystemMemory = true\nShownInfo = temperature\nShownInfo = fanSpeed\n\n"
        "[Device]\nPdev = 0000:01:00.0\nMonitor = true\n\n"
        "[Device]\nPdev = 0000:03:00.0\n",
        config);
  fclose(config);

  struct gpu_info gpus[3] = {};
  snprintf(gpus[0].pdev, sizeof(gpus[0].pdev), "0000:01:00.0");
  snprintf(gpus[1].pdev, sizeof(gpus[1].pdev), "0000:02:00.0");
  snprintf(gpus[2].pdev, sizeof(gpus[2].pdev), "0000:03:00.0");
  LIST_HEAD(devices);
  for (auto &gpu : gpus)
    list_add_tail(&gpu.list, &devices);
  nvtop_interface_option options = {};
  alloc_interface_options_internals(config_path, 3, &devices, &options);
  ASSERT_TRUE(load_interface_options_from_config_file(3, &options));
  // The Pdev section sets Monitor, the default section the other options
  EXPECT_FALSE(options.gpu_specific_opts[0].doNotMonitor);
  // The other devices get all the defaults, also with a section of only Pdev
  EXPECT_TRUE(options.gpu_specific_opts[1].doNotMonitor);
  EXPECT_TRUE(options.gpu_specific_opts[2].doNotMonitor);
  for (const auto &gpu_opts :
       {options.gpu_specific_opts[0], options.gpu_specific_opts[1], options.gpu_specific_opts[2]}) {
    EXPECT_TRUE(gpu_opts.show_system_memory);
    EXPECT_EQ(gpu_opts.to_draw, (1 << plot_gpu_temperature) | (1 << plot_fan_speed));
  }

  free_interface_options_internals(&options);
  EXPECT_EQ(std::remove(config_path), 0);
}

// Default sections are merged and apply whatever their place in the file.
TEST(InterfaceOptions, DefaultDeviceSectionOrderAndMerging) {
  char config_path[] = "interface-default-device-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);
  FILE *config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  fputs("[Device]\nPdev = 0000:01:00.0\nMonitor = true\n\n"
        "[Device]\nMonitor = false\nShowSystemMemory = true\n\n"
        "[Device]\nShownInfo = gpuRate\n",
        config);
  fclose(config);

  struct gpu_info gpus[2] = {};
  snprintf(gpus[0].pdev, sizeof(gpus[0].pdev), "0000:01:00.0");
  snprintf(gpus[1].pdev, sizeof(gpus[1].pdev), "0000:02:00.0");
  LIST_HEAD(devices);
  list_add_tail(&gpus[0].list, &devices);
  list_add_tail(&gpus[1].list, &devices);
  nvtop_interface_option options = {};
  alloc_interface_options_internals(config_path, 2, &devices, &options);
  ASSERT_TRUE(load_interface_options_from_config_file(2, &options));
  EXPECT_FALSE(options.gpu_specific_opts[0].doNotMonitor);
  EXPECT_TRUE(options.gpu_specific_opts[1].doNotMonitor);
  for (unsigned i = 0; i < 2; ++i) {
    EXPECT_TRUE(options.gpu_specific_opts[i].show_system_memory);
    EXPECT_EQ(options.gpu_specific_opts[i].to_draw, 1 << plot_gpu_rate);
  }

  free_interface_options_internals(&options);
  EXPECT_EQ(std::remove(config_path), 0);
}

// The default section is kept when saving, and still applies to a device that
// was not present when the run saved the configuration.
TEST(InterfaceOptions, DefaultDeviceSectionIsSavedForNewDevices) {
  char config_path[] = "interface-default-device-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);
  FILE *config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  fputs("[Device]\nMonitor = false\nShowSystemMemory = true\nShownInfo = temperature\n", config);
  fclose(config);

  struct gpu_info gpu = {};
  snprintf(gpu.pdev, sizeof(gpu.pdev), "0000:01:00.0");
  LIST_HEAD(devices);
  list_add_tail(&gpu.list, &devices);
  nvtop_interface_option options = {};
  alloc_interface_options_internals(config_path, 1, &devices, &options);
  ASSERT_TRUE(load_interface_options_from_config_file(1, &options));
  options.process_fields_displayed = process_default_displayed_field();
  interface_options_keep_configuration(1, &options);
  interface_options_keep_command_line(1, &options);
  // Monitor the device in the setup window, against the default
  nvtop_interface_option before = interface_options_before_setup_change(1, &options);
  options.gpu_specific_opts[0].doNotMonitor = false;
  interface_options_note_setup_change(1, &before, &options);
  ASSERT_TRUE(save_interface_options_to_config_file(1, &options));

  std::ifstream saved_file(config_path);
  std::string saved((std::istreambuf_iterator<char>(saved_file)), std::istreambuf_iterator<char>());
  // Only the option that differs from the default
  const std::string devices_text = "\n[Device]\nMonitor = false\nShowSystemMemory = true\nShownInfo = temperature\n\n"
                                   "[Device]\nPdev = 0000:01:00.0\nMonitor = true\n";
  ASSERT_GE(saved.size(), devices_text.size()) << saved;
  EXPECT_EQ(saved.compare(saved.size() - devices_text.size(), devices_text.size(), devices_text), 0) << saved;

  // A device without its own section still gets the default
  struct gpu_info loaded_gpus[2] = {};
  snprintf(loaded_gpus[0].pdev, sizeof(loaded_gpus[0].pdev), "0000:01:00.0");
  snprintf(loaded_gpus[1].pdev, sizeof(loaded_gpus[1].pdev), "0000:03:00.0");
  LIST_HEAD(loaded_devices);
  list_add_tail(&loaded_gpus[0].list, &loaded_devices);
  list_add_tail(&loaded_gpus[1].list, &loaded_devices);
  nvtop_interface_option loaded = {};
  alloc_interface_options_internals(config_path, 2, &loaded_devices, &loaded);
  ASSERT_TRUE(load_interface_options_from_config_file(2, &loaded));
  EXPECT_FALSE(loaded.gpu_specific_opts[0].doNotMonitor);
  EXPECT_TRUE(loaded.gpu_specific_opts[0].show_system_memory);
  EXPECT_TRUE(loaded.gpu_specific_opts[1].doNotMonitor);
  EXPECT_TRUE(loaded.gpu_specific_opts[1].show_system_memory);
  EXPECT_TRUE(plot_isset_draw_info(plot_gpu_temperature, loaded.gpu_specific_opts[1].to_draw));

  free_interface_options_internals(&options);
  free_interface_options_internals(&loaded);
  EXPECT_EQ(std::remove(config_path), 0);
}

// The default section applies to foreign devices, those shown from the start
// and those joining a replay, except Monitor, and it is saved back. The
// sections with a Pdev do not apply to them.
TEST(InterfaceOptions, DefaultDeviceSectionWithForeignDevices) {
  char config_path[] = "interface-default-device-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);
  FILE *config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  fputs("[Device]\nMonitor = false\nShowSystemMemory = true\nShownInfo = temperature\n\n"
        "[Device]\nPdev = 0000:01:00.0\nShowSystemMemory = false\nShownInfo = fanSpeed\n",
        config);
  fclose(config);

  struct gpu_info gpu = {};
  snprintf(gpu.pdev, sizeof(gpu.pdev), "0000:01:00.0");
  LIST_HEAD(devices);
  list_add_tail(&gpu.list, &devices);
  nvtop_interface_option options = {};
  alloc_interface_options_internals(config_path, 1, &devices, &options);
  options.foreign_devices = true;
  ASSERT_TRUE(load_interface_options_from_config_file(1, &options));
  struct gpu_info joining = {};
  snprintf(joining.pdev, sizeof(joining.pdev), "0000:01:00.0");
  for (const nvtop_interface_gpu_opts &gpu_opts :
       {options.gpu_specific_opts[0], interface_options_device_defaults(&options, &joining)}) {
    EXPECT_FALSE(gpu_opts.doNotMonitor);
    EXPECT_TRUE(gpu_opts.show_system_memory);
    EXPECT_EQ(gpu_opts.to_draw, 1 << plot_gpu_temperature);
  }
  ASSERT_TRUE(save_interface_options_to_config_file(1, &options));
  std::ifstream saved_file(config_path);
  std::string saved((std::istreambuf_iterator<char>(saved_file)), std::istreambuf_iterator<char>());
  const std::string devices_text = "\n[Device]\nMonitor = false\nShowSystemMemory = true\nShownInfo = temperature\n\n"
                                   "[Device]\nPdev = 0000:01:00.0\nShowSystemMemory = false\nShownInfo = fanSpeed\n";
  ASSERT_GE(saved.size(), devices_text.size()) << saved;
  EXPECT_EQ(saved.compare(saved.size() - devices_text.size(), devices_text.size(), devices_text), 0) << saved;

  free_interface_options_internals(&options);
  EXPECT_EQ(std::remove(config_path), 0);
}

// A default section without a valid key is not applied nor saved.
TEST(InterfaceOptions, InvalidDefaultDeviceSectionIsDropped) {
  char config_path[] = "interface-default-device-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);
  FILE *config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  fputs("[Device]\nMonitor = maybe\nUnknown = value\n", config);
  fclose(config);

  struct gpu_info gpu = {};
  snprintf(gpu.pdev, sizeof(gpu.pdev), "0000:01:00.0");
  LIST_HEAD(devices);
  list_add_tail(&gpu.list, &devices);
  nvtop_interface_option options = {};
  alloc_interface_options_internals(config_path, 1, &devices, &options);
  ASSERT_TRUE(load_interface_options_from_config_file(1, &options));
  EXPECT_FALSE(options.gpu_specific_opts[0].doNotMonitor);
  EXPECT_FALSE(options.gpu_specific_opts[0].show_system_memory);
  EXPECT_EQ(options.gpu_specific_opts[0].to_draw, plot_default_draw_info());
  options.process_fields_displayed = process_default_displayed_field();
  ASSERT_TRUE(save_interface_options_to_config_file(1, &options));
  std::ifstream saved_file(config_path);
  std::string saved((std::istreambuf_iterator<char>(saved_file)), std::istreambuf_iterator<char>());
  EXPECT_EQ(saved.find("Unknown = value"), std::string::npos) << saved;
  // Nor is the device, at the defaults of nvtop
  EXPECT_EQ(saved.find("[Device]"), std::string::npos) << saved;

  free_interface_options_internals(&options);
  EXPECT_EQ(std::remove(config_path), 0);
}

// A Pdev anywhere in a [Device] section makes the whole section specific,
// including the keys before it.
TEST(InterfaceOptions, DeviceSectionWithPdevNotFirst) {
  char config_path[] = "interface-default-device-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);
  FILE *config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  fputs("[Device]\nMonitor = false\nPdev = 0000:01:00.0\nShowSystemMemory = true\n\n"
        "[Device]\nPdev = 0000:02:00.0\nMonitor = true\n",
        config);
  fclose(config);

  struct gpu_info gpus[3] = {};
  snprintf(gpus[0].pdev, sizeof(gpus[0].pdev), "0000:01:00.0");
  snprintf(gpus[1].pdev, sizeof(gpus[1].pdev), "0000:02:00.0");
  snprintf(gpus[2].pdev, sizeof(gpus[2].pdev), "0000:03:00.0");
  LIST_HEAD(devices);
  for (auto &gpu : gpus)
    list_add_tail(&gpu.list, &devices);
  nvtop_interface_option options = {};
  alloc_interface_options_internals(config_path, 3, &devices, &options);
  ASSERT_TRUE(load_interface_options_from_config_file(3, &options));
  EXPECT_TRUE(options.gpu_specific_opts[0].doNotMonitor);
  EXPECT_TRUE(options.gpu_specific_opts[0].show_system_memory);
  EXPECT_EQ(options.gpu_specific_opts[0].to_draw, plot_default_draw_info());
  EXPECT_FALSE(options.gpu_specific_opts[1].doNotMonitor);
  EXPECT_FALSE(options.gpu_specific_opts[1].show_system_memory);
  EXPECT_EQ(options.gpu_specific_opts[1].to_draw, plot_default_draw_info());
  // The early key did not leak into a default section
  EXPECT_FALSE(options.gpu_specific_opts[2].doNotMonitor);
  EXPECT_FALSE(options.gpu_specific_opts[2].show_system_memory);
  EXPECT_EQ(options.gpu_specific_opts[2].to_draw, plot_default_draw_info());

  free_interface_options_internals(&options);
  EXPECT_EQ(std::remove(config_path), 0);
}

// A default section only writes back the keys it held, including ShownInfo.
TEST(InterfaceOptions, PartialDefaultDeviceSectionIsSavedAsWritten) {
  char config_path[] = "interface-default-device-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);
  const struct {
    const char *config_text;
    const char *saved_default;
    bool monitor;
    bool system_memory;
    bool no_plots;
  } cases[] = {
      {"[Device]\nMonitor = false\n", "\n[Device]\nMonitor = false\n", true, false, false},
      {"[Device]\nShowSystemMemory = true\n", "\n[Device]\nShowSystemMemory = true\n", false, true, false},
      {"[Device]\nShownInfo = none\n", "\n[Device]\nShownInfo = none\n", false, false, true},
  };
  for (const auto &entry : cases) {
    SCOPED_TRACE(entry.config_text);
    FILE *config = fopen(config_path, "w");
    ASSERT_NE(config, nullptr);
    fputs(entry.config_text, config);
    fclose(config);
    struct gpu_info gpu = {};
    snprintf(gpu.pdev, sizeof(gpu.pdev), "0000:01:00.0");
    LIST_HEAD(devices);
    list_add_tail(&gpu.list, &devices);
    nvtop_interface_option options = {};
    alloc_interface_options_internals(config_path, 1, &devices, &options);
    ASSERT_TRUE(load_interface_options_from_config_file(1, &options));
    EXPECT_EQ(options.gpu_specific_opts[0].doNotMonitor, entry.monitor);
    EXPECT_EQ(options.gpu_specific_opts[0].show_system_memory, entry.system_memory);
    // A chosen "none" shows no plot, otherwise the device has those of nvtop
    EXPECT_EQ(options.gpu_specific_opts[0].to_draw, entry.no_plots ? 0 : plot_default_draw_info());
    options.process_fields_displayed = process_default_displayed_field();
    ASSERT_TRUE(save_interface_options_to_config_file(1, &options));
    std::ifstream saved_file(config_path);
    std::string saved((std::istreambuf_iterator<char>(saved_file)), std::istreambuf_iterator<char>());
    // Last: the device follows it
    const std::string saved_default = entry.saved_default;
    ASSERT_GE(saved.size(), saved_default.size()) << saved;
    EXPECT_EQ(saved.compare(saved.size() - saved_default.size(), saved_default.size(), saved_default), 0) << saved;
    free_interface_options_internals(&options);

    nvtop_interface_option loaded = {};
    alloc_interface_options_internals(config_path, 1, &devices, &loaded);
    ASSERT_TRUE(load_interface_options_from_config_file(1, &loaded));
    EXPECT_EQ(loaded.gpu_specific_opts[0].doNotMonitor, entry.monitor);
    EXPECT_EQ(loaded.gpu_specific_opts[0].show_system_memory, entry.system_memory);
    EXPECT_EQ(loaded.gpu_specific_opts[0].to_draw, entry.no_plots ? 0 : plot_default_draw_info());
    free_interface_options_internals(&loaded);
  }
  EXPECT_EQ(std::remove(config_path), 0);
}

// The default section is saved before the loaded and absent device sections,
// and applies only to the local loaded devices without their own section.
TEST(InterfaceOptions, DefaultDeviceSectionWithOtherDevices) {
  char config_path[] = "interface-default-device-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);
  const char config_text[] = "[Device]\nMonitor = false\n\n"
                             "[Device]\nPdev = 0000:01:00.0\nMonitor = true\n\n"
                             "[Device]\nPdev = 0000:09:00.0\nShowSystemMemory = true\n";
  for (bool foreign : {false, true}) {
    SCOPED_TRACE(foreign ? "foreign" : "local");
    FILE *config = fopen(config_path, "w");
    ASSERT_NE(config, nullptr);
    fputs(config_text, config);
    fclose(config);
    struct gpu_info gpu = {};
    snprintf(gpu.pdev, sizeof(gpu.pdev), "0000:01:00.0");
    LIST_HEAD(devices);
    list_add_tail(&gpu.list, &devices);
    nvtop_interface_option options = {};
    alloc_interface_options_internals(config_path, 1, &devices, &options);
    options.foreign_devices = foreign;
    ASSERT_TRUE(load_interface_options_from_config_file(1, &options));
    EXPECT_FALSE(options.gpu_specific_opts[0].doNotMonitor);
    EXPECT_FALSE(options.gpu_specific_opts[0].show_system_memory);
    options.process_fields_displayed = process_default_displayed_field();
    ASSERT_TRUE(save_interface_options_to_config_file(1, &options));
    std::ifstream saved_file(config_path);
    std::string saved((std::istreambuf_iterator<char>(saved_file)), std::istreambuf_iterator<char>());
    // The same either way: the loaded device only differs from the default
    // by the option of its section
    const std::string expected = "\n[Device]\nMonitor = false\n\n[Device]\nPdev = 0000:01:00.0\nMonitor = true\n\n"
                                 "[Device]\nPdev = 0000:09:00.0\nShowSystemMemory = true\n";
    ASSERT_GE(saved.size(), expected.size()) << saved;
    EXPECT_EQ(saved.compare(saved.size() - expected.size(), expected.size(), expected), 0) << saved;
    free_interface_options_internals(&options);
  }
  EXPECT_EQ(std::remove(config_path), 0);
}

// A default section at the end of the file needs no trailing newline, and
// duplicate ShownInfo values across default sections merge as a set.
TEST(InterfaceOptions, DefaultDeviceSectionAtEofAndDuplicateShownInfo) {
  char config_path[] = "interface-default-device-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);
  FILE *config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  fputs("[Device]\nMonitor = false", config);
  fclose(config);
  struct gpu_info gpu = {};
  snprintf(gpu.pdev, sizeof(gpu.pdev), "0000:01:00.0");
  LIST_HEAD(devices);
  list_add_tail(&gpu.list, &devices);
  nvtop_interface_option options = {};
  alloc_interface_options_internals(config_path, 1, &devices, &options);
  ASSERT_TRUE(load_interface_options_from_config_file(1, &options));
  EXPECT_TRUE(options.gpu_specific_opts[0].doNotMonitor);
  free_interface_options_internals(&options);

  config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  fputs("[Device]\nShownInfo = gpuRate\nShownInfo = gpuRate\n\n"
        "[Device]\nShownInfo = temperature\nShownInfo = gpuRate\n",
        config);
  fclose(config);
  options = {};
  alloc_interface_options_internals(config_path, 1, &devices, &options);
  ASSERT_TRUE(load_interface_options_from_config_file(1, &options));
  EXPECT_EQ(options.gpu_specific_opts[0].to_draw, (1 << plot_gpu_rate) | (1 << plot_gpu_temperature));
  free_interface_options_internals(&options);
  EXPECT_EQ(std::remove(config_path), 0);
}

// A default section removed from the file is not reused from the previous load.
TEST(InterfaceOptions, RemovedDefaultDeviceSectionIsNotReused) {
  char config_path[] = "interface-default-device-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);
  FILE *config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  fputs("[Device]\nMonitor = false\n", config);
  fclose(config);
  struct gpu_info gpu = {};
  snprintf(gpu.pdev, sizeof(gpu.pdev), "0000:01:00.0");
  LIST_HEAD(devices);
  list_add_tail(&gpu.list, &devices);
  nvtop_interface_option options = {};
  alloc_interface_options_internals(config_path, 1, &devices, &options);
  ASSERT_TRUE(load_interface_options_from_config_file(1, &options));
  ASSERT_TRUE(options.gpu_specific_opts[0].doNotMonitor);
  config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  fputs("[GeneralOption]\nUseColor = true\n", config);
  fclose(config);
  ASSERT_TRUE(load_interface_options_from_config_file(1, &options));
  options.process_fields_displayed = process_default_displayed_field();
  ASSERT_TRUE(save_interface_options_to_config_file(1, &options));
  std::ifstream saved_file(config_path);
  std::string saved((std::istreambuf_iterator<char>(saved_file)), std::istreambuf_iterator<char>());
  // The device is back at the defaults of nvtop
  EXPECT_FALSE(options.gpu_specific_opts[0].doNotMonitor);
  EXPECT_EQ(saved.find("[Device]"), std::string::npos) << saved;

  free_interface_options_internals(&options);
  EXPECT_EQ(std::remove(config_path), 0);
}

// The saved text of the [Device] sections, from the first one
static std::string saved_device_sections(const char *config_path) {
  std::ifstream saved_file(config_path);
  std::string saved((std::istreambuf_iterator<char>(saved_file)), std::istreambuf_iterator<char>());
  size_t first = saved.find("\n[Device]");
  return first == std::string::npos ? std::string() : saved.substr(first);
}

// A run of nvtop on the devices of these addresses, those of a replay when
// foreign: the configuration is loaded and kept as nvtop does, change is
// applied as in the setup window, then the configuration is saved
template <typename Change>
static void run_with_devices(char *config_path, std::vector<const char *> pdevs, Change change, bool foreign = false) {
  std::vector<struct gpu_info> gpus(pdevs.size());
  LIST_HEAD(devices);
  for (size_t i = 0; i < pdevs.size(); ++i) {
    snprintf(gpus[i].pdev, sizeof(gpus[i].pdev), "%s", pdevs[i]);
    list_add_tail(&gpus[i].list, &devices);
  }
  unsigned count = pdevs.size();
  nvtop_interface_option options = {};
  alloc_interface_options_internals(config_path, count, &devices, &options);
  options.foreign_devices = foreign;
  load_interface_options_from_config_file(count, &options);
  options.process_fields_displayed = process_default_displayed_field();
  interface_options_keep_configuration(count, &options);
  interface_options_keep_command_line(count, &options);
  nvtop_interface_option before = interface_options_before_setup_change(count, &options);
  change(options);
  interface_options_note_setup_change(count, &before, &options);
  EXPECT_TRUE(save_interface_options_to_config_file(count, &options));
  free_interface_options_internals(&options);
}

// The limit of plots applies to the ShownInfo values of all the sections of a
// device together, keeping the first ones of the file: for a loaded device,
// for the defaults and for a device that is not loaded.
TEST(InterfaceOptions, MergedDeviceSectionsKeepThePlotLimit) {
  char config_path[] = "interface-default-device-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);
  FILE *config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  for (const char *pdev_line : {"", "Pdev = 0000:01:00.0\n", "Pdev = 0000:09:00.0\n"})
    fprintf(config,
            "[Device]\n%sShownInfo = gpuRate\nShownInfo = gpuMemRate\nShownInfo = encodeRate\n\n"
            "[Device]\n%sShownInfo = fanSpeed\nShownInfo = temperature\nShownInfo = powerDrawRate\n\n",
            pdev_line, pdev_line);
  fclose(config);
  const plot_info_to_draw first_four =
      (1 << plot_gpu_rate) | (1 << plot_gpu_mem_rate) | (1 << plot_encoder_rate) | (1 << plot_fan_speed);

  struct gpu_info gpus[2] = {};
  snprintf(gpus[0].pdev, sizeof(gpus[0].pdev), "0000:01:00.0");
  snprintf(gpus[1].pdev, sizeof(gpus[1].pdev), "0000:02:00.0");
  LIST_HEAD(devices);
  list_add_tail(&gpus[0].list, &devices);
  list_add_tail(&gpus[1].list, &devices);
  nvtop_interface_option options = {};
  alloc_interface_options_internals(config_path, 2, &devices, &options);
  ASSERT_TRUE(load_interface_options_from_config_file(2, &options));
  EXPECT_EQ(options.gpu_specific_opts[0].to_draw, first_four);
  EXPECT_EQ(options.gpu_specific_opts[1].to_draw, first_four);
  options.process_fields_displayed = process_default_displayed_field();
  ASSERT_TRUE(save_interface_options_to_config_file(2, &options));
  free_interface_options_internals(&options);
  const char plots_text[] =
      "ShownInfo = gpuRate\nShownInfo = gpuMemRate\nShownInfo = encodeRate\nShownInfo = fanSpeed\n";
  // The device loaded is at the defaults
  EXPECT_EQ(saved_device_sections(config_path),
            std::string("\n[Device]\n") + plots_text + "\n[Device]\nPdev = 0000:09:00.0\n" + plots_text);
  EXPECT_EQ(std::remove(config_path), 0);
}

// Saving writes only the options of a device that differ from those it
// inherits: a device keeps following the defaults it did not change, also
// after a run that saved the configuration for another option.
TEST(InterfaceOptions, DeviceSectionsSaveOnlyDifferences) {
  char config_path[] = "interface-default-device-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);
  FILE *config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  // The ShowSystemMemory of the device is that of the default
  fputs("[Device]\nShowSystemMemory = true\n\n"
        "[Device]\nPdev = 0000:01:00.0\nShowSystemMemory = true\nMonitor = false\n",
        config);
  fclose(config);
  std::vector<const char *> pdevs = {"0000:01:00.0", "0000:02:00.0"};
  run_with_devices(config_path, pdevs, [](nvtop_interface_option &options) { options.sort_descending_order = false; });
  EXPECT_EQ(saved_device_sections(config_path), "\n[Device]\nShowSystemMemory = true\n\n"
                                                "[Device]\nPdev = 0000:01:00.0\nMonitor = false\n");

  // Both devices follow a default edited by hand
  std::ifstream saved_file(config_path);
  std::string saved((std::istreambuf_iterator<char>(saved_file)), std::istreambuf_iterator<char>());
  saved_file.close();
  size_t edited = saved.find("ShowSystemMemory = true");
  ASSERT_NE(edited, std::string::npos);
  saved.replace(edited, strlen("ShowSystemMemory = true"), "ShowSystemMemory = false");
  config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  fputs(saved.c_str(), config);
  fclose(config);
  struct gpu_info gpus[2] = {};
  snprintf(gpus[0].pdev, sizeof(gpus[0].pdev), "%s", pdevs[0]);
  snprintf(gpus[1].pdev, sizeof(gpus[1].pdev), "%s", pdevs[1]);
  LIST_HEAD(devices);
  list_add_tail(&gpus[0].list, &devices);
  list_add_tail(&gpus[1].list, &devices);
  nvtop_interface_option loaded = {};
  alloc_interface_options_internals(config_path, 2, &devices, &loaded);
  ASSERT_TRUE(load_interface_options_from_config_file(2, &loaded));
  EXPECT_FALSE(loaded.gpu_specific_opts[0].show_system_memory);
  EXPECT_FALSE(loaded.gpu_specific_opts[1].show_system_memory);
  EXPECT_TRUE(loaded.gpu_specific_opts[0].doNotMonitor);
  EXPECT_FALSE(loaded.gpu_specific_opts[1].doNotMonitor);
  free_interface_options_internals(&loaded);
  EXPECT_EQ(std::remove(config_path), 0);
}

// A device changed in the setup window gets a section with the options that
// differ from the defaults, the defaults of nvtop included, and loses it once
// they are back to them.
TEST(InterfaceOptions, SetupChangesAreSavedAsDifferences) {
  char config_path[] = "interface-default-device-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);
  std::vector<const char *> pdevs = {"0000:01:00.0"};
  run_with_devices(config_path, pdevs, [](nvtop_interface_option &options) { options.sort_descending_order = false; });
  EXPECT_EQ(saved_device_sections(config_path), "");

  run_with_devices(config_path, pdevs, [](nvtop_interface_option &options) {
    options.gpu_specific_opts[0].show_system_memory = true;
    options.gpu_specific_opts[0].to_draw = plot_add_draw_info(plot_gpu_temperature, plot_default_draw_info());
  });
  EXPECT_EQ(saved_device_sections(config_path),
            "\n[Device]\nPdev = 0000:01:00.0\nShowSystemMemory = true\n"
            "ShownInfo = gpuRate\nShownInfo = gpuMemRate\nShownInfo = temperature\n");

  run_with_devices(config_path, pdevs,
                   [](nvtop_interface_option &options) { options.gpu_specific_opts[0].show_system_memory = false; });
  EXPECT_EQ(saved_device_sections(config_path),
            "\n[Device]\nPdev = 0000:01:00.0\n"
            "ShownInfo = gpuRate\nShownInfo = gpuMemRate\nShownInfo = temperature\n");

  run_with_devices(config_path, pdevs, [](nvtop_interface_option &options) {
    options.gpu_specific_opts[0].to_draw = plot_default_draw_info();
  });
  EXPECT_EQ(saved_device_sections(config_path), "");
  EXPECT_EQ(std::remove(config_path), 0);
}

// Showing or hiding a plot for all devices in the setup window makes the same
// change to the defaults: the devices whose plots are then the defaults lose
// their own, and the others keep theirs. A replay leaves the defaults alone.
TEST(InterfaceOptions, PlotOfAllDevicesChangesTheDefaults) {
  char config_path[] = "interface-default-device-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);
  FILE *config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  fputs("[Device]\nPdev = 0000:02:00.0\nShownInfo = gpuRate\nShownInfo = fanSpeed\n", config);
  fclose(config);
  std::vector<const char *> pdevs = {"0000:01:00.0", "0000:02:00.0"};
  auto change_all = [](unsigned count, enum plot_information plot, bool shown) {
    return [count, plot, shown](nvtop_interface_option &options) {
      interface_options_change_plot_of_all_devices(&options, count, plot, shown);
    };
  };

  // From the defaults of nvtop
  run_with_devices(config_path, pdevs, change_all(2, plot_gpu_temperature, true));
  EXPECT_EQ(saved_device_sections(config_path),
            "\n[Device]\nShownInfo = gpuRate\nShownInfo = gpuMemRate\nShownInfo = temperature\n\n"
            "[Device]\nPdev = 0000:02:00.0\nShownInfo = gpuRate\nShownInfo = temperature\nShownInfo = fanSpeed\n");
  run_with_devices(config_path, pdevs, change_all(2, plot_gpu_mem_rate, false));
  EXPECT_EQ(saved_device_sections(config_path),
            "\n[Device]\nShownInfo = gpuRate\nShownInfo = temperature\n\n"
            "[Device]\nPdev = 0000:02:00.0\nShownInfo = gpuRate\nShownInfo = temperature\nShownInfo = fanSpeed\n");
  // The second device now has the plots of the defaults
  run_with_devices(config_path, pdevs, change_all(2, plot_fan_speed, false));
  const std::string defaults_only = "\n[Device]\nShownInfo = gpuRate\nShownInfo = temperature\n";
  EXPECT_EQ(saved_device_sections(config_path), defaults_only);

  run_with_devices(config_path, {"0000:05:00.0"}, change_all(1, plot_fan_speed, true), true);
  EXPECT_EQ(saved_device_sections(config_path), defaults_only);
  EXPECT_EQ(std::remove(config_path), 0);
}

static const enum plot_information *npu_default_plots(const struct gpu_info *, unsigned *count) {
  static const enum plot_information plots[] = {plot_gpu_rate, plot_gpu_mem_rate, plot_hvx_util_rate,
                                                plot_hmx_util_rate};
  *count = sizeof(plots) / sizeof(*plots);
  return plots;
}

// Undoing a change of a plot for all devices leaves the configuration without
// default plots, so that each device, as an NPU, inherits its own again.

TEST(InterfaceOptions, UndoingPlotOfAllDevicesKeepsImplicitDefaults) {
  char config_path[] = "interface-default-device-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);
  struct gpu_info gpus[2] = {};
  snprintf(gpus[0].pdev, sizeof(gpus[0].pdev), "0000:01:00.0");
  snprintf(gpus[1].pdev, sizeof(gpus[1].pdev), "0000:02:00.0");
  LIST_HEAD(devices);
  // A GPU, then an NPU
  struct gpu_vendor npu_vendor = {};
  npu_vendor.default_plots = npu_default_plots;
  gpus[1].vendor = &npu_vendor;
  list_add_tail(&gpus[0].list, &devices);
  list_add_tail(&gpus[1].list, &devices);
  nvtop_interface_option options = {};
  alloc_interface_options_internals(config_path, 2, &devices, &options);
  load_interface_options_from_config_file(2, &options);
  options.process_fields_displayed = process_default_displayed_field();
  interface_options_keep_configuration(2, &options);
  interface_options_keep_command_line(2, &options);
  interface_options_change_plot_of_all_devices(&options, 2, plot_gpu_temperature, true);
  interface_options_change_plot_of_all_devices(&options, 2, plot_gpu_temperature, false);
  EXPECT_EQ(options.gpu_specific_opts[0].to_draw, plot_default_draw_info());
  EXPECT_EQ(options.gpu_specific_opts[1].to_draw, npu_default_draw_info());
  ASSERT_TRUE(save_interface_options_to_config_file(2, &options));
  free_interface_options_internals(&options);
  // Nothing changed: the file is not written
  struct stat config_stat;
  ASSERT_EQ(stat(config_path, &config_stat), 0);
  EXPECT_EQ(config_stat.st_size, 0);
  EXPECT_EQ(std::remove(config_path), 0);
}

// A Pdev in the middle of a [Device] section starts the options of its own
// device.
TEST(InterfaceOptions, SecondPdevInDeviceSectionSwitchesDevice) {
  char config_path[] = "interface-default-device-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);
  FILE *config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  fputs("[Device]\nPdev = 0000:01:00.0\nMonitor = false\nPdev = 0000:02:00.0\nShowSystemMemory = true\n", config);
  fclose(config);
  struct gpu_info gpus[2] = {};
  snprintf(gpus[0].pdev, sizeof(gpus[0].pdev), "0000:01:00.0");
  snprintf(gpus[1].pdev, sizeof(gpus[1].pdev), "0000:02:00.0");
  LIST_HEAD(devices);
  list_add_tail(&gpus[0].list, &devices);
  list_add_tail(&gpus[1].list, &devices);
  nvtop_interface_option options = {};
  alloc_interface_options_internals(config_path, 2, &devices, &options);
  ASSERT_TRUE(load_interface_options_from_config_file(2, &options));
  EXPECT_TRUE(options.gpu_specific_opts[0].doNotMonitor);
  EXPECT_FALSE(options.gpu_specific_opts[0].show_system_memory);
  EXPECT_FALSE(options.gpu_specific_opts[1].doNotMonitor);
  EXPECT_TRUE(options.gpu_specific_opts[1].show_system_memory);
  free_interface_options_internals(&options);
  EXPECT_EQ(std::remove(config_path), 0);
}

// The options of the devices are saved by device after the run reordered
// them, and loading twice gives the same options.
TEST(InterfaceOptions, DeviceSectionsSavedAfterReordering) {
  char config_path[] = "interface-default-device-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);
  FILE *config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  fputs("[Device]\nMonitor = false\n\n[Device]\nPdev = 0000:01:00.0\nMonitor = true\n", config);
  fclose(config);
  std::vector<const char *> pdevs = {"0000:01:00.0", "0000:02:00.0"};
  run_with_devices(config_path, pdevs, [](nvtop_interface_option &options) {
    // As interface_check_and_fix_monitored_gpus puts the monitored devices first
    std::swap(options.gpu_specific_opts[0], options.gpu_specific_opts[1]);
    ASSERT_STREQ(options.gpu_specific_opts[0].linkedGpu->pdev, "0000:02:00.0");
    options.gpu_specific_opts[0].show_system_memory = true;
  });
  EXPECT_EQ(saved_device_sections(config_path), "\n[Device]\nMonitor = false\n\n"
                                                "[Device]\nPdev = 0000:01:00.0\nMonitor = true\n\n"
                                                "[Device]\nPdev = 0000:02:00.0\nShowSystemMemory = true\n");

  struct gpu_info gpus[2] = {};
  snprintf(gpus[0].pdev, sizeof(gpus[0].pdev), "%s", pdevs[0]);
  snprintf(gpus[1].pdev, sizeof(gpus[1].pdev), "%s", pdevs[1]);
  LIST_HEAD(devices);
  list_add_tail(&gpus[0].list, &devices);
  list_add_tail(&gpus[1].list, &devices);
  nvtop_interface_option loaded = {};
  alloc_interface_options_internals(config_path, 2, &devices, &loaded);
  for (int load = 0; load < 2; ++load) {
    SCOPED_TRACE(load);
    ASSERT_TRUE(load_interface_options_from_config_file(2, &loaded));
    EXPECT_FALSE(loaded.gpu_specific_opts[0].doNotMonitor);
    EXPECT_FALSE(loaded.gpu_specific_opts[0].show_system_memory);
    EXPECT_TRUE(loaded.gpu_specific_opts[1].doNotMonitor);
    EXPECT_TRUE(loaded.gpu_specific_opts[1].show_system_memory);
  }
  free_interface_options_internals(&loaded);
  EXPECT_EQ(std::remove(config_path), 0);
}

// A run that changes nothing leaves the file as written by hand, also with an
// option of a device at the value it inherits.
TEST(InterfaceOptions, UnchangedHandWrittenDeviceSectionsAreKept) {
  char config_path[] = "interface-default-device-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);
  static const char written[] = "; My settings\n[Device]\nShowSystemMemory = true\n\n"
                                "[Device]\nPdev = 0000:01:00.0\nShowSystemMemory = true\n";
  FILE *config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  fputs(written, config);
  fclose(config);
  run_with_devices(config_path, {"0000:01:00.0"}, [](nvtop_interface_option &) {});
  std::ifstream saved_file(config_path);
  std::string saved((std::istreambuf_iterator<char>(saved_file)), std::istreambuf_iterator<char>());
  EXPECT_EQ(saved, written);
  EXPECT_EQ(std::remove(config_path), 0);
}

TEST(InterfaceOptions, DefaultDeviceSectionWithoutDevices) {
  char config_path[] = "interface-default-device-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);
  FILE *config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  fputs("[Device]\nMonitor = false\nShowSystemMemory = true\n", config);
  fclose(config);
  nvtop_interface_option options = {};
  options.config_file_location = config_path;
  interface_set_process_sort(&options, process_memory);
  options.process_fields_displayed = process_default_displayed_field();
  ASSERT_TRUE(load_interface_options_from_config_file(0, &options));
  ASSERT_TRUE(save_interface_options_to_config_file(0, &options));
  std::ifstream saved_file(config_path);
  std::string saved((std::istreambuf_iterator<char>(saved_file)), std::istreambuf_iterator<char>());
  EXPECT_NE(saved.find("\n[Device]\nMonitor = false\nShowSystemMemory = true\n"), std::string::npos) << saved;
  EXPECT_EQ(saved.find("[Device]\nPdev ="), std::string::npos) << saved;
  options.config_file_location = nullptr;
  free_interface_options_internals(&options);
  EXPECT_EQ(std::remove(config_path), 0);
}

TEST(InterfaceOptions, ProcessSortSelection) {
  nvtop_interface_option options = {};
  options.process_fields_displayed = process_default_displayed_field();
  interface_set_process_sort(&options, process_memory);
  interface_toggle_process_sort(&options, process_gpu_id);
  interface_toggle_process_sort(&options, process_type);
  EXPECT_EQ(interface_process_sort_priority(&options, process_memory), 1u);
  EXPECT_EQ(interface_process_sort_priority(&options, process_gpu_id), 2u);
  EXPECT_EQ(interface_process_sort_priority(&options, process_type), 3u);
  interface_toggle_process_sort(&options, process_memory);
  EXPECT_EQ(interface_process_sort_priority(&options, process_gpu_id), 1u);
  EXPECT_EQ(interface_process_sort_priority(&options, process_type), 2u);
  interface_toggle_process_sort(&options, process_type);
  interface_toggle_process_sort(&options, process_gpu_id);
  EXPECT_EQ(options.process_sort_count, 1u); // The last key cannot be toggled off.
  EXPECT_EQ(options.process_sort_fields[0], process_gpu_id);
  interface_toggle_process_sort(&options, process_enc_rate); // Hidden fields cannot be selected.
  EXPECT_EQ(options.process_sort_count, 1u);

  options.process_fields_displayed = (1 << process_field_count) - 1;
  interface_set_process_sort(&options, process_pid);
  for (int field = process_user; field < process_field_count; ++field)
    interface_toggle_process_sort(&options, static_cast<enum process_field>(field));
  EXPECT_EQ(options.process_sort_count, static_cast<unsigned>(process_field_count));
  EXPECT_EQ(interface_process_sort_priority(&options, process_command), 13u);
  options.process_fields_displayed = process_remove_field_to_display(process_gpu_id, options.process_fields_displayed);
  interface_normalize_process_sort(&options, options.process_fields_displayed);
  EXPECT_EQ(options.process_sort_count, 12u);
  EXPECT_EQ(interface_process_sort_priority(&options, process_gpu_id), 0u);
  EXPECT_EQ(interface_process_sort_priority(&options, process_type), 3u);
  EXPECT_EQ(interface_process_sort_priority(&options, process_command), 12u);
  interface_normalize_process_sort(&options, 0);
  EXPECT_EQ(options.process_sort_count, 0u);
  interface_normalize_process_sort(&options, process_add_field_to_display(process_user, 0));
  EXPECT_EQ(options.process_sort_count, 1u);
  EXPECT_EQ(options.process_sort_fields[0], process_user);
  interface_normalize_process_sort(&options, process_add_field_to_display(process_cpu_time, 0));
  EXPECT_EQ(options.process_sort_count, 1u);
  EXPECT_EQ(options.process_sort_fields[0], process_cpu_time);
}

// The elapsed time is shown by default, the CPU time, encoder and decoder
// columns are left for the user to enable
TEST(InterfaceOptions, DefaultDisplayedFields) {
  process_field_displayed fields = process_default_displayed_field();
  EXPECT_TRUE(process_is_field_displayed(process_elapsed_time, fields));
  EXPECT_TRUE(process_is_field_displayed(process_cpu_usage, fields));
  EXPECT_FALSE(process_is_field_displayed(process_cpu_time, fields));
  EXPECT_FALSE(process_is_field_displayed(process_enc_rate, fields));
  EXPECT_FALSE(process_is_field_displayed(process_dec_rate, fields));
}

TEST(InterfaceOptions, ProcessSortMove) {
  nvtop_interface_option options = {};
  options.process_fields_displayed = process_default_displayed_field();
  interface_set_process_sort(&options, process_memory);
  interface_toggle_process_sort(&options, process_gpu_id);
  interface_toggle_process_sort(&options, process_cpu_usage);
  auto keys = [&] {
    return std::vector<enum process_field>(options.process_sort_fields,
                                           options.process_sort_fields + options.process_sort_count);
  };
  using V = std::vector<enum process_field>;
  interface_move_process_sort(&options, process_cpu_usage, true);
  EXPECT_EQ(keys(), (V{process_memory, process_cpu_usage, process_gpu_id}));
  interface_move_process_sort(&options, process_cpu_usage, true);
  EXPECT_EQ(keys(), (V{process_cpu_usage, process_memory, process_gpu_id}));
  // The first key cannot go higher, nor the last lower, nor an unselected one move.
  interface_move_process_sort(&options, process_cpu_usage, true);
  interface_move_process_sort(&options, process_gpu_id, false);
  interface_move_process_sort(&options, process_pid, true);
  EXPECT_EQ(keys(), (V{process_cpu_usage, process_memory, process_gpu_id}));
  interface_move_process_sort(&options, process_memory, false);
  EXPECT_EQ(keys(), (V{process_cpu_usage, process_gpu_id, process_memory}));
}

TEST(InterfaceOptions, ProcessSortConfig) {
  char config_path[] = "/tmp/interface-process-sort-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);
  nvtop_interface_option options = {};
  options.config_file_location = config_path;
  options.process_fields_displayed = process_default_displayed_field();
  interface_set_process_sort(&options, process_memory);
  for (const char *value : {"memory", "elapsedTime", "gpuId, memory , pId"}) {
    FILE *config = fopen(config_path, "w");
    ASSERT_NE(config, nullptr);
    fprintf(config, "[ProcessListOption]\nSortBy = %s\n", value);
    fclose(config);
    ASSERT_TRUE(load_interface_options_from_config_file(0, &options));
    unsigned expected_count = value[0] == 'm' || value[0] == 'e' ? 1 : 3;
    enum process_field expected_first = value[0] == 'm'   ? process_memory
                                        : value[0] == 'e' ? process_elapsed_time
                                                          : process_gpu_id;
    EXPECT_EQ(options.process_sort_count, expected_count);
    EXPECT_EQ(options.process_sort_fields[0], expected_first);
    if (expected_count == 3) {
      EXPECT_EQ(options.process_sort_fields[1], process_memory);
      EXPECT_EQ(options.process_sort_fields[2], process_pid);
    }
    ASSERT_TRUE(save_interface_options_to_config_file(0, &options));
    interface_set_process_sort(&options, process_user);
    ASSERT_TRUE(load_interface_options_from_config_file(0, &options));
    EXPECT_EQ(options.process_sort_count, expected_count);
    EXPECT_EQ(options.process_sort_fields[0], expected_first);
  }
  for (const char *value : {"gpuId,,memory", "gpuId,", ",memory", "gpuId,gpuId", "gpuId,unknown", "none,memory", ""}) {
    SCOPED_TRACE(value);
    FILE *config = fopen(config_path, "w");
    ASSERT_NE(config, nullptr);
    fprintf(config, "[ProcessListOption]\nSortBy = %s\n", value);
    fclose(config);
    ASSERT_TRUE(load_interface_options_from_config_file(0, &options));
    EXPECT_EQ(options.process_sort_count, 3u);
    EXPECT_EQ(options.process_sort_fields[0], process_gpu_id);
    EXPECT_EQ(options.process_sort_fields[1], process_memory);
    EXPECT_EQ(options.process_sort_fields[2], process_pid);
  }
  const struct {
    const char *shown;
    enum process_field expected;
  } visibility[] = {{"memory", process_memory},
                    {"cpuTime", process_cpu_time},
                    {"elapsedTime", process_elapsed_time},
                    {"user", process_user},
                    {"none", process_field_count}};
  for (const auto &entry : visibility) {
    FILE *config = fopen(config_path, "w");
    ASSERT_NE(config, nullptr);
    fprintf(config, "[ProcessListOption]\nSortBy = gpuId,memory,pId\nDisplayField = %s\n", entry.shown);
    fclose(config);
    options.process_fields_displayed = 0;
    ASSERT_TRUE(load_interface_options_from_config_file(0, &options));
    EXPECT_EQ(options.process_sort_count, entry.expected == process_field_count ? 0u : 1u);
    if (options.process_sort_count)
      EXPECT_EQ(options.process_sort_fields[0], entry.expected);
    ASSERT_TRUE(save_interface_options_to_config_file(0, &options));
    options.process_fields_displayed = 0;
    interface_set_process_sort(&options, process_pid);
    ASSERT_TRUE(load_interface_options_from_config_file(0, &options));
    EXPECT_EQ(options.process_sort_count, entry.expected == process_field_count ? 0u : 1u);
  }
  options.config_file_location = nullptr;
  free_interface_options_internals(&options);
  EXPECT_EQ(std::remove(config_path), 0);
}

TEST(InterfaceOptions, HiddenUsersConfig) {
  char config_path[] = "/tmp/interface-hidden-users-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);

  nvtop_interface_option options = {};
  options.config_file_location = config_path;
  interface_set_process_sort(&options, process_memory);
  options.process_fields_displayed = process_default_displayed_field();
  const struct {
    const char *input;
    const char *expected;
  } lists[] = {{"root,demo", "root,demo"},
               {" root ,\t demo \t", "root,demo"},
               {"demo", "demo"},
               {"", ""},
               {" \t ", ""}};
  for (const auto &entry : lists) {
    SCOPED_TRACE(entry.input);
    FILE *config = fopen(config_path, "w");
    ASSERT_NE(config, nullptr);
    fprintf(config, "[ProcessListOption]\nHideUsers = %s\n", entry.input);
    fclose(config);
    snprintf(options.hide_user_names, sizeof(options.hide_user_names), "old");
    ASSERT_TRUE(load_interface_options_from_config_file(0, &options));
    EXPECT_STREQ(options.hide_user_names, entry.expected);
    ASSERT_TRUE(save_interface_options_to_config_file(0, &options));
    snprintf(options.hide_user_names, sizeof(options.hide_user_names), "old");
    ASSERT_TRUE(load_interface_options_from_config_file(0, &options));
    EXPECT_STREQ(options.hide_user_names, entry.expected);
  }

  // The full 255-character setting must survive the INI parser's line buffer.
  std::string longest(sizeof(options.hide_user_names) - 1, 'a');
  ASSERT_TRUE(interface_set_hidden_users(&options, longest.c_str()));
  ASSERT_TRUE(save_interface_options_to_config_file(0, &options));
  options.hide_user_names[0] = '\0';
  ASSERT_TRUE(load_interface_options_from_config_file(0, &options));
  EXPECT_STREQ(options.hide_user_names, longest.c_str());

  options.config_file_location = nullptr;
  free_interface_options_internals(&options);
  EXPECT_EQ(std::remove(config_path), 0);
}

TEST(InterfaceOptions, ConfigLineEndingsAndBooleans) {
  char config_path[] = "/tmp/interface-config-lines-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);

  nvtop_interface_option options = {};
  options.config_file_location = config_path;
  // Unrecognized boolean values leave LegendValues unchanged, like other booleans.
  for (bool current : {false, true}) {
    FILE *config = fopen(config_path, "w");
    ASSERT_NE(config, nullptr);
    fprintf(config, "[ChartOption]\nLegendValues = yes\n");
    fclose(config);
    options.plot_legend_values = current;
    ASSERT_TRUE(load_interface_options_from_config_file(0, &options));
    EXPECT_EQ(options.plot_legend_values, current);
  }

  options.config_file_location = nullptr;
  free_interface_options_internals(&options);
  EXPECT_EQ(std::remove(config_path), 0);
}

static int count_ini_value_length(void *user, const char *, const char *, const char *value) {
  *static_cast<size_t *>(user) = strlen(value);
  return 1;
}

// Five metrics, after a value that is not one
static const enum plot_information *five_default_plots(const struct gpu_info *, unsigned *count) {
  static const enum plot_information plots[] = {plot_information_count, plot_gpu_temperature, plot_fan_speed,
                                                plot_gpu_rate,          plot_hvx_util_rate,   plot_hmx_util_rate};
  *count = sizeof(plots) / sizeof(*plots);
  return plots;
}

static const enum plot_information *no_default_plots(const struct gpu_info *, unsigned *count) {
  *count = 3; // Not read without plots
  return nullptr;
}

// The default plots of a device come from its backend, at most 4 of them, or
// are those of nvtop when its backend, or the snapshot it was read from,
// gives none
TEST(InterfaceOptions, DeviceDefaultPlots) {
  struct gpu_info gpu = {};
  EXPECT_EQ(plot_device_default_draw_info(&gpu), plot_default_draw_info());
  struct gpu_vendor vendor = {};
  gpu.vendor = &vendor;
  EXPECT_EQ(plot_device_default_draw_info(&gpu), plot_default_draw_info());
  vendor.default_plots = no_default_plots;
  EXPECT_EQ(plot_device_default_draw_info(&gpu), plot_default_draw_info());
  vendor.default_plots = five_default_plots;
  EXPECT_EQ(plot_device_default_draw_info(&gpu),
            (1 << plot_gpu_temperature) | (1 << plot_fan_speed) | (1 << plot_gpu_rate) | (1 << plot_hvx_util_rate));

  struct gpuinfo_imported imported = {};
  gpu.imported = &imported;
  EXPECT_EQ(plot_device_default_draw_info(&gpu), plot_default_draw_info());
  imported.has_default_plots = true;
  EXPECT_EQ(plot_device_default_draw_info(&gpu), 0);
  imported.default_plots[0] = plot_gpu_temperature;
  imported.default_plots_count = 1;
  EXPECT_EQ(plot_device_default_draw_info(&gpu), 1 << plot_gpu_temperature);
}

TEST(InterfaceOptions, IniLineFillingBuffer) {
  // A line filling the parser's buffer is complete when the input ends or only
  // its newline follows; any other continuation makes it overlong.
  const std::string prefix = "a=";
  const std::string line = prefix + std::string(INI_MAX_LINE - 1 - prefix.size(), 'v');
  for (const char *ending : {"", "\n", "\r\n"}) {
    SCOPED_TRACE(strlen(ending));
    size_t length = 0;
    EXPECT_EQ(ini_parse_string((line + ending).c_str(), count_ini_value_length, &length), 0);
    EXPECT_EQ(length, line.size() - prefix.size());
  }
  for (const char *ending : {"v", "vv\n", "\rv"}) {
    SCOPED_TRACE(ending);
    size_t length = 0;
    EXPECT_EQ(ini_parse_string((line + ending + "\nb=1\n").c_str(), count_ini_value_length, &length), 1);
    EXPECT_EQ(length, 1u); // Only b was handled.
  }
}

TEST(InterfaceOptions, IniLineFillingBufferFollowedByNul) {
  // fgets keeps NUL bytes, so the lookahead after a full buffer can look empty.
  char path[] = "/tmp/interface-ini-nul-XXXXXX";
  int fd = mkstemp(path);
  ASSERT_NE(fd, -1);
  FILE *file = fdopen(fd, "w");
  ASSERT_NE(file, nullptr);
  const std::string line = "a=" + std::string(INI_MAX_LINE - 3, 'v');
  fwrite(line.data(), 1, line.size(), file);
  fwrite("\0v\nb=1\n", 1, 7, file);
  fclose(file);
  size_t length = 0;
  EXPECT_EQ(ini_parse(path, count_ini_value_length, &length), 1);
  EXPECT_EQ(length, 1u); // Only b was handled.
  EXPECT_EQ(std::remove(path), 0);
}

static int record_ini_events(void *user, const char *section, const char *name, const char *value) {
  auto *events = static_cast<std::vector<std::string> *>(user);
  if (!name)
    events->push_back(std::string(value ? "rejected:" : "section:") + section);
  else
    events->push_back(std::string(section) + "." + name + "=" + value);
  return 1;
}

static int reject_ini_sections(void *, const char *, const char *name, const char *) { return name != nullptr; }

TEST(InterfaceOptions, IniSectionNotifications) {
  char path[] = "/tmp/interface-ini-sections-XXXXXX";
  int fd = mkstemp(path);
  ASSERT_NE(fd, -1);
  FILE *file = fdopen(fd, "w");
  ASSERT_NE(file, nullptr);
  fputs("[First]\nA = 1\n\n[Second]\n[Second]\nB = 2\n\n[Broken\nC = 3\n", file);
  fclose(file);

  file = fopen(path, "r");
  ASSERT_NE(file, nullptr);
  std::vector<std::string> events;
  EXPECT_EQ(ini_parse_file_notify_sections(file, record_ini_events, &events), 8);
  fclose(file);
  // The keys after a header without ']' belong to an unnamed section.
  const std::vector<std::string> expected = {"section:First", "First.A=1", "section:Second", "section:Second",
                                             "Second.B=2",    "section:",  "rejected:",      ".C=3"};
  EXPECT_EQ(events, expected);

  // Ordinary parsing keeps calling only for values, in the previous section as
  // upstream does.
  file = fopen(path, "r");
  ASSERT_NE(file, nullptr);
  std::vector<std::string> plain_events;
  EXPECT_EQ(ini_parse_file(file, record_ini_events, &plain_events), 8);
  fclose(file);
  const std::vector<std::string> expected_plain = {"First.A=1", "Second.B=2", "Second.C=3"};
  EXPECT_EQ(plain_events, expected_plain);

  // An error from a section notification is reported at its line.
  file = fopen(path, "r");
  ASSERT_NE(file, nullptr);
  EXPECT_EQ(ini_parse_file_notify_sections(file, reject_ini_sections, nullptr), 1);
  fclose(file);
  EXPECT_EQ(std::remove(path), 0);
}

// A start-of-line comment longer than the parser's buffer is skipped, and is
// not an error, but blanks filling the buffer may hide a key.
TEST(InterfaceOptions, IniOverlongCommentIsSkipped) {
  const std::string comment = std::string(600, ';');
  for (const std::string &line : {comment, "  # " + comment}) {
    SCOPED_TRACE(line.substr(0, 4));
    std::vector<std::string> events;
    EXPECT_EQ(ini_parse_string(("[S]\n" + line + "\nA = 1\n").c_str(), record_ini_events, &events), 0);
    const std::vector<std::string> expected = {"S.A=1"};
    EXPECT_EQ(events, expected);
  }
  std::vector<std::string> events;
  const std::string hidden_key = std::string(INI_MAX_LINE, ' ') + "B = 2";
  EXPECT_EQ(ini_parse_string(("[S]\n" + hidden_key + "\nA = 1\n").c_str(), record_ini_events, &events), 2);
  const std::vector<std::string> expected = {"S.A=1"};
  EXPECT_EQ(events, expected);
}

// A start-of-line comment longer than the parser's buffer is skipped rather
// than rejected, so it does not drop the [Device] section without Pdev.
TEST(InterfaceOptions, LongCommentKeepsDefaultDeviceSection) {
  const std::string comment = std::string(600, ';');
  char config_path[] = "interface-default-device-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);
  FILE *config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  fputs(("[Device]\n" + comment + "\nShowSystemMemory = true\n").c_str(), config);
  fclose(config);
  struct gpu_info gpu = {};
  snprintf(gpu.pdev, sizeof(gpu.pdev), "0000:01:00.0");
  LIST_HEAD(devices);
  list_add_tail(&gpu.list, &devices);
  nvtop_interface_option options = {};
  alloc_interface_options_internals(config_path, 1, &devices, &options);
  ASSERT_TRUE(load_interface_options_from_config_file(1, &options));
  EXPECT_TRUE(options.gpu_specific_opts[0].show_system_memory);
  free_interface_options_internals(&options);
  EXPECT_EQ(std::remove(config_path), 0);
}

// The keys after a section header without ']' apply to no section, rather
// than to the device of the previous one.
TEST(InterfaceOptions, KeysAfterBrokenSectionHeaderAreIgnored) {
  char config_path[] = "interface-default-device-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);
  FILE *config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  fputs("[Device]\nPdev = 0000:01:00.0\nShowSystemMemory = true\n\n[Device\nMonitor = false\n\n"
        "[Device]\nPdev = 0000:02:00.0\nShowSystemMemory = true\n",
        config);
  fclose(config);
  struct gpu_info gpus[2] = {};
  snprintf(gpus[0].pdev, sizeof(gpus[0].pdev), "0000:01:00.0");
  snprintf(gpus[1].pdev, sizeof(gpus[1].pdev), "0000:02:00.0");
  LIST_HEAD(devices);
  list_add_tail(&gpus[0].list, &devices);
  list_add_tail(&gpus[1].list, &devices);
  nvtop_interface_option options = {};
  alloc_interface_options_internals(config_path, 2, &devices, &options);
  ASSERT_TRUE(load_interface_options_from_config_file(2, &options));
  for (unsigned i = 0; i < 2; ++i) {
    SCOPED_TRACE(i);
    EXPECT_FALSE(options.gpu_specific_opts[i].doNotMonitor);
    EXPECT_TRUE(options.gpu_specific_opts[i].show_system_memory);
  }
  free_interface_options_internals(&options);
  EXPECT_EQ(std::remove(config_path), 0);
}

// A [Device] section without Pdev and with a line the parser rejected, which
// could be its Pdev, is neither applied as the defaults nor saved. With its
// Pdev, the section still applies.
TEST(InterfaceOptions, DeviceSectionWithRejectedLine) {
  char config_path[] = "interface-default-device-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);
  const std::string too_long = "Pdev = " + std::string(600, '0') + "\n";
  // A Pdev indented past the buffer of the parser
  const std::string indented = std::string(INI_MAX_LINE, ' ') + "Pdev = 0000:01:00.0\n";
  // A misspelled Pdev, or one without '=' split at the ':' of its address
  for (const std::string &rejected : {std::string("Pdev\n"), too_long, indented, std::string("Pdev 0000:01:00.0\n"),
                                      std::string("pdev = 0000:01:00.0\n"), std::string("PDev = 0000:01:00.0\n")}) {
    SCOPED_TRACE(rejected.substr(0, 20));
    FILE *config = fopen(config_path, "w");
    ASSERT_NE(config, nullptr);
    fputs(("[Device]\n" + rejected +
           "Monitor = false\n\n"
           "[Device]\nPdev = 0000:02:00.0\nUnknown\nShowSystemMemory = true\n")
              .c_str(),
          config);
    fclose(config);
    struct gpu_info gpus[2] = {};
    snprintf(gpus[0].pdev, sizeof(gpus[0].pdev), "0000:01:00.0");
    snprintf(gpus[1].pdev, sizeof(gpus[1].pdev), "0000:02:00.0");
    LIST_HEAD(devices);
    list_add_tail(&gpus[0].list, &devices);
    list_add_tail(&gpus[1].list, &devices);
    nvtop_interface_option options = {};
    alloc_interface_options_internals(config_path, 2, &devices, &options);
    ASSERT_TRUE(load_interface_options_from_config_file(2, &options));
    EXPECT_FALSE(options.gpu_specific_opts[0].doNotMonitor);
    EXPECT_FALSE(options.gpu_specific_opts[1].doNotMonitor);
    EXPECT_FALSE(options.gpu_specific_opts[0].show_system_memory);
    EXPECT_TRUE(options.gpu_specific_opts[1].show_system_memory);
    options.process_fields_displayed = process_default_displayed_field();
    ASSERT_TRUE(save_interface_options_to_config_file(2, &options));
    free_interface_options_internals(&options);
    EXPECT_EQ(saved_device_sections(config_path), "\n[Device]\nPdev = 0000:02:00.0\nShowSystemMemory = true\n");
  }
  EXPECT_EQ(std::remove(config_path), 0);
}

// Indented keys, as in a configuration edited by hand, are keys of their
// section rather than values continuing the previous key.
TEST(InterfaceOptions, IndentedKeysAreRead) {
  char config_path[] = "interface-default-device-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);
  FILE *config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  fputs("[Device]\n  ShownInfo = gpuRate\n\tShownInfo = temperature\n\n"
        "[Device]\n  Pdev = 0000:01:00.0\n  Monitor = false\n",
        config);
  fclose(config);
  struct gpu_info gpus[2] = {};
  snprintf(gpus[0].pdev, sizeof(gpus[0].pdev), "0000:01:00.0");
  snprintf(gpus[1].pdev, sizeof(gpus[1].pdev), "0000:02:00.0");
  LIST_HEAD(devices);
  list_add_tail(&gpus[0].list, &devices);
  list_add_tail(&gpus[1].list, &devices);
  nvtop_interface_option options = {};
  alloc_interface_options_internals(config_path, 2, &devices, &options);
  ASSERT_TRUE(load_interface_options_from_config_file(2, &options));
  EXPECT_TRUE(options.gpu_specific_opts[0].doNotMonitor);
  EXPECT_FALSE(options.gpu_specific_opts[1].doNotMonitor);
  for (unsigned i = 0; i < 2; ++i)
    EXPECT_EQ(options.gpu_specific_opts[i].to_draw, (1 << plot_gpu_rate) | (1 << plot_gpu_temperature));
  free_interface_options_internals(&options);
  EXPECT_EQ(std::remove(config_path), 0);
}

TEST(InterfaceOptions, CommandLineFiltersAreNotSaved) {
  char config_path[] = "/tmp/interface-cli-filters-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);
  FILE *config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  // Graphics only, the opposite of the -t compute override below.
  fprintf(config, "[ProcessListOption]\nShowGraphicalProcesses = true\nShowComputeProcesses = false\n"
                  "ShowVideoProcesses = false\nShowIdleProcesses = false\nShowUnknownProcesses = false\n"
                  "FilterUser = bob\nHideUsers = root\n");
  fclose(config);

  nvtop_interface_option options = {};
  options.config_file_location = config_path;
  interface_set_process_sort(&options, process_memory);
  options.process_fields_displayed = process_default_displayed_field();
  ASSERT_TRUE(load_interface_options_from_config_file(0, &options));
  ASSERT_TRUE(options.show_graphical_processes);
  ASSERT_FALSE(options.show_compute_processes);
  ASSERT_FALSE(options.show_video_processes || options.show_idle_processes || options.show_unknown_processes);
  interface_options_keep_configuration(0, &options);
  // Override the filters as -t compute,video,idle,unknown, --user alice and -U demo do.
  options.show_graphical_processes = false;
  options.show_compute_processes = true;
  options.show_video_processes = options.show_idle_processes = options.show_unknown_processes = true;
  ASSERT_TRUE(interface_set_filter_user(&options, "alice"));
  ASSERT_TRUE(interface_set_hidden_users(&options, "demo"));
  interface_options_keep_command_line(0, &options);
  ASSERT_TRUE(save_interface_options_to_config_file(0, &options));
  // The overrides stay in effect for this run.
  EXPECT_FALSE(options.show_graphical_processes);
  EXPECT_TRUE(options.show_compute_processes);
  EXPECT_TRUE(options.show_video_processes && options.show_idle_processes && options.show_unknown_processes);
  EXPECT_STREQ(options.filter_user_name, "alice");
  EXPECT_STREQ(options.hide_user_names, "demo");

  ASSERT_TRUE(load_interface_options_from_config_file(0, &options));
  EXPECT_TRUE(options.show_graphical_processes);
  EXPECT_FALSE(options.show_compute_processes);
  EXPECT_FALSE(options.show_video_processes || options.show_idle_processes || options.show_unknown_processes);
  EXPECT_STREQ(options.filter_user_name, "bob");
  EXPECT_STREQ(options.hide_user_names, "root");
  options.config_file_location = nullptr;
  free_interface_options_internals(&options);
  EXPECT_EQ(std::remove(config_path), 0);
}

TEST(InterfaceOptions, FilterUser) {
  nvtop_interface_option options = {};
  EXPECT_TRUE(interface_set_filter_user(&options, "  alice\t"));
  EXPECT_STREQ(options.filter_user_name, "alice");
  std::string longest(sizeof(options.filter_user_name) - 1, 'a');
  EXPECT_TRUE(interface_set_filter_user(&options, longest.c_str()));
  EXPECT_STREQ(options.filter_user_name, longest.c_str());
  for (const std::string &input :
       {std::string("bob demo"), std::string("bob\x01"), std::string(sizeof(options.filter_user_name), 'a')}) {
    SCOPED_TRACE(input);
    EXPECT_FALSE(interface_set_filter_user(&options, input.c_str()));
    EXPECT_STREQ(options.filter_user_name, longest.c_str());
  }
  EXPECT_TRUE(interface_set_filter_user(&options, " "));
  EXPECT_STREQ(options.filter_user_name, "");
}

TEST(InterfaceOptions, InvalidHiddenUsersConfigKeepsCurrent) {
  char config_path[] = "/tmp/interface-invalid-hidden-users-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);

  nvtop_interface_option options = {};
  options.config_file_location = config_path;
  interface_set_process_sort(&options, process_memory);
  options.process_fields_displayed = process_default_displayed_field();
  const std::vector<std::string> invalid_lists = {
      "root,,demo", ",demo", "demo,", "demo, ", "root demo", "root, \t,demo", "root\tdemo", "root\x01",
      std::string(sizeof(options.hide_user_names), 'a'),
      std::string(sizeof(options.hide_user_names) - 1, 'a') + ",demo",
      // The parser must reject the whole physical line, not accept its prefix.
      "root" + std::string(600, ' ') + "demo"};
  for (const char *current : {"", "demo"}) {
    for (const auto &input : invalid_lists) {
      SCOPED_TRACE(input);
      snprintf(options.hide_user_names, sizeof(options.hide_user_names), "%s", current);
      EXPECT_FALSE(interface_set_hidden_users(&options, input.c_str()));
      EXPECT_STREQ(options.hide_user_names, current);
      FILE *config = fopen(config_path, "w");
      ASSERT_NE(config, nullptr);
      fprintf(config, "[ProcessListOption]\nHideUsers = %s\nShowComputeProcesses = false\n", input.c_str());
      fclose(config);
      options.show_compute_processes = true;
      ASSERT_TRUE(load_interface_options_from_config_file(0, &options));
      EXPECT_STREQ(options.hide_user_names, current);
      EXPECT_FALSE(options.show_compute_processes);
    }
  }

  options.config_file_location = nullptr;
  free_interface_options_internals(&options);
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

  options.config_file_location = nullptr;
  free_interface_options_internals(&options);
  EXPECT_EQ(std::remove(config_path), 0);
}

TEST(InterfaceOptions, GraphStyleConfig) {
  char config_path[] = "interface-graph-style-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);

  nvtop_interface_option options = {};
  options.config_file_location = config_path;
  interface_set_process_sort(&options, process_memory);
  options.process_fields_displayed = process_default_displayed_field();
  options.plot_style = nvtop_plot_style_line;

  ASSERT_TRUE(save_interface_options_to_config_file(0, &options));
  options.plot_style = nvtop_plot_style_braille;
  ASSERT_TRUE(load_interface_options_from_config_file(0, &options));
  EXPECT_EQ(options.plot_style, nvtop_plot_style_line);

  options.config_file_location = nullptr;
  free_interface_options_internals(&options);
  EXPECT_EQ(std::remove(config_path), 0);
}

TEST(InterfaceOptions, MeterStyleConfig) {
  char config_path[] = "interface-meter-style-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);

  nvtop_interface_option options = {};
  options.config_file_location = config_path;
  interface_set_process_sort(&options, process_memory);
  options.process_fields_displayed = process_default_displayed_field();
  options.meter_style = nvtop_meter_style_legacy;

  ASSERT_TRUE(save_interface_options_to_config_file(0, &options));
  options.meter_style = nvtop_meter_style_graphical;
  ASSERT_TRUE(load_interface_options_from_config_file(0, &options));
  EXPECT_EQ(options.meter_style, nvtop_meter_style_legacy);

  options.config_file_location = nullptr;
  free_interface_options_internals(&options);
  EXPECT_EQ(std::remove(config_path), 0);
}

TEST(InterfaceOptions, SriovDetailsConfig) {
  char config_path[] = "interface-sriov-details-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);

  nvtop_interface_option options = {};
  options.config_file_location = config_path;
  interface_set_process_sort(&options, process_memory);
  options.process_fields_displayed = process_default_displayed_field();
  options.sriov_details = nvtop_sriov_details_compact;

  ASSERT_TRUE(save_interface_options_to_config_file(0, &options));
  options.sriov_details = nvtop_sriov_details_full;
  ASSERT_TRUE(load_interface_options_from_config_file(0, &options));
  EXPECT_EQ(options.sriov_details, nvtop_sriov_details_compact);

  // An unknown value keeps the current one
  FILE *config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  fprintf(config, "[HeaderOption]\nSriovDetails = garbage\n");
  fclose(config);
  ASSERT_TRUE(load_interface_options_from_config_file(0, &options));
  EXPECT_EQ(options.sriov_details, nvtop_sriov_details_compact);

  options.config_file_location = nullptr;
  free_interface_options_internals(&options);
  EXPECT_EQ(std::remove(config_path), 0);
}

TEST(InterfaceOptions, ProcessTreeConfig) {
  char config_path[] = "interface-process-tree-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);

  nvtop_interface_option options = {};
  options.config_file_location = config_path;
  interface_set_process_sort(&options, process_memory);
  options.process_fields_displayed = process_default_displayed_field();
  options.process_tree = nvtop_process_tree_always;

  ASSERT_TRUE(save_interface_options_to_config_file(0, &options));
  FILE *config = fopen(config_path, "r");
  ASSERT_NE(config, nullptr);
  char line[256];
  bool saved = false;
  while (fgets(line, sizeof(line), config))
    saved = saved || strcmp(line, "ProcessTree = Always\n") == 0;
  fclose(config);
  EXPECT_TRUE(saved);
  options.process_tree = nvtop_process_tree_auto;
  ASSERT_TRUE(load_interface_options_from_config_file(0, &options));
  EXPECT_EQ(options.process_tree, nvtop_process_tree_always);

  // An unknown value keeps the current one
  config = fopen(config_path, "w");
  ASSERT_NE(config, nullptr);
  fprintf(config, "[ProcessListOption]\nProcessTree = garbage\n");
  fclose(config);
  ASSERT_TRUE(load_interface_options_from_config_file(0, &options));
  EXPECT_EQ(options.process_tree, nvtop_process_tree_always);

  options.config_file_location = nullptr;
  free_interface_options_internals(&options);
  EXPECT_EQ(std::remove(config_path), 0);
}

TEST(InterfaceOptions, MeterLevelsAndEffectiveLoadConfig) {
  char config_path[] = "interface-meter-levels-XXXXXX";
  int fd = mkstemp(config_path);
  ASSERT_NE(fd, -1);
  close(fd);

  nvtop_interface_option options = {};
  options.config_file_location = config_path;
  interface_set_process_sort(&options, process_memory);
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

  options.config_file_location = nullptr;
  free_interface_options_internals(&options);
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

  options.config_file_location = nullptr;
  free_interface_options_internals(&options);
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

  options.config_file_location = nullptr;
  free_interface_options_internals(&options);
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

static std::vector<struct gpu_info *> paced_devices;

static void record_start_pacing(struct gpu_info *device, nvtop_time start) {
  (void)start;
  paced_devices.push_back(device);
}

TEST(InterfaceOptions, NewlyMonitoredGpusStartPacing) {
  // A device starts being refreshed when it becomes monitored, not each time
  // the monitored devices are checked
  struct gpu_vendor vendor = {};
  vendor.start_pacing = record_start_pacing;
  struct gpu_info first = {}, second = {};
  first.vendor = second.vendor = &vendor;

  LIST_HEAD(monitored_gpus);
  LIST_HEAD(non_monitored_gpus);
  list_add_tail(&first.list, &monitored_gpus);
  list_add_tail(&second.list, &non_monitored_gpus);

  nvtop_interface_option options = {};
  options.gpu_specific_opts = static_cast<nvtop_interface_gpu_opts *>(calloc(2, sizeof(*options.gpu_specific_opts)));
  ASSERT_NE(options.gpu_specific_opts, nullptr);
  options.gpu_specific_opts[1].doNotMonitor = true;
  paced_devices.clear();
  EXPECT_EQ(interface_check_and_fix_monitored_gpus(2, &monitored_gpus, &non_monitored_gpus, &options), 1u);
  EXPECT_TRUE(paced_devices.empty());

  options.gpu_specific_opts[1].doNotMonitor = false;
  EXPECT_EQ(interface_check_and_fix_monitored_gpus(2, &monitored_gpus, &non_monitored_gpus, &options), 2u);
  ASSERT_EQ(paced_devices.size(), 1u);
  EXPECT_EQ(paced_devices[0], &second);
  EXPECT_EQ(interface_check_and_fix_monitored_gpus(2, &monitored_gpus, &non_monitored_gpus, &options), 2u);
  EXPECT_EQ(paced_devices.size(), 1u);

  // Every device unmonitored: the first one is monitored anyway
  options.gpu_specific_opts[0].doNotMonitor = options.gpu_specific_opts[1].doNotMonitor = true;
  EXPECT_EQ(interface_check_and_fix_monitored_gpus(2, &monitored_gpus, &non_monitored_gpus, &options), 1u);
  ASSERT_EQ(paced_devices.size(), 2u);
  EXPECT_EQ(paced_devices[1], &first);

  free(options.gpu_specific_opts);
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
