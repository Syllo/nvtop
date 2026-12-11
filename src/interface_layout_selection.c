#include "nvtop/interface_layout_selection.h"
#include "nvtop/interface.h"
#include "nvtop/interface_options.h"

#include <assert.h>
#include <float.h>
#include <stdbool.h>
#include <stddef.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define max(a, b) ((a) > (b) ? (a) : (b))
#define min(a, b) ((a) < (b) ? (a) : (b))

static unsigned min_rows_taken_by_process(unsigned rows, unsigned num_devices) {
  return 1 + max(5, min(rows / 4, num_devices * 3));
}

static const unsigned cols_needed_box_drawing = 5;
static const unsigned min_plot_rows = 7;
// Charts are readable from this height: the compact layout only adds a chart
// row when every row keeps it, and the grouped layout prefers it.
static const unsigned preferred_plot_rows = 11;
static unsigned min_plot_cols(unsigned num_data_info_to_plot) {
  return cols_needed_box_drawing + 10 * num_data_info_to_plot;
}
// Each line of a chart gets (width - cols_needed_box_drawing) / lines columns
// of history, at least min_series_cols. The grouped layout prefers more of
// them to taller charts, up to wide_series_cols: twice the inner rows of a
// chart of the preferred height, about square as a cell is twice as tall as
// wide.
static const unsigned min_series_cols = 10;
static const unsigned wide_series_cols = 2 * (preferred_plot_rows - 2);

// The grouped layout is made of bands stacked from top to bottom. A band is a
// row of charts with the headers of their devices directly above them, in
// header columns of equal width. A unit is either a chart with the devices it
// plots, or a device without a chart, which only needs room for its header.
// Headers stack in device order in their column.
//
// A band places its units in one of two ways:
// - split: each header column holds consecutive units, their charts sharing
//   the column width, so headers span exactly the charts below them;
// - centered: the charts share the whole band width, and each header goes to
//   the column above the center of its chart. It fits charts too wide to be
//   split between the header columns (three charts below two headers).
struct band_unit {
  unsigned first_device, device_count; // Consecutive devices whose headers sit above the unit
  unsigned metrics;                    // Lines of the chart, 0 for a device without one
};

enum band_mode { band_split, band_centered, band_mode_count };

// How the units of a band are placed
struct band_choice {
  enum band_mode mode;
  unsigned columns; // Header columns
  unsigned stack;   // Most headers stacked in a column
  bool has_chart;
  bool usable; // False when no placement of the band meets the preferences
};

// Preferences about the headers of devices without a chart, from the
// strongest. Each layout tier keeps the preferences of its bits.
enum {
  // Its header does not stack above the chart of an earlier device: below
  // the headers, the charts are read in device order, so it would seem to
  // own that chart.
  band_prefer_chartless_before_chart = 1 << 2,
  // Its charts keep the history columns asked for (see choose_band)
  band_prefer_wide_charts = 1 << 1,
  // In a band with charts, its header is not in a column without one, which
  // would leave the chart space below it empty.
  band_prefer_no_empty_column = 1 << 0,
  band_tier_count = 8,
};

struct band_plan {
  unsigned bands;
  unsigned first_unit[MAX_CHARTS + 1]; // Units of band b are [first_unit[b], first_unit[b + 1])
  struct band_choice band[MAX_CHARTS];
  unsigned header_rows; // Rows of all the header blocks, gaps excluded
  unsigned gap_rows;    // Blank rows separating stacked headers and bands, when headers stack
  unsigned plot_bands;  // Bands with at least one chart
};

// Where the units of a band go
struct band_geometry {
  unsigned columns;                 // Header columns of the band
  unsigned unit_column[MAX_CHARTS]; // Header column of each unit
  unsigned chart_x[MAX_CHARTS], chart_slot[MAX_CHARTS];
  unsigned stack; // Most headers stacked in a column
  bool has_chart;
  bool chartless_after_chart; // A header without chart stacks above an earlier device's chart only
  bool empty_column;          // A column of headers without charts, in a band with charts
  unsigned series_cols;       // History columns of the narrowest line, UINT_MAX without chart
};

static unsigned band_charts(const struct band_unit *units, unsigned unit_count) {
  unsigned charts = 0;
  for (unsigned i = 0; i < unit_count; ++i)
    charts += units[i].metrics > 0;
  return charts;
}

// Number of items given to the part of index `part` when `count` items are
// balanced across `parts` parts, the first parts taking the extra ones.
static unsigned balanced_share(unsigned count, unsigned parts, unsigned part) {
  return count / parts + (part < count % parts);
}

static unsigned balanced_start(unsigned count, unsigned parts, unsigned part) {
  return part * (count / parts) + min(part, count % parts);
}

static unsigned column_x(unsigned cols, unsigned columns, unsigned column) { return cols * column / columns; }

// Share [x, end) between the charts of units [first, last), in proportion to
// their lines, the last chart taking what is left. False if a chart would be
// narrower than its minimum.
static bool share_chart_width(const struct band_unit *units, unsigned first, unsigned last, unsigned x, unsigned end,
                              struct band_geometry *geometry, unsigned first_unit) {
  unsigned charts = band_charts(&units[first], last - first), lines = 0;
  for (unsigned i = first; i < last; ++i)
    lines += units[i].metrics;
  if (!charts)
    return true;
  if (end - x < charts * cols_needed_box_drawing + 10 * lines)
    return false;
  unsigned cols_for_lines = end - x - charts * cols_needed_box_drawing;
  for (unsigned i = first; i < last; ++i) {
    if (!units[i].metrics)
      continue;
    unsigned slot = --charts == 0 ? end - x : cols_needed_box_drawing + cols_for_lines * units[i].metrics / lines;
    geometry->chart_x[i - first_unit] = x;
    geometry->chart_slot[i - first_unit] = slot;
    x += slot;
  }
  return true;
}

static bool band_geometry(const struct band_unit *units, unsigned first_unit, unsigned unit_count, enum band_mode mode,
                          unsigned columns, unsigned device_header_cols, unsigned cols,
                          struct band_geometry *geometry) {
  columns = min(columns, unit_count);
  if (column_x(cols, columns, 1) < device_header_cols)
    return false;
  geometry->columns = columns;
  geometry->has_chart = false;
  for (unsigned i = first_unit; i < first_unit + unit_count; ++i)
    geometry->has_chart |= units[i].metrics > 0;

  if (mode == band_split) {
    for (unsigned column = 0; column < columns; ++column) {
      unsigned first = first_unit + balanced_start(unit_count, columns, column);
      unsigned last = first + balanced_share(unit_count, columns, column);
      for (unsigned i = first; i < last; ++i)
        geometry->unit_column[i - first_unit] = column;
      if (!share_chart_width(units, first, last, column_x(cols, columns, column), column_x(cols, columns, column + 1),
                             geometry, first_unit))
        return false;
    }
  } else {
    if (!share_chart_width(units, first_unit, first_unit + unit_count, 0, cols, geometry, first_unit))
      return false;
    // Headers go, in device order, to the column above the center of their
    // chart, or the next one with room. Columns hold the fewest headers that
    // fit them all, and no header goes so far right that the next ones would
    // run out of room. A device without a chart goes with the next chart, or
    // when none follows, stays in the current column (checked below).
    unsigned devices = 0, largest_unit = 0;
    for (unsigned i = first_unit; i < first_unit + unit_count; ++i) {
      devices += units[i].device_count;
      largest_unit = max(largest_unit, units[i].device_count);
    }
    unsigned capacity = max(largest_unit, (devices + columns - 1) / columns);
    // The unit of the first chart from each unit on, unit_count when none
    unsigned next_chart[MAX_CHARTS];
    for (unsigned i = unit_count, chart = unit_count; i-- > 0;) {
      if (units[first_unit + i].metrics)
        chart = i;
      next_chart[i] = chart;
    }
    unsigned column = 0, in_column = 0, devices_left = devices;
    for (unsigned i = 0; i < unit_count; ++i) {
      unsigned chart = next_chart[i];
      unsigned wanted = column;
      if (chart < unit_count) {
        // Cells x to x + slot - 1 are centered on x + (slot - 1) / 2
        wanted = (2 * geometry->chart_x[chart] + geometry->chart_slot[chart] - 1) * columns / (2 * cols);
      }
      unsigned last_possible = columns - (devices_left + capacity - 1) / capacity;
      wanted = min(max(wanted, column), max(column, last_possible));
      if (wanted != column)
        in_column = 0;
      column = wanted;
      if (in_column + units[first_unit + i].device_count > capacity && column + 1 < columns) {
        column++;
        in_column = 0;
      }
      geometry->unit_column[i] = column;
      in_column += units[first_unit + i].device_count;
      devices_left -= units[first_unit + i].device_count;
    }
    // Moving to a column with room must keep the header above its chart
    for (unsigned i = 0; i < unit_count; ++i) {
      unsigned metrics = units[first_unit + i].metrics;
      if (!metrics)
        continue;
      unsigned chart_x = geometry->chart_x[i];
      unsigned chart_end =
          chart_x + geometry->chart_slot[i] - (geometry->chart_slot[i] - cols_needed_box_drawing) % metrics;
      unsigned unit_column = geometry->unit_column[i];
      if (column_x(cols, columns, unit_column) >= chart_end || chart_x >= column_x(cols, columns, unit_column + 1))
        return false;
    }
  }

  // Where the headers of devices without a chart end up (see the band
  // preferences)
  geometry->chartless_after_chart = geometry->empty_column = false;
  geometry->series_cols = UINT_MAX;
  for (unsigned i = 0; i < unit_count; ++i)
    if (units[first_unit + i].metrics)
      geometry->series_cols = min(geometry->series_cols,
                                  (geometry->chart_slot[i] - cols_needed_box_drawing) / units[first_unit + i].metrics);
  // The last unit with a chart in each column, UINT_MAX for none
  unsigned last_chart[MAX_CHARTS];
  for (unsigned column = 0; column < columns; ++column)
    last_chart[column] = UINT_MAX;
  for (unsigned i = 0; i < unit_count; ++i)
    if (units[first_unit + i].metrics)
      last_chart[geometry->unit_column[i]] = i;
  for (unsigned i = 0; i < unit_count; ++i) {
    if (units[first_unit + i].metrics)
      continue;
    unsigned last = last_chart[geometry->unit_column[i]];
    bool column_has_chart = last != UINT_MAX;
    bool chart_follows = column_has_chart && last > i;
    geometry->chartless_after_chart |= column_has_chart && !chart_follows;
    geometry->empty_column |= !column_has_chart && geometry->has_chart;
  }

  unsigned stacked[MAX_CHARTS] = {0};
  geometry->stack = 0;
  for (unsigned i = 0; i < unit_count; ++i) {
    stacked[geometry->unit_column[i]] += units[first_unit + i].device_count;
    geometry->stack = max(geometry->stack, stacked[geometry->unit_column[i]]);
  }
  return true;
}

// Choose how to place the units of one band, for every preference tier: the
// placement stacking the fewest headers, then split bands, whose headers span
// exactly their charts, then the fewest columns, which splits the units evenly
// between them (two columns of two charts rather than three columns of two,
// one and one). False when the band does not fit the width at all.
// Whether a band placement is preferred to another, as described below
static bool band_choice_better(const struct band_choice *first, const struct band_choice *second) {
  if (first->stack != second->stack)
    return first->stack < second->stack;
  if (first->mode != second->mode)
    return first->mode < second->mode;
  return first->columns < second->columns;
}

// Tiers preferring wide charts only keep placements giving each line at least
// `series_cols` columns of history.
static bool choose_band(const struct band_unit *units, unsigned first_unit, unsigned unit_count,
                        unsigned device_header_cols, unsigned cols, unsigned series_cols,
                        struct band_choice choice[band_tier_count]) {
  for (unsigned tier = 0; tier < band_tier_count; ++tier)
    choice[tier].usable = false;
  unsigned devices = 0, charts = 0, lines = 0;
  for (unsigned i = first_unit; i < first_unit + unit_count; ++i) {
    devices += units[i].device_count;
    charts += units[i].metrics > 0;
    lines += units[i].metrics;
  }
  // The charts share at most the band width: no placement gives every line
  // more history columns than their average
  bool may_be_wide = !lines || (cols > charts * cols_needed_box_drawing &&
                                (cols - charts * cols_needed_box_drawing) / lines >= series_cols);
  for (enum band_mode mode = band_split; mode < band_mode_count; ++mode) {
    // From the most columns, which stack the fewest headers: a placement over
    // fewer columns stacks at least devices / columns of them, so once that
    // is more than every tier's choice, no placement with fewer can be better.
    for (unsigned columns = min(unit_count, cols / device_header_cols); columns > 0; --columns) {
      unsigned least_stack = (devices + columns - 1) / columns;
      bool may_be_better = false;
      for (unsigned tier = 0; tier < band_tier_count; ++tier)
        may_be_better |= (may_be_wide || !(tier & band_prefer_wide_charts)) &&
                         (!choice[tier].usable || least_stack <= choice[tier].stack);
      if (!may_be_better)
        break;
      struct band_geometry geometry;
      if (!band_geometry(units, first_unit, unit_count, mode, columns, device_header_cols, cols, &geometry))
        continue;
      struct band_choice candidate = {mode, columns, geometry.stack, geometry.has_chart, true};
      for (unsigned tier = 0; tier < band_tier_count; ++tier) {
        if (((tier & band_prefer_chartless_before_chart) && geometry.chartless_after_chart) ||
            ((tier & band_prefer_no_empty_column) && geometry.empty_column) ||
            ((tier & band_prefer_wide_charts) && geometry.series_cols < series_cols) ||
            (choice[tier].usable && !band_choice_better(&candidate, &choice[tier])))
          continue;
        choice[tier] = candidate;
      }
    }
  }
  return choice[0].usable;
}

// The placement of every band of consecutive units, for the current units.
// Kept out of the stack for its size: the layout is only computed from the
// interface thread.
static struct band_workspace {
  struct band_choice choice[MAX_CHARTS][MAX_CHARTS + 1][band_tier_count]; // Band of units [i, end)
  unsigned longest[MAX_CHARTS];                                           // Most units fitting a band starting at i
  unsigned rows[MAX_CHARTS + 1][MAX_CHARTS + 1]; // Rows placing units [i, unit_count) in b bands
  unsigned next[MAX_CHARTS + 1][MAX_CHARTS + 1]; // First unit after the first of those bands
  unsigned series_cols;                          // History columns of the choices, 0 before any
} band_workspace;

static void choose_all_bands(const struct band_unit *units, unsigned unit_count, unsigned device_header_cols,
                             unsigned cols, unsigned series_cols) {
  if (band_workspace.series_cols == series_cols)
    return;
  band_workspace.series_cols = series_cols;
  for (unsigned i = 0; i < unit_count; ++i) {
    // A band that does not fit the width cannot fit with more units: every
    // placement needs at least the sum of the minimum chart widths. A band
    // missing a preference may still have a longer one meeting it.
    unsigned end = i + 1;
    while (end <= unit_count &&
           choose_band(units, i, end - i, device_header_cols, cols, series_cols, band_workspace.choice[i][end]))
      end++;
    band_workspace.longest[i] = end - 1 - i;
  }
}

// Split the units into the fewest consecutive bands of at most `band_units`
// units each (and at least the bands they need) using at most `available_rows`
// rows, with charts of the given height. Chart widths decide which units can
// share a band, so bands can be uneven (a band of two narrow charts above two
// bands with a wide one each). Each band count keeps the split using the
// fewest rows; on a tie, earlier bands take more units (three above two).
static bool plan_bands(unsigned unit_count, unsigned band_units, unsigned tier, unsigned plot_rows,
                       unsigned device_header_rows, unsigned available_rows, struct band_plan *plan) {
  struct band_workspace *w = &band_workspace;
  for (unsigned i = 0; i <= unit_count; ++i)
    w->rows[0][i] = i == unit_count ? 0 : UINT_MAX;
  unsigned bands = 0;
  for (unsigned b = 1; b <= unit_count; ++b) {
    for (unsigned i = 0; i < unit_count; ++i) {
      w->rows[b][i] = UINT_MAX;
      for (unsigned end = i + min(band_units, w->longest[i]); end > i; --end) {
        const struct band_choice *choice = &w->choice[i][end][tier];
        if (w->rows[b - 1][end] == UINT_MAX || !choice->usable)
          continue;
        unsigned band_rows = choice->stack * device_header_rows + (choice->has_chart ? plot_rows : 0);
        if (w->rows[b - 1][end] + band_rows < w->rows[b][i]) {
          w->rows[b][i] = w->rows[b - 1][end] + band_rows;
          w->next[b][i] = end;
        }
      }
    }
    w->rows[b][unit_count] = UINT_MAX;
    if (b * band_units >= unit_count && w->rows[b][0] <= available_rows) {
      bands = b;
      break;
    }
  }
  if (!bands)
    return false;
  plan->bands = bands;
  plan->header_rows = plan->gap_rows = plan->plot_bands = 0;
  bool stacked = false;
  for (unsigned b = 0, i = 0; b < bands; ++b) {
    unsigned end = w->next[bands - b][i];
    plan->first_unit[b] = i;
    plan->band[b] = w->choice[i][end][tier];
    plan->header_rows += plan->band[b].stack * device_header_rows;
    plan->gap_rows += plan->band[b].stack - 1;
    plan->plot_bands += plan->band[b].has_chart;
    stacked |= plan->band[b].stack > 1;
    i = end;
  }
  plan->first_unit[bands] = unit_count;
  // Stacked headers have no border of their own: separate them, and the
  // bands, by a blank row. Headers side by side are kept as they are.
  plan->gap_rows = stacked ? plan->gap_rows + bands - 1 : 0;
  return true;
}

// Merge the two closest charts drawing the fewest lines together, within the
// limit of lines per chart. Ties merge the charts at the end of the list. The
// devices without a chart between them go with the merged chart.
static bool merge_band_units(struct band_unit *units, unsigned *unit_count) {
  unsigned best = UINT_MAX, best_next = 0, best_lines = UINT_MAX;
  for (unsigned i = 0; i < *unit_count; ++i) {
    if (!units[i].metrics)
      continue;
    unsigned next = i + 1;
    while (next < *unit_count && !units[next].metrics)
      next++;
    if (next == *unit_count)
      break;
    unsigned lines = units[i].metrics + units[next].metrics;
    if (lines <= MAX_LINES_PER_PLOT && lines <= best_lines) {
      best = i;
      best_next = next;
      best_lines = lines;
    }
  }
  if (best == UINT_MAX)
    return false;
  for (unsigned i = best + 1; i <= best_next; ++i)
    units[best].device_count += units[i].device_count;
  units[best].metrics = best_lines;
  memmove(&units[best + 1], &units[best_next + 1], (*unit_count - best_next - 1) * sizeof(*units));
  *unit_count -= best_next - best;
  return true;
}

// The header columns of a band, left to right: the position and width of
// the headers in each. Returns how many there are.
static unsigned band_header_columns(const struct band_unit *units, const struct band_plan *plan, unsigned band,
                                    const struct window_position *device_positions, unsigned x[MAX_CHARTS],
                                    unsigned width[MAX_CHARTS]) {
  unsigned count = 0;
  unsigned first_device = units[plan->first_unit[band]].first_device;
  const struct band_unit *last = &units[plan->first_unit[band + 1] - 1];
  for (unsigned dev = first_device; dev < last->first_device + last->device_count; ++dev) {
    unsigned i = 0;
    while (i < count && x[i] < device_positions[dev].posX)
      i++;
    if (i < count && x[i] == device_positions[dev].posX)
      continue;
    memmove(&x[i + 1], &x[i], (count - i) * sizeof(*x));
    memmove(&width[i + 1], &width[i], (count - i) * sizeof(*width));
    x[i] = device_positions[dev].posX;
    width[i] = device_positions[dev].sizeX;
    count++;
  }
  return count;
}

// A band of headers without charts has nothing below it to give its headers
// a width: they would stretch over the whole band, their meters lined up with
// nothing. Give them the columns of the nearest band with charts, the next
// one or else the previous one, so they start the same column grid.
static void align_header_only_bands(const struct band_unit *units, const struct band_plan *plan,
                                    struct window_position *device_positions) {
  for (unsigned band = 0; band < plan->bands; ++band) {
    if (plan->band[band].has_chart)
      continue;
    unsigned neighbor = band + 1;
    while (neighbor < plan->bands && !plan->band[neighbor].has_chart)
      neighbor++;
    if (neighbor == plan->bands) {
      neighbor = band;
      while (neighbor-- > 0 && !plan->band[neighbor].has_chart) {
      }
      if (neighbor >= plan->bands)
        continue;
    }
    unsigned own_x[MAX_CHARTS], own_width[MAX_CHARTS], x[MAX_CHARTS], width[MAX_CHARTS];
    unsigned own_columns = band_header_columns(units, plan, band, device_positions, own_x, own_width);
    unsigned columns = band_header_columns(units, plan, neighbor, device_positions, x, width);
    if (own_columns > columns)
      continue;
    unsigned first_device = units[plan->first_unit[band]].first_device;
    const struct band_unit *last = &units[plan->first_unit[band + 1] - 1];
    for (unsigned dev = first_device; dev < last->first_device + last->device_count; ++dev) {
      unsigned column = 0;
      while (own_x[column] != device_positions[dev].posX)
        column++;
      device_positions[dev].posX = x[column];
      device_positions[dev].sizeX = width[column];
    }
  }
}

static void place_bands(const struct band_unit *units, const struct band_plan *plan, unsigned plot_rows,
                        unsigned extra_rows, bool gaps, unsigned device_header_rows, unsigned device_header_cols,
                        unsigned cols, const nvtop_interface_gpu_opts *gpu_opts,
                        struct window_position *device_positions, unsigned *num_plots,
                        struct window_position plot_positions[MAX_CHARTS], unsigned *map_device_to_plot,
                        unsigned *pos_y, unsigned *first_plot_y) {
  unsigned y = 0, plot_band = 0;
  *num_plots = 0;
  for (unsigned band = 0; band < plan->bands; ++band) {
    if (band && gaps)
      y++;
    unsigned first_unit = plan->first_unit[band];
    unsigned band_units = plan->first_unit[band + 1] - first_unit;
    enum band_mode mode = plan->band[band].mode;
    struct band_geometry geometry;
    band_geometry(units, first_unit, band_units, mode, plan->band[band].columns, device_header_cols, cols, &geometry);
    unsigned plot_y = y + geometry.stack * device_header_rows + (gaps ? geometry.stack - 1 : 0);
    unsigned height = 0;
    if (geometry.has_chart) {
      // Spare rows go to the last chart bands, one each, when no process list takes them
      height = plot_rows + (plot_band >= plan->plot_bands - extra_rows);
      plot_band++;
    }
    if (band == 0)
      *first_plot_y = plot_y;

    unsigned header_y[MAX_CHARTS], charts_end[MAX_CHARTS];
    for (unsigned column = 0; column < geometry.columns; ++column) {
      header_y[column] = y;
      charts_end[column] = column_x(cols, geometry.columns, column);
    }
    for (unsigned i = 0; i < band_units; ++i) {
      const struct band_unit *unit = &units[first_unit + i];
      unsigned column = geometry.unit_column[i];
      unsigned plot = UINT_MAX;
      if (unit->metrics) {
        // Narrow each chart so its lines get the same number of columns, the
        // leftover cells staying in the band.
        unsigned slot = geometry.chart_slot[i];
        unsigned width = slot - (slot - cols_needed_box_drawing) % unit->metrics;
        plot = (*num_plots)++;
        plot_positions[plot] = (struct window_position){geometry.chart_x[i], plot_y, width, height};
        charts_end[column] = max(charts_end[column], geometry.chart_x[i] + width);
      }
      for (unsigned dev = unit->first_device; dev < unit->first_device + unit->device_count; ++dev) {
        device_positions[dev] =
            (struct window_position){column_x(cols, geometry.columns, column), header_y[column], 0, device_header_rows};
        // A merged chart also holds the headers of the devices without a
        // chart between its own, which still draw nothing in it
        map_device_to_plot[dev] = plot_count_draw_info(gpu_opts[dev].to_draw) ? plot : UINT_MAX;
        header_y[column] += device_header_rows + gaps;
      }
    }
    // Split headers span the charts below them, or their whole column when
    // the header needs more room than the narrowed charts leave. Centered
    // headers take their whole column.
    for (unsigned i = 0; i < band_units; ++i) {
      const struct band_unit *unit = &units[first_unit + i];
      unsigned column = geometry.unit_column[i];
      unsigned x = column_x(cols, geometry.columns, column);
      unsigned width = column_x(cols, geometry.columns, column + 1) - x;
      if (mode == band_split && charts_end[column] - x >= device_header_cols)
        width = charts_end[column] - x;
      for (unsigned dev = unit->first_device; dev < unit->first_device + unit->device_count; ++dev)
        device_positions[dev].sizeX = width;
    }
    y = plot_y + height;
  }
  align_header_only_bands(units, plan, device_positions);
  *pos_y = y;
}

static unsigned most_units_per_band(unsigned unit_count) {
  unsigned most = 0;
  for (unsigned i = 0; i < unit_count; ++i)
    most = max(most, band_workspace.longest[i]);
  return most;
}

// The band tier giving each line the history columns asked for, with or
// without keeping headers of devices without a chart off earlier charts
static unsigned wide_tier(bool before_chart) {
  return (before_chart ? band_prefer_chartless_before_chart : 0) | band_prefer_wide_charts;
}

// Whether the bands fit the rows with charts of the minimum height, giving
// each line at least `series_cols` columns of history under wide_tier. Both
// tiers are known from one placement of the bands: `known` caches them, by
// history columns, for the current units (bit 2 set once known).
static bool bands_fit(const struct band_unit *units, unsigned unit_count, unsigned device_header_cols, unsigned cols,
                      unsigned series_cols, bool before_chart, unsigned device_header_rows, unsigned available_rows,
                      unsigned char known[wide_series_cols + 1]) {
  if (!known[series_cols]) {
    choose_all_bands(units, unit_count, device_header_cols, cols, series_cols);
    struct band_plan plan;
    known[series_cols] = 4;
    for (unsigned before = 0; before < 2; ++before)
      if (plan_bands(unit_count, most_units_per_band(unit_count), wide_tier(before), min_plot_rows, device_header_rows,
                     available_rows, &plan))
        known[series_cols] |= 1 << before;
  }
  return known[series_cols] >> before_chart & 1;
}

// A lower bound on the rows of any band layout of these units: a band holds
// at most cols / device_header_cols headers side by side, and its charts at
// their minimum width side by side, each chart band being at least
// min_plot_rows high.
static unsigned band_rows_lower_bound(const struct band_unit *units, unsigned unit_count, unsigned devices_count,
                                      unsigned device_header_rows, unsigned device_header_cols, unsigned cols) {
  unsigned headers_per_row = cols / device_header_cols;
  unsigned chart_cols = 0;
  for (unsigned i = 0; i < unit_count; ++i)
    if (units[i].metrics)
      chart_cols += min_plot_cols(units[i].metrics);
  unsigned header_rows = (devices_count + headers_per_row - 1) / headers_per_row * device_header_rows;
  return header_rows + (chart_cols + cols - 1) / cols * min_plot_rows;
}

// Choose the band layout, in order of preference:
// 1. the fewest merged charts, so every device keeps its own chart if possible;
// 2. the most history columns for the narrowest line, up to wide_series_cols;
// 3. charts as tall as possible, up to their preferred height;
// 4. the fewest units per band, so devices stack before going side by side,
//    then the fewest bands;
// 5. the fewest stacked header rows (see plan_bands and choose_band).
static bool compute_band_layout(unsigned devices_count, unsigned device_header_rows, unsigned device_header_cols,
                                unsigned rows, unsigned cols, const nvtop_interface_gpu_opts *gpu_opts,
                                process_field_displayed process_displayed, struct window_position *device_positions,
                                unsigned *num_plots, struct window_position plot_positions[MAX_CHARTS],
                                unsigned *map_device_to_plot, struct window_position *process_position,
                                struct window_position *setup_position, bool process_win_hide, unsigned fewest_charts) {
  if (!device_header_rows || !device_header_cols || !cols || devices_count > MAX_CHARTS)
    return false;
  // A terminal narrower than a header clips it, as in the compact layout:
  // place the header as if it fit, then give it its full width.
  unsigned full_header_cols = device_header_cols;
  device_header_cols = min(device_header_cols, cols);
  struct band_unit units[MAX_CHARTS];
  unsigned unit_count = 0;
  for (unsigned i = 0; i < devices_count; ++i)
    units[unit_count++] = (struct band_unit){i, 1, plot_count_draw_info(gpu_opts[i].to_draw)};
  if (!band_charts(units, unit_count))
    return false;

  bool show_processes = !process_win_hide && process_field_displayed_count(process_displayed);
  unsigned process_rows = show_processes ? min_rows_taken_by_process(rows, devices_count) : 0;
  struct band_plan plan;
  unsigned height_class = 0;
  bool found = false;
  do {
    band_workspace.series_cols = 0; // The units changed
    unsigned char known[wide_series_cols + 1];
    memset(known, 0, sizeof(known));
    // Placing every band is the costly part: skip the merge levels where no
    // band layout can fit, as the search would find none either.
    if (band_rows_lower_bound(units, unit_count, devices_count, device_header_rows, device_header_cols, cols) +
            process_rows <=
        rows) {
      // Headers of devices without a chart preferably stay off the charts of
      // earlier devices, before the history columns and chart heights; and
      // preferably do not leave chart space empty, after them. Each gives way
      // when nothing fits. Every chart keeps the minimum history columns, so
      // the last history tier accepts any placement.
      for (unsigned before_chart = 2; before_chart-- > 0 && !found && rows >= process_rows;) {
        // Asking for fewer history columns only adds placements, which never
        // need more rows: search the most columns fitting at the minimum
        // height, which wide terminals usually reach.
        unsigned series_cols = wide_series_cols, too_wide = wide_series_cols + 1;
        if (!bands_fit(units, unit_count, device_header_cols, cols, wide_series_cols, before_chart, device_header_rows,
                       rows - process_rows, known)) {
          if (!bands_fit(units, unit_count, device_header_cols, cols, min_series_cols, before_chart, device_header_rows,
                         rows - process_rows, known))
            continue;
          series_cols = min_series_cols;
          too_wide = wide_series_cols;
        }
        while (series_cols + 1 < too_wide) {
          unsigned middle = (series_cols + too_wide) / 2;
          if (bands_fit(units, unit_count, device_header_cols, cols, middle, before_chart, device_header_rows,
                        rows - process_rows, known))
            series_cols = middle;
          else
            too_wide = middle;
        }
        choose_all_bands(units, unit_count, device_header_cols, cols, series_cols);
        unsigned most_band_units = most_units_per_band(unit_count);
        for (unsigned height = preferred_plot_rows; height >= min_plot_rows && !found; --height) {
          for (unsigned no_empty = 2; no_empty-- > 0 && !found;) {
            unsigned tier = wide_tier(before_chart) | (no_empty ? band_prefer_no_empty_column : 0);
            // Larger bands never need more rows: when the largest do not fit, none do
            if (!plan_bands(unit_count, most_band_units, tier, height, device_header_rows, rows - process_rows, &plan))
              continue;
            // The fewest units per band first, then the fewest bands holding them
            // (two bands of two rather than 2, 1, 1, unless the widths need it).
            for (unsigned band_units = 1; band_units <= most_band_units && !found; ++band_units)
              found = plan_bands(unit_count, band_units, tier, height, device_header_rows, rows - process_rows, &plan);
            height_class = height;
          }
        }
      }
    }
    // Merge only as far as the compact layout does: past it, keeping every
    // chart with the headers on top is preferred
  } while (!found && band_charts(units, unit_count) > fewest_charts && merge_band_units(units, &unit_count));
  if (!found)
    return false;

  // Gaps only take rows the charts do not need to keep their height
  bool gaps = plan.gap_rows && plan.header_rows + plan.gap_rows + plan.plot_bands * height_class + process_rows <= rows;
  unsigned plot_area = rows - process_rows - plan.header_rows - (gaps ? plan.gap_rows : 0);
  unsigned plot_rows = plot_area / plan.plot_bands;
  if (show_processes)
    plot_rows = min(plot_rows, 23u);
  // Charts share the same height. The rows left go to the process list, or
  // to the last chart bands when there is none.
  unsigned extra_rows = show_processes ? 0 : plot_area - plot_rows * plan.plot_bands;

  unsigned pos_y, first_plot_y;
  place_bands(units, &plan, plot_rows, extra_rows, gaps, device_header_rows, device_header_cols, cols, gpu_opts,
              device_positions, num_plots, plot_positions, map_device_to_plot, &pos_y, &first_plot_y);
  for (unsigned i = 0; i < devices_count; ++i)
    device_positions[i].sizeX = max(device_positions[i].sizeX, full_header_cols);
  *process_position = (struct window_position){0, pos_y, cols, process_rows ? rows - pos_y : 0};
  // The setup menu overlays everything below the first header block.
  *setup_position = (struct window_position){0, first_plot_y, cols, rows - first_plot_y};
  return true;
}

// If true, returns two plot indices that yields to the lowest number of info in
// a plot when merged.
// In case of ties, plots at the end of the list are prioritized.
static bool who_to_merge(unsigned max_merge_size, unsigned plot_count, unsigned num_info_per_plot[plot_count],
                         unsigned merge_ids[2]) {
  unsigned smallest_merge = UINT_MAX;
  for (unsigned notEmptyPlotIdx = plot_count - 1; notEmptyPlotIdx < plot_count; --notEmptyPlotIdx) {
    if (!num_info_per_plot[notEmptyPlotIdx])
      continue;
    // We want to preserve the devices order when merging, hence we only look
    // for the closest non empty neighbor for each plot.
    unsigned merge_with = notEmptyPlotIdx;
    for (unsigned j = notEmptyPlotIdx - 1; j < notEmptyPlotIdx; --j) {
      if (num_info_per_plot[j]) {
        merge_with = j;
        break;
      }
    }
    unsigned num_info_merged = num_info_per_plot[notEmptyPlotIdx] + num_info_per_plot[merge_with];
    if (merge_with < notEmptyPlotIdx && num_info_merged <= max_merge_size && num_info_merged < smallest_merge) {
      smallest_merge = num_info_merged;
      merge_ids[0] = merge_with;
      merge_ids[1] = notEmptyPlotIdx;
    }
  }
  return smallest_merge != UINT_MAX;
}

static bool move_plot_to_stack(unsigned stack_max_cols, unsigned plot_id, unsigned destination_stack,
                               unsigned plot_count, unsigned stack_count, const unsigned num_info_per_plot[plot_count],
                               unsigned cols_allocated_in_stacks[stack_count], unsigned plot_in_stack[plot_count]) {
  if (plot_in_stack[plot_id] == destination_stack)
    return false;
  unsigned cols_used_by_plot_id = min_plot_cols(num_info_per_plot[plot_id]);
  unsigned cols_after_merge = cols_allocated_in_stacks[destination_stack] + cols_used_by_plot_id;
  if (cols_after_merge > stack_max_cols) {
    return false;
  } else {
    cols_allocated_in_stacks[plot_in_stack[plot_id]] -= cols_used_by_plot_id;
    cols_allocated_in_stacks[destination_stack] += cols_used_by_plot_id;
    plot_in_stack[plot_id] = destination_stack;
    return true;
  }
}

static unsigned info_in_plot(unsigned plot_id, unsigned devices_count, const unsigned map_device_to_plot[devices_count],
                             const nvtop_interface_gpu_opts gpuOpts[devices_count]) {
  unsigned sum = 0;
  for (unsigned dev_id = 0; dev_id < devices_count; ++dev_id) {
    if (map_device_to_plot[dev_id] == plot_id)
      sum += plot_count_draw_info(gpuOpts[dev_id].to_draw);
  }
  assert(sum > 0);
  return sum;
}

static unsigned cols_used_by_stack(unsigned stack_id, unsigned plot_count, const unsigned num_info_per_plot[plot_count],
                                   const unsigned plot_in_stack[plot_count]) {
  unsigned sum = 0;
  for (unsigned plot_id = 0; plot_id < plot_count; ++plot_id) {
    if (plot_in_stack[plot_id] == stack_id)
      sum += min_plot_cols(num_info_per_plot[plot_id]);
  }
  return sum;
}

static unsigned size_differences_between_stacks(unsigned plot_count, unsigned stack_count,
                                                unsigned cols_allocated_in_stacks[plot_count]) {
  unsigned sum = 0;
  for (unsigned i = 0; i < stack_count; ++i) {
    for (unsigned j = i + 1; j < stack_count; ++j) {
      if (cols_allocated_in_stacks[i] > cols_allocated_in_stacks[j]) {
        sum += cols_allocated_in_stacks[i] - cols_allocated_in_stacks[j];
      } else {
        sum += cols_allocated_in_stacks[j] - cols_allocated_in_stacks[i];
      }
    }
  }
  return sum;
}

static void preliminary_plot_positioning(unsigned rows_for_plots, unsigned plot_total_cols, unsigned devices_count,
                                         const nvtop_interface_gpu_opts gpuOpts[devices_count],
                                         unsigned map_device_to_plot[devices_count],
                                         unsigned plot_in_stack[devices_count], unsigned *num_plots,
                                         unsigned *plot_stack_count) {

  // Used to handle the merging process
  unsigned num_info_per_plot[MAX_CHARTS];

  bool plot_anything = false;
  for (unsigned i = 0; i < devices_count; ++i) {
    num_info_per_plot[i] = plot_count_draw_info(gpuOpts[i].to_draw);
    map_device_to_plot[i] = i;
    if (num_info_per_plot[i])
      plot_anything = true;
  }

  // Get the most packed configuration possible with one chart per device if
  // possible.
  // If there is not enough place, merge the charts and retry.
  unsigned num_plot_stacks = 0;
  bool search_a_window_configuration = plot_anything && rows_for_plots >= min_plot_rows;
  while (search_a_window_configuration) {
    search_a_window_configuration = false;
    unsigned plot_id = 0;
    num_plot_stacks = 1;
    unsigned cols_used_in_stack = 0;
    unsigned rows_left_to_allocate = rows_for_plots - min_plot_rows;

    for (unsigned i = 0; i < devices_count; ++i) {
      unsigned num_info_for_this_plot = num_info_per_plot[i];
      if (num_info_for_this_plot == 0)
        continue;

      unsigned cols_this_plot = min_plot_cols(num_info_for_this_plot);
      // If there is enough horizontal space left, allocate side by side
      if (plot_total_cols >= cols_this_plot + cols_used_in_stack) {
        cols_used_in_stack += cols_this_plot;
        plot_in_stack[plot_id] = num_plot_stacks - 1;
        plot_id++;
      } else {
        // This plot is too wide for an empty stack, abort
        if (cols_used_in_stack == 0) {
          num_plot_stacks = 0;
          break;
        }
        // Else allocate a new stack and retry
        if (rows_left_to_allocate >= min_plot_rows) {
          rows_left_to_allocate -= min_plot_rows;
          num_plot_stacks++;
          cols_used_in_stack = 0;
          i--;
        } else { // Not enough space for a stack: retry and merge one more
          unsigned to_merge[2];
          if (who_to_merge(MAX_LINES_PER_PLOT, devices_count, num_info_per_plot, to_merge)) {
            num_info_per_plot[to_merge[0]] += num_info_per_plot[to_merge[1]];
            num_info_per_plot[to_merge[1]] = 0;
            unsigned oldLocation = map_device_to_plot[to_merge[1]];
            for (unsigned devId = 0; devId < devices_count; ++devId) {
              if (map_device_to_plot[devId] == oldLocation)
                map_device_to_plot[devId] = map_device_to_plot[to_merge[0]];
            }
            search_a_window_configuration = true;
          } else { // No merge left
            num_plot_stacks = 0;
          }
          break;
        }
      }
    }
  }

  // Compute the number of plots, the mapping and the size
  *num_plots = 0;
  *plot_stack_count = num_plot_stacks;
  if (num_plot_stacks > 0) {
    // Move non-empty plots over empty ones caused by merges
    for (unsigned idx = 0; idx < devices_count; ++idx) {
      if (!num_info_per_plot[idx]) {
        // Search next non-empty and move it here
        for (unsigned nextIdx = idx + 1; nextIdx < devices_count; ++nextIdx) {
          if (num_info_per_plot[nextIdx]) {
            num_info_per_plot[idx] = num_info_per_plot[nextIdx];
            num_info_per_plot[nextIdx] = 0;
            for (unsigned devId = 0; devId < devices_count; ++devId) {
              if (map_device_to_plot[devId] == nextIdx)
                map_device_to_plot[devId] = idx;
            }
            (*num_plots)++;
            break;
          }
        }
      } else {
        (*num_plots)++;
      }
    }
  }
}

static void balance_info_on_stacks_preserving_plot_order(unsigned stack_max_cols, unsigned stack_count,
                                                         unsigned plot_count, unsigned num_info_per_plot[plot_count],
                                                         unsigned cols_allocated_in_stacks[stack_count],
                                                         unsigned plot_in_stack[plot_count]) {
  if (stack_count > plot_count) {
    stack_count = plot_count;
  }
  unsigned moving_plot_id = plot_count - 1;
  while (moving_plot_id < plot_count) {
    unsigned to_stack = plot_in_stack[moving_plot_id] + 1;
    // Only the last plot of a stack can move to the next one without passing
    // the plots that follow it
    bool last_of_stack =
        moving_plot_id + 1 == plot_count || plot_in_stack[moving_plot_id + 1] != plot_in_stack[moving_plot_id];
    if (to_stack < stack_count && last_of_stack) {
      unsigned diff_sum_before = size_differences_between_stacks(plot_count, stack_count, cols_allocated_in_stacks);
      unsigned stack_before = plot_in_stack[moving_plot_id];
      if (move_plot_to_stack(stack_max_cols, moving_plot_id, to_stack, plot_count, stack_count, num_info_per_plot,
                             cols_allocated_in_stacks, plot_in_stack)) {
        unsigned diff_sum_after = size_differences_between_stacks(plot_count, stack_count, cols_allocated_in_stacks);
        if (diff_sum_after <= diff_sum_before) {
          moving_plot_id = plot_count;
        } else {
          // Move back
          move_plot_to_stack(stack_max_cols, moving_plot_id, stack_before, plot_count, stack_count, num_info_per_plot,
                             cols_allocated_in_stacks, plot_in_stack);
        }
      }
    }
    moving_plot_id--;
  }
}
void compute_sizes_from_layout(unsigned devices_count, unsigned device_header_rows, unsigned device_header_cols,
                               unsigned rows, unsigned cols, const nvtop_interface_gpu_opts *gpuOpts,
                               process_field_displayed process_displayed, struct window_position *device_positions,
                               unsigned *num_plots, struct window_position plot_positions[MAX_CHARTS],
                               unsigned *map_device_to_plot, struct window_position *process_position,
                               struct window_position *setup_position, bool process_win_hide) {

  unsigned min_rows_for_header = 0, header_stacks = 0, num_device_per_row = 0;
  num_device_per_row = max(1, cols / device_header_cols);
  header_stacks = max(1, devices_count / num_device_per_row + ((devices_count % num_device_per_row) > 0));
  // A hidden header block takes neither rows nor gaps between header stacks.
  // It keeps a per-row count that fits the terminal width, so the free header
  // columns computed below cannot wrap around.
  if (!device_header_rows)
    header_stacks = 1;
  else if (devices_count % header_stacks == 0)
    num_device_per_row = devices_count / header_stacks;
  min_rows_for_header = header_stacks * device_header_rows;

  unsigned min_rows_for_process =
      process_field_displayed_count(process_displayed) ? min_rows_taken_by_process(rows, devices_count) : 0;

  // Not enough room for the header and process
  if (rows < min_rows_for_header + min_rows_for_process) {
    if (rows >= min_rows_for_header + 2 && process_field_displayed_count(process_displayed)) { // Shrink process
      min_rows_for_process = rows - min_rows_for_header;
    } else { // Only header if possible
      min_rows_for_header = rows;
      min_rows_for_process = 0;
    }
  }

  if (process_win_hide)
    min_rows_for_process = 0;

  unsigned rows_for_header = min_rows_for_header;
  unsigned rows_for_process = min_rows_for_process;
  unsigned rows_for_plots = rows - min_rows_for_header - min_rows_for_process;

  unsigned num_plot_stacks = 0;
  unsigned plot_in_stack[MAX_CHARTS];
  preliminary_plot_positioning(rows_for_plots, cols, devices_count, gpuOpts, map_device_to_plot, plot_in_stack,
                               num_plots, &num_plot_stacks);

  // Transfer some lines to the header to separate the devices
  unsigned transferable_lines = rows_for_plots - num_plot_stacks * min_plot_rows;
  // A hidden header (zero rows) has nothing to space apart
  unsigned space_for_header = header_stacks == 0 || device_header_rows == 0 ? 0 : header_stacks - 1;
  bool space_between_header_stack = false;
  if (transferable_lines >= space_for_header) {
    rows_for_header += space_for_header;
    rows_for_plots -= space_for_header;
    space_between_header_stack = true;
  }

  // Allocate additional plot stacks if there is enough vertical room
  if (num_plot_stacks > 0) {
    while (num_plot_stacks < *num_plots && rows_for_plots / (num_plot_stacks + 1) >= preferred_plot_rows &&
           (num_plot_stacks + 1) * min_plot_rows <= rows_for_plots)
      num_plot_stacks++;
  }

  // Compute the cols used in each stacks to prepare balancing
  unsigned num_info_per_plot[MAX_CHARTS];
  for (unsigned i = 0; i < *num_plots; ++i) {
    num_info_per_plot[i] = info_in_plot(i, devices_count, map_device_to_plot, gpuOpts);
  }
  unsigned cols_allocated_in_stacks[MAX_CHARTS];
  for (unsigned i = 0; i < num_plot_stacks; ++i) {
    cols_allocated_in_stacks[i] = cols_used_by_stack(i, *num_plots, num_info_per_plot, plot_in_stack);
  }

  // Keep the plot order of apparition, but spread the plot on different stacks
  balance_info_on_stacks_preserving_plot_order(cols, num_plot_stacks, *num_plots, num_info_per_plot,
                                               cols_allocated_in_stacks, plot_in_stack);

  // Device Information Header
  unsigned cols_header_left = cols - num_device_per_row * device_header_cols;
  bool space_between_header_col = false;
  bool space_before_header = false;
  if (cols_header_left > num_device_per_row) {
    space_between_header_col = true;
    cols_header_left -= num_device_per_row - 1;
  }
  if (cols_header_left > 0)
    space_before_header = true;

  unsigned num_this_row = 0;
  unsigned headerPosX = space_before_header;
  unsigned headerPosY = 0;
  for (unsigned i = 0; i < devices_count; ++i) {
    device_positions[i].posX = headerPosX;
    device_positions[i].posY = headerPosY;
    device_positions[i].sizeX = device_header_cols;
    device_positions[i].sizeY = device_header_rows;
    num_this_row++;
    if (num_this_row == num_device_per_row) {
      headerPosX = space_before_header;
      headerPosY += device_header_rows + space_between_header_stack;
      num_this_row = 0;
    } else {
      headerPosX += device_header_cols + space_between_header_col;
    }
  }

  unsigned rows_left_for_process = 0;
  if (*num_plots > 0) {
    unsigned rows_per_stack = rows_for_plots / num_plot_stacks;
    if (!process_win_hide && rows_per_stack > 23)
      rows_per_stack = 23;
    unsigned num_plot_done = 0;
    unsigned currentPosX = 0, currentPosY = rows_for_header;
    for (unsigned stack_id = 0; stack_id < num_plot_stacks; ++stack_id) {
      unsigned plot_in_this_stack = 0;
      unsigned lines_to_draw = 0;
      for (unsigned j = 0; j < *num_plots; ++j) {
        if (plot_in_stack[j] == stack_id) {
          plot_in_this_stack++;
          lines_to_draw += num_info_per_plot[j];
        }
      }
      unsigned cols_for_line_drawing = cols - plot_in_this_stack * cols_needed_box_drawing;
      for (unsigned j = 0; j < *num_plots; ++j) {
        if (plot_in_stack[j] == stack_id) {
          unsigned max_plot_cols =
              cols_needed_box_drawing + cols_for_line_drawing * num_info_per_plot[j] / lines_to_draw;
          unsigned plot_cols = max_plot_cols - (max_plot_cols - cols_needed_box_drawing) % num_info_per_plot[j];
          // Devices map to plots by plot index, whatever the stack order
          plot_positions[j].posX = currentPosX;
          plot_positions[j].posY = currentPosY;
          plot_positions[j].sizeX = plot_cols;
          plot_positions[j].sizeY = rows_per_stack;
          currentPosX += max_plot_cols;
          num_plot_done++;
        }
      }
      currentPosY += rows_per_stack;
      currentPosX = 0;
    }
    if (process_field_displayed_count(process_displayed) > 0)
      rows_left_for_process = rows_for_plots - rows_per_stack * num_plot_stacks;
  } else {
    // No plot displayed, allocate the leftover space to the processes
    if (process_field_displayed_count(process_displayed) > 0 && rows_for_plots > 0)
      rows_for_process += rows_for_plots - 1;
  }

  process_position->posX = 0;
  process_position->posY = rows - rows_for_process - rows_left_for_process;
  process_position->sizeY = rows_for_process + rows_left_for_process;
  process_position->sizeX = cols;

  setup_position->posX = 0;
  setup_position->posY = rows_for_header;
  setup_position->sizeY = rows - rows_for_header;
  setup_position->sizeX = cols;
}

static double distance_between_window_centers_squared(const struct window_position *first,
                                                      const struct window_position *second) {
  double dx = (double)first->posX + first->sizeX / 2.0 - second->posX - second->sizeX / 2.0;
  double dy = (double)first->posY + first->sizeY / 2.0 - second->posY - second->sizeY / 2.0;
  return dx * dx + dy * dy;
}

static void assign_headers_to_closest_plots(unsigned devices_count, unsigned num_plots,
                                            const struct window_position *plot_positions,
                                            const unsigned *map_device_to_plot,
                                            struct window_position *device_positions) {
  if (devices_count < 2 || !num_plots)
    return;
  struct window_position slots[devices_count];
  bool used[devices_count];
  memcpy(slots, device_positions, sizeof(slots));
  memset(used, 0, sizeof(used));
  // Later GPUs get the closest available slot first, leaving earlier GPUs
  // above them. Use the actual placed rectangles for every configuration;
  // equal distances retain the original slot order for deterministic ties.
  for (unsigned i = devices_count; i-- > 0;) {
    unsigned plot = map_device_to_plot[i];
    if (plot >= num_plots)
      continue;
    unsigned closest = UINT_MAX;
    double closest_distance = DBL_MAX;
    for (unsigned j = 0; j < devices_count; ++j) {
      if (used[j])
        continue;
      double distance = distance_between_window_centers_squared(&slots[j], &plot_positions[plot]);
      if (distance < closest_distance) {
        closest = j;
        closest_distance = distance;
      }
    }
    assert(closest != UINT_MAX);
    device_positions[i] = slots[closest];
    used[closest] = true;
  }
  // Devices without charts take the remaining slots, keeping their original
  // location when it is still free.
  for (unsigned i = 0; i < devices_count; ++i) {
    if (map_device_to_plot[i] < num_plots)
      continue;
    unsigned slot = i;
    if (used[slot]) {
      for (slot = 0; slot < devices_count && used[slot]; ++slot) {
      }
    }
    assert(slot < devices_count);
    device_positions[i] = slots[slot];
    used[slot] = true;
  }
}

void compute_sizes_from_layout_grouped(unsigned devices_count, unsigned device_header_rows, unsigned device_header_cols,
                                       unsigned rows, unsigned cols, const nvtop_interface_gpu_opts *gpu_opts,
                                       process_field_displayed process_displayed,
                                       struct window_position *device_positions, unsigned *num_plots,
                                       struct window_position plot_positions[MAX_CHARTS], unsigned *map_device_to_plot,
                                       struct window_position *process_position, struct window_position *setup_position,
                                       bool process_win_hide) {
  // The compact layout, with every header block on top, is the fallback. Its
  // charts also bound how far bands may merge them. A band layout, when one
  // fits, replaces every position.
  compute_sizes_from_layout(devices_count, device_header_rows, device_header_cols, rows, cols, gpu_opts,
                            process_displayed, device_positions, num_plots, plot_positions, map_device_to_plot,
                            process_position, setup_position, process_win_hide);
  if (compute_band_layout(devices_count, device_header_rows, device_header_cols, rows, cols, gpu_opts,
                          process_displayed, device_positions, num_plots, plot_positions, map_device_to_plot,
                          process_position, setup_position, process_win_hide, *num_plots))
    return;

  // When no band fits, the headers cannot all sit above their charts: move
  // each header to the free slot of the compact layout closest to its chart.
  // Also used when no chart is drawn and when the headers are hidden.
  if (process_win_hide) {
    process_position->posY = rows;
    process_position->sizeY = 0;
  }
  for (unsigned i = 0; i < devices_count; ++i) {
    if (!plot_count_draw_info(gpu_opts[i].to_draw))
      map_device_to_plot[i] = UINT_MAX;
  }
  if (device_header_rows)
    assign_headers_to_closest_plots(devices_count, *num_plots, plot_positions, map_device_to_plot, device_positions);
}
