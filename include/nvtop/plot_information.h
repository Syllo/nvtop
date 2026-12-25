/*
 * Copyright (C) 2026 NVTOP contributors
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
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with nvtop. If not, see <http://www.gnu.org/licenses/>.
 */

#ifndef NVTOP_PLOT_INFORMATION_H__
#define NVTOP_PLOT_INFORMATION_H__

#include <stddef.h>

// The metrics that the chart of a device can show
enum plot_information {
  plot_gpu_rate = 0,
  plot_gpu_mem_rate,
  plot_encoder_rate,
  plot_decoder_rate,
  plot_gpu_temperature,
  plot_gpu_power_draw_rate,
  plot_fan_speed,
  plot_gpu_clock_rate,
  plot_gpu_mem_clock_rate,
  plot_effective_load_rate,
  plot_pcie_rx_rate,
  plot_pcie_tx_rate,
  plot_hvx_util_rate,
  plot_hmx_util_rate,
  plot_information_count
};

// The name of a metric in the configuration file and in snapshots
static inline const char *plot_information_name(enum plot_information info) {
  static const char *const names[plot_information_count] = {
      "gpuRate",       "gpuMemRate", "encodeRate",   "decodeRate",      "temperature",
      "powerDrawRate", "fanSpeed",   "gpuClockRate", "gpuMemClockRate", "effectiveLoadRate",
      "pcieRxRate",    "pcieTxRate", "hvxUtilRate",  "hmxUtilRate"};
  return (unsigned)info < plot_information_count ? names[info] : NULL;
}

#endif // NVTOP_PLOT_INFORMATION_H__
