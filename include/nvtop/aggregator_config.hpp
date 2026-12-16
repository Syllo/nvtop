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

#ifndef NVTOP_AGGREGATOR_CONFIG_HPP__
#define NVTOP_AGGREGATOR_CONFIG_HPP__

#include <optional>
#include <string>
#include <vector>

// The most sources nvtop-aggregate reads: the layout of nvtop has room for
// that many devices, so more sources than that cannot all be shown
constexpr unsigned aggregator_max_sources = 64;

// The settings of nvtop-aggregate, from its configuration file or its command
// line: the sources, and the options as their text, checked as the command
// line options are. An option not set keeps its default.
struct aggregator_config {
  std::vector<std::string> sources;
  std::optional<std::string> timeout, retry_for, max_failures, log;

  // Those of other, the command line, in place of these, those of the file:
  // its sources replace these when it has any
  void override_with(const aggregator_config &other);
};

// The value of an option, as given on the command line or in the file.
// False when invalid.
bool aggregator_parse_timeout(const std::string &text, double *seconds);
bool aggregator_parse_retry_for(const std::string &text, double *seconds);
bool aggregator_parse_max_failures(const std::string &text, unsigned *count);

// $XDG_CONFIG_HOME/nvtop/aggregate.ini, else $HOME/.config/nvtop/aggregate.ini.
// Empty when neither is set.
std::string aggregator_default_config_path();

// Reads the file at path into config. A file that does not exist is no
// error when missing_ok. Returns false with error set otherwise, telling the
// line.
bool aggregator_read_config(const std::string &path, bool missing_ok, aggregator_config &config, std::string &error);

// Writes config to path, in place of the file there, or of the file a link
// there points to, keeping its group and permissions. Creates the directories of the
// default path if needed. Relative paths, of the log and of the @path
// sources, are written absolute, as seen from the current directory: the
// next runs may start elsewhere. Returns false with error set.
bool aggregator_write_config(const std::string &path, bool create_directories, const aggregator_config &config,
                             std::string &error);

#endif // NVTOP_AGGREGATOR_CONFIG_HPP__
