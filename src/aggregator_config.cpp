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

#include "nvtop/aggregator_config.hpp"

#include "ini.h"

#include <cctype>
#include <cerrno>
#include <cstdio>
#include <cstdlib>
#include <cstring>
#include <climits>
#include <fcntl.h>
#include <sys/stat.h>
#include <unistd.h>

// The INI file is read with inih, built for nvtop-aggregate without inline
// comments, so that " ;" in a command is kept, nor continuation lines, so
// that an indented line is not taken as another source. Each section is
// told, so that an unknown one is refused even without keys. A line of
// more than INI_MAX_LINE - 1 bytes, without its line break, is an error
// rather than cut short.
#if INI_ALLOW_INLINE_COMMENTS || INI_ALLOW_MULTILINE || !INI_STOP_ON_FIRST_ERROR || !INI_CALL_HANDLER_ON_NEW_SECTION
#error "inih must be built for nvtop-aggregate as its CMakeLists.txt sets"
#endif
constexpr size_t longest_line = INI_MAX_LINE - 1;

namespace {

const char sources_section[] = "Sources";
const char source_key[] = "Source";
const char options_section[] = "Options";
const char timeout_key[] = "Timeout";
const char retry_for_key[] = "RetryFor";
const char max_failures_key[] = "MaxFailures";
const char log_key[] = "Log";

bool parse_number(const std::string &text, double max, double *value) {
  char *end;
  errno = 0;
  double parsed = std::strtod(text.c_str(), &end);
  if (errno || end == text.c_str() || *end || !(parsed >= 0.) || parsed > max)
    return false;
  *value = parsed;
  return true;
}

struct reading {
  aggregator_config *config;
  std::string error;
};

int handle_line(void *user, const char *section, const char *name, const char *value) {
  reading &state = *static_cast<reading *>(user);
  aggregator_config &config = *state.config;
  // A section starts
  if (!name) {
    if (std::strcmp(section, sources_section) == 0 || std::strcmp(section, options_section) == 0)
      return 1;
    state.error = std::string("unknown section [") + section + "]";
    return 0;
  }
  std::string text(value);
  double number;
  unsigned count;
  if (std::strcmp(section, sources_section) == 0 && std::strcmp(name, source_key) == 0) {
    if (text.empty()) {
      state.error = "empty source";
      return 0;
    }
    if (config.sources.size() == aggregator_max_sources) {
      state.error = "too many sources, the most is " + std::to_string(aggregator_max_sources);
      return 0;
    }
    config.sources.push_back(text);
    return 1;
  }
  if (std::strcmp(section, options_section) == 0) {
    struct {
      const char *key;
      std::optional<std::string> *option;
      bool valid;
    } options[] = {
        {timeout_key, &config.timeout, aggregator_parse_timeout(text, &number)},
        {retry_for_key, &config.retry_for, aggregator_parse_retry_for(text, &number)},
        {max_failures_key, &config.max_failures, aggregator_parse_max_failures(text, &count)},
        {log_key, &config.log, !text.empty()},
    };
    for (const auto &option : options) {
      if (std::strcmp(name, option.key) != 0)
        continue;
      if (!option.valid) {
        state.error = std::string("invalid ") + name + " \"" + text + "\"";
        return 0;
      }
      *option.option = text;
      return 1;
    }
  }
  state.error = std::string("unknown key ") + name + " in section [" + section + "]";
  return 0;
}

// A value written must read back the same: inih trims the white space
// around it, and reads it on one line, of at most longest_line bytes
bool writable(const char *key, const std::string &value) {
  auto space = [](char c) { return std::isspace(static_cast<unsigned char>(c)) != 0; };
  return !value.empty() && value.find_first_of("\n\r") == std::string::npos && !space(value.front()) &&
         !space(value.back()) && std::strlen(key) + std::strlen(" = ") + value.size() <= longest_line;
}

// Relative to the current directory. False when it cannot be told, e.g. once
// removed.
bool absolute(const std::string &path, std::string &result) {
  if (path.empty() || path[0] == '/') {
    result = path;
    return true;
  }
  char directory[PATH_MAX];
  if (!getcwd(directory, sizeof(directory)))
    return false;
  result = std::string(directory) + "/" + path;
  return true;
}

// The file path names, following its links, also when it does not exist
// yet. Empty past 40 links, as the kernel, e.g. when they go round.
std::string link_target(std::string path) {
  for (unsigned links = 0; links <= 40; ++links) {
    char target[PATH_MAX];
    ssize_t length = readlink(path.c_str(), target, sizeof(target) - 1);
    if (length < 0)
      return path;
    target[length] = '\0';
    if (target[0] == '/') {
      path = target;
    } else {
      size_t slash = path.rfind('/');
      path = slash == std::string::npos ? std::string(target) : path.substr(0, slash + 1) + target;
    }
  }
  return std::string();
}

} // namespace

void aggregator_config::override_with(const aggregator_config &other) {
  if (!other.sources.empty())
    sources = other.sources;
  for (auto [mine, theirs] : {std::pair{&timeout, &other.timeout}, std::pair{&retry_for, &other.retry_for},
                              std::pair{&max_failures, &other.max_failures}, std::pair{&log, &other.log}})
    if (*theirs)
      *mine = *theirs;
}

bool aggregator_parse_timeout(const std::string &text, double *seconds) {
  return parse_number(text, 1e6, seconds) && *seconds > 0.;
}

bool aggregator_parse_retry_for(const std::string &text, double *seconds) { return parse_number(text, 1e9, seconds); }

bool aggregator_parse_max_failures(const std::string &text, unsigned *count) {
  double number;
  if (!parse_number(text, 1e6, &number) || number < 1. || number != static_cast<unsigned>(number))
    return false;
  *count = static_cast<unsigned>(number);
  return true;
}

std::string aggregator_default_config_path() {
  const char *xdg_config = std::getenv("XDG_CONFIG_HOME");
  if (xdg_config && *xdg_config)
    return std::string(xdg_config) + "/nvtop/aggregate.ini";
  const char *home = std::getenv("HOME");
  if (home && *home)
    return std::string(home) + "/.config/nvtop/aggregate.ini";
  return std::string();
}

bool aggregator_read_config(const std::string &path, bool missing_ok, aggregator_config &config, std::string &error) {
  // Without waiting, for a named pipe, which is refused
  int fd = open(path.c_str(), O_RDONLY | O_NONBLOCK | O_CLOEXEC);
  if (fd < 0) {
    if (missing_ok && errno == ENOENT)
      return true;
    error = path + ": " + std::strerror(errno);
    return false;
  }
  struct stat status;
  if (fstat(fd, &status) != 0 || !S_ISREG(status.st_mode)) {
    close(fd);
    error = path + ": not a file";
    return false;
  }
  FILE *file = fdopen(fd, "r");
  if (!file) {
    error = path + ": " + std::strerror(errno);
    close(fd);
    return false;
  }
  reading state{&config, std::string()};
  int line = ini_parse_file(file, handle_line, &state);
  std::fclose(file);
  if (line != 0) {
    if (state.error.empty())
      state.error = "not KEY = VALUE nor [SECTION], or longer than " + std::to_string(longest_line) + " bytes";
    error = path + ":" + std::to_string(line) + ": " + state.error;
    return false;
  }
  return true;
}

bool aggregator_write_config(const std::string &path, bool create_directories, const aggregator_config &config,
                             std::string &error) {
  std::string text = "; Written by nvtop-aggregate --save-config\n";
  text += std::string("[") + sources_section + "]\n";
  std::string path_seen;
  for (std::string source : config.sources) {
    if (source.size() > 1 && source[0] == '@') {
      if (!absolute(source.substr(1), path_seen)) {
        error = "cannot save " + source + " as an absolute path: " + std::strerror(errno);
        return false;
      }
      source = "@" + path_seen;
    }
    if (!writable(source_key, source)) {
      error = "cannot save the source \"" + source +
              "\": it must hold no line break nor white space around it, and fit in a line of " +
              std::to_string(longest_line) + " bytes";
      return false;
    }
    text += std::string(source_key) + " = " + source + "\n";
  }
  text += std::string("\n[") + options_section + "]\n";
  std::optional<std::string> log_seen;
  if (config.log) {
    if (!absolute(*config.log, path_seen)) {
      error = "cannot save the log " + *config.log + " as an absolute path: " + std::strerror(errno);
      return false;
    }
    log_seen = path_seen;
  }
  const std::optional<std::string> &log = log_seen;
  for (auto [key, option] : {std::pair{timeout_key, &config.timeout}, std::pair{retry_for_key, &config.retry_for},
                             std::pair{max_failures_key, &config.max_failures}, std::pair{log_key, &log}}) {
    if (!*option)
      continue;
    if (!writable(key, **option)) {
      error = std::string("cannot save the ") + key + " \"" + **option + "\"";
      return false;
    }
    text += std::string(key) + " = " + **option + "\n";
  }

  // A link is kept, its target written
  std::string target = link_target(path);
  if (target.empty()) {
    error = path + ": " + std::strerror(ELOOP);
    return false;
  }

  if (create_directories) {
    // The directories of the default path, or of the file its link points
    // to: $XDG_CONFIG_HOME, or ~/.config, then nvtop
    for (size_t slash = target.find('/', 1); slash != std::string::npos; slash = target.find('/', slash + 1)) {
      std::string directory = target.substr(0, slash);
      struct stat status;
      if (stat(directory.c_str(), &status) == 0)
        continue;
      if (mkdir(directory.c_str(), 0755) != 0 && errno != EEXIST) {
        error = directory + ": " + std::strerror(errno);
        return false;
      }
    }
  }
  // Written beside it, then put in its place: an error leaves the old file.
  // With the group and permissions of the old file, the group kept when
  // the user belongs to it, or those a new file gets.
  std::string temporary = target + ".XXXXXX";
  int fd = mkstemp(&temporary[0]);
  if (fd < 0) {
    error = target + ": " + std::strerror(errno);
    return false;
  }
  struct stat old;
  mode_t mode;
  if (stat(target.c_str(), &old) == 0) {
    mode = old.st_mode & 07777;
    // Before the mode, which changing the group may clear the set-group-ID
    // bit of
    if (old.st_gid != getegid() && fchown(fd, static_cast<uid_t>(-1), old.st_gid) != 0) {
      // Not a group of the user: the file gets the group of the user
    }
  } else {
    mode_t mask = umask(0);
    umask(mask);
    mode = 0666 & ~mask;
  }
  if (fchmod(fd, mode) != 0) {
    error = temporary + ": " + std::strerror(errno);
    close(fd);
    unlink(temporary.c_str());
    return false;
  }
  size_t written = 0;
  while (written < text.size()) {
    ssize_t chunk = write(fd, text.data() + written, text.size() - written);
    if (chunk < 0 && errno == EINTR)
      continue;
    if (chunk < 0) {
      error = temporary + ": " + std::strerror(errno);
      close(fd);
      unlink(temporary.c_str());
      return false;
    }
    written += static_cast<size_t>(chunk);
  }
  bool synced = fsync(fd) == 0;
  bool closed = close(fd) == 0;
  if (!synced || !closed || std::rename(temporary.c_str(), target.c_str()) != 0) {
    error = target + ": " + std::strerror(errno);
    unlink(temporary.c_str());
    return false;
  }
  // The rename itself lasts once its directory is written
  size_t slash = target.rfind('/');
  std::string directory = slash == std::string::npos ? "." : slash == 0 ? "/" : target.substr(0, slash);
  int directory_fd = open(directory.c_str(), O_RDONLY | O_CLOEXEC);
  if (directory_fd >= 0) {
    fsync(directory_fd);
    close(directory_fd);
  }
  return true;
}
