/*
 *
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
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with nvtop.  If not, see <http://www.gnu.org/licenses/>.
 *
 */

#include <cstdlib>
#include <cstring>
#include <fstream>
#include <gtest/gtest.h>
#include <iterator>
#include <string>
#include <sys/wait.h>
#include <unistd.h>
#include <vector>

extern "C" {
#include "nvtop/get_process_info.h"
}

static const char rewrite_command_line_option[] = "--rewrite-command-line";

// AddressSanitizer fills only the first 4096 bytes of allocations by default,
// while the command line buffer is larger in CommandLineRewrittenWithoutNulCharacter:
// fill all of it, so that a missing end of string is reported as an overflow.
// Unused without AddressSanitizer.
extern "C" const char *__asan_default_options() { return "max_malloc_fill_size=1048576"; }

namespace {

// Runs a command which writes to its standard output once its command line is
// set, and exits once its standard input is closed.
class Child {
public:
  explicit Child(const std::vector<std::string> &command) {
    std::vector<char *> argv;
    for (const std::string &arg : command)
      argv.push_back(const_cast<char *>(arg.c_str()));
    argv.push_back(nullptr);
    int input[2], output[2];
    if (pipe(input) != 0)
      return;
    if (pipe(output) != 0) {
      close(input[0]);
      close(input[1]);
      return;
    }
    pid = fork();
    if (pid == 0) {
      dup2(input[0], STDIN_FILENO);
      dup2(output[1], STDOUT_FILENO);
      close(input[0]);
      close(input[1]);
      close(output[0]);
      close(output[1]);
      execv(argv[0], argv.data());
      _exit(127);
    }
    close(input[0]);
    close(output[1]);
    to_child = input[1];
    char byte;
    ready = pid > 0 && read(output[0], &byte, 1) == 1;
    close(output[0]);
  }

  ~Child() {
    if (to_child >= 0)
      close(to_child);
    if (pid > 0)
      waitpid(pid, nullptr, 0);
  }

  pid_t pid = -1;
  bool ready = false;

private:
  int to_child = -1;
};

// The command line of a process, as nvtop shows it.
std::string command_line(pid_t pid) {
  char *buffer;
  get_command_from_pid(pid, &buffer);
  if (!buffer) {
    ADD_FAILURE() << "No command line for process " << pid;
    return "";
  }
  std::string command(buffer);
  free(buffer);
  return command;
}

} // namespace

TEST(ProcessInfo, UsageWithParenthesesInName) {
  Child child({"/bin/sh", "-c", "printf 'train(0) gpu' > /proc/self/comm && echo && read line"});
  ASSERT_TRUE(child.ready);
  struct process_cpu_usage usage{};
  ASSERT_TRUE(get_process_info(child.pid, &usage));
  EXPECT_GT(usage.virtual_memory, 0u);
}

TEST(ProcessInfo, ElapsedTime) {
  Child child({"/bin/sh", "-c", "echo && read line"});
  ASSERT_TRUE(child.ready);
  // The child started before it answered, so it is at least this old. A wrong
  // field of /proc/<pid>/stat would give a time clamped to 0 or far too large.
  usleep(500000);
  struct process_cpu_usage usage {};
  ASSERT_TRUE(get_process_info(child.pid, &usage));
  EXPECT_GE(usage.elapsed_time, 0.45);
  EXPECT_LT(usage.elapsed_time, 60.);
  // This process started before the child
  struct process_cpu_usage own {};
  ASSERT_TRUE(get_process_info(getpid(), &own));
  EXPECT_GE(own.elapsed_time + 0.05, usage.elapsed_time);
}

TEST(ProcessInfo, CommandLineWithControlCharacters) {
  Child child({"/bin/sh", "-c", "echo; read line",
               "first\nsecond\r\x1b[2J\t\x7f"
               "caf\xc3\xa9"});
  ASSERT_TRUE(child.ready);
  EXPECT_EQ(command_line(child.pid), "/bin/sh -c echo; read line first second  [2J  caf\xc3\xa9");
}

TEST(ProcessInfo, CommandLineRewrittenWithoutNulCharacter) {
  // When a process overwrote the NUL character ending its arguments, Linux
  // returns at most a page of them, so make them longer than a page.
  std::string argument(static_cast<size_t>(sysconf(_SC_PAGESIZE)), 'x');
  Child child({"/proc/self/exe", rewrite_command_line_option, argument});
  ASSERT_TRUE(child.ready);

  std::ifstream file("/proc/" + std::to_string(child.pid) + "/cmdline", std::ios::binary);
  std::string expected((std::istreambuf_iterator<char>(file)), std::istreambuf_iterator<char>());
  ASSERT_FALSE(expected.empty());
  if (expected.find('\0') != std::string::npos)
    GTEST_SKIP() << "The command line read from /proc contains a NUL character";

  std::string command = command_line(child.pid);
  EXPECT_EQ(command.size(), expected.size());
  EXPECT_TRUE(command == expected);
}

int main(int argc, char **argv) {
  if (argc > 1 && strcmp(argv[1], rewrite_command_line_option) == 0) {
    // Overwrite the NUL characters ending the arguments, the last one included,
    // as setproctitle may do. The arguments are contiguous in memory.
    char *end = argv[argc - 1] + strlen(argv[argc - 1]);
    for (char *c = argv[0]; c <= end; ++c) {
      if (*c == '\0')
        *c = ' ';
    }
    char byte = '\n';
    if (write(STDOUT_FILENO, &byte, 1) != 1)
      return EXIT_FAILURE;
    while (read(STDIN_FILENO, &byte, 1) > 0) {
    }
    return EXIT_SUCCESS;
  }
  testing::InitGoogleTest(&argc, argv);
  return RUN_ALL_TESTS();
}
