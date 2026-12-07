// SPDX-License-Identifier: GPL-3.0-or-later
#include <cstdio>
#include <cstdlib>
#include <string>

// These declarations match Protobuf's legacy version-check and logging APIs.
// The probe must link without Protobuf headers: finding their version is its
// purpose. An SDK with a different API fails the probe's compile/link check.
namespace google {
namespace protobuf {
enum LogLevel { LOGLEVEL_INFO, LOGLEVEL_WARNING, LOGLEVEL_ERROR, LOGLEVEL_FATAL };
using LogHandler = void(LogLevel, const char *, int, const std::string &);
LogHandler *SetLogHandler(LogHandler *);
namespace internal {
void VerifyVersion(int, int, const char *);
}
}
}

static void version_message(google::protobuf::LogLevel level, const char *, int, const std::string &message) {
  if (level != google::protobuf::LOGLEVEL_FATAL)
    return;
  std::fwrite(message.data(), 1, message.size(), stdout);
  std::fflush(stdout);
  // Finish the configure probe before Protobuf's fatal handler throws or
  // aborts. This changes logging only in this standalone helper process.
  std::exit(0);
}

int main() {
  google::protobuf::SetLogHandler(version_message);
  // A deliberately old header version asks the runtime to identify itself.
  google::protobuf::internal::VerifyVersion(0, 0, "nvtop-protobuf-version");
  return 1;
}
