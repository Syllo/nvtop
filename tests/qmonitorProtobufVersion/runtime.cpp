// SPDX-License-Identifier: GPL-3.0-or-later
#include <string>

#ifndef MOCK_UNSUPPORTED
namespace google {
namespace protobuf {
enum LogLevel { LOGLEVEL_INFO, LOGLEVEL_WARNING, LOGLEVEL_ERROR, LOGLEVEL_FATAL };
using LogHandler = void(LogLevel, const char *, int, const std::string &);
static LogHandler *handler;

LogHandler *SetLogHandler(LogHandler *next) {
  LogHandler *previous = handler;
  handler = next;
  return previous;
}

namespace internal {
void VerifyVersion(int, int, const char *) {
#ifdef MOCK_BAD_MESSAGE
  handler(LOGLEVEL_FATAL, __FILE__, __LINE__, "Unrecognized version diagnostic");
#else
  handler(LOGLEVEL_FATAL, __FILE__, __LINE__, "Incompatible with the installed version (" MOCK_VERSION ").");
#endif
}
}
}
}
#endif
