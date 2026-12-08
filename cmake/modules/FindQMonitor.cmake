# SPDX-License-Identifier: GPL-3.0-or-later
# Qualcomm's monitor API and protocol implementation are supplied by libQAic.
# Keep the SDK external; do not copy its proprietary headers into nvtop.
# The SDK files are publicly obtainable. Reference for the monitor API
# headers (/opt/qti-aic/dev/inc), pulled without credentials:
#   ghcr.io/qualcomm/cloud_ai_mgmt_qmonitor:1.23.2.0
#   @sha256:4191a44899610f61c2665fe1358fa6f5284785991df35b09bf2fe66b33b52da0
#   https://github.com/qualcomm/cloud-ai-containers/pkgs/container/cloud_ai_mgmt_qmonitor
#
# libQAic bundles its own Protobuf runtime, and the generated QAicMonitor.pb.h
# must match it exactly. Its version comes from a runtime probe of the bundled
# library, or else from the SDK example's CMake file. Missing matching headers
# are downloaded once from Protobuf's GitHub releases into the build directory
# and reused by later configurations. Any failure leaves QMonitor disabled; the
# backend then keeps its direct device queries.
include(FindPackageHandleStandardArgs)
include(CMakePushCheckState)
include(CheckCXXSourceCompiles)
include("${CMAKE_CURRENT_LIST_DIR}/QMonitorProtobuf.cmake")

set(QMonitor_ROOT "" CACHE PATH "Qualcomm Cloud AI SDK installation root")
option(QMonitor_DOWNLOAD_PROTOBUF "Download missing Protobuf headers required by the Qualcomm SDK" ON)
set(_QMonitor_roots ${QMonitor_ROOT} $ENV{QMonitor_ROOT} /opt/qti-aic)
# QAicApi.h and the generated QAicMonitor.pb.h are installed together.
find_path(QMonitor_INCLUDE_DIR NAMES QAicApi.h
  HINTS ${_QMonitor_roots} PATH_SUFFIXES dev/inc include)
set(QMonitor_PROTOCOL_HEADER FALSE)
if(QMonitor_INCLUDE_DIR AND EXISTS "${QMonitor_INCLUDE_DIR}/QAicMonitor.pb.h")
  set(QMonitor_PROTOCOL_HEADER TRUE)
endif()
find_library(QMonitor_LIBRARY NAMES QAic
  HINTS ${_QMonitor_roots}
  PATH_SUFFIXES dev/lib/${CMAKE_SYSTEM_PROCESSOR} dev/lib/${CMAKE_LIBRARY_ARCHITECTURE} lib lib64)

# The bundled runtime lives in the SDK's dev/proto directory, never elsewhere
# on the system: another Protobuf would not match the generated header.
set(_QMonitor_sdk_roots)
if(QMonitor_INCLUDE_DIR)
  get_filename_component(_QMonitor_sdk_root "${QMonitor_INCLUDE_DIR}" DIRECTORY)
  get_filename_component(_QMonitor_name "${_QMonitor_sdk_root}" NAME)
  if(_QMonitor_name STREQUAL "dev")
    get_filename_component(_QMonitor_sdk_root "${_QMonitor_sdk_root}" DIRECTORY)
  endif()
  list(APPEND _QMonitor_sdk_roots "${_QMonitor_sdk_root}")
endif()
list(APPEND _QMonitor_sdk_roots ${_QMonitor_roots})
list(REMOVE_DUPLICATES _QMonitor_sdk_roots)
set(_QMonitor_proto_dirs)
foreach(_QMonitor_root IN LISTS _QMonitor_sdk_roots)
  list(APPEND _QMonitor_proto_dirs "${_QMonitor_root}/dev/proto" "${_QMonitor_root}/proto")
endforeach()
find_library(QMonitor_PROTOBUF_LIBRARY NAMES protobuf
  HINTS ${_QMonitor_proto_dirs} PATH_SUFFIXES "" lib lib64 NO_DEFAULT_PATH)

set(QMonitor_PROTOBUF_VERSION "")
set(QMonitor_PROTOBUF_VERSION_SOURCE "")
set(QMonitor_PROTOBUF_INCLUDE_DIR "")
set(QMonitor_PROTOBUF_FOUND FALSE)
find_package(Threads QUIET)
if(QMonitor_PROTOCOL_HEADER AND QMonitor_LIBRARY AND QMonitor_PROTOBUF_LIBRARY AND Threads_FOUND)
  qmonitor_protobuf_version("${QMonitor_PROTOBUF_LIBRARY}" "${_QMonitor_sdk_roots}"
    QMonitor_PROTOBUF_VERSION QMonitor_PROTOBUF_VERSION_SOURCE)
  if(QMonitor_PROTOBUF_VERSION)
    message(STATUS "QMonitor bundled Protobuf version: ${QMonitor_PROTOBUF_VERSION} (${QMonitor_PROTOBUF_VERSION_SOURCE})")
  else()
    message(STATUS "QMonitor: bundled Protobuf version unavailable; using direct device queries")
  endif()
endif()
if(QMonitor_PROTOBUF_VERSION)
  # Use headers supplied with -DProtobuf_INCLUDE_DIR, beside the SDK headers or
  # on the system only if they match the runtime exactly; otherwise download them.
  find_path(QMonitor_SYSTEM_PROTOBUF_INCLUDE_DIR google/protobuf/stubs/common.h)
  foreach(_QMonitor_include IN ITEMS "${Protobuf_INCLUDE_DIR}" "${QMonitor_INCLUDE_DIR}"
      "${QMonitor_SYSTEM_PROTOBUF_INCLUDE_DIR}")
    qmonitor_protobuf_header_version("${_QMonitor_include}" _QMonitor_header_version)
    if(_QMonitor_header_version AND _QMonitor_header_version VERSION_EQUAL QMonitor_PROTOBUF_VERSION)
      set(QMonitor_PROTOBUF_INCLUDE_DIR "${_QMonitor_include}")
      break()
    endif()
  endforeach()
  if(NOT QMonitor_PROTOBUF_INCLUDE_DIR)
    qmonitor_protobuf_download_url("${QMonitor_PROTOBUF_VERSION}" _QMonitor_protobuf_url)
    if(_QMonitor_protobuf_url)
      qmonitor_download_protobuf_headers("${QMonitor_PROTOBUF_VERSION}" "${_QMonitor_protobuf_url}"
        QMonitor_PROTOBUF_INCLUDE_DIR)
    endif()
  endif()
  if(QMonitor_PROTOBUF_INCLUDE_DIR)
    if(NOT TARGET QMonitor::Protobuf)
      add_library(QMonitor::Protobuf UNKNOWN IMPORTED GLOBAL)
    endif()
    set_target_properties(QMonitor::Protobuf PROPERTIES
      IMPORTED_LOCATION "${QMonitor_PROTOBUF_LIBRARY}"
      INTERFACE_INCLUDE_DIRECTORIES "${QMonitor_PROTOBUF_INCLUDE_DIR}")
    set(QMonitor_PROTOBUF_FOUND TRUE)
  else()
    message(STATUS "QMonitor: Protobuf ${QMonitor_PROTOBUF_VERSION} development headers unavailable")
  endif()
endif()

# Recheck when the SDK or dependency paths change, including cached paths.
unset(QMonitor_API_USABLE CACHE)
if(QMonitor_PROTOCOL_HEADER AND QMonitor_LIBRARY AND QMonitor_PROTOBUF_FOUND AND Threads_FOUND)
  cmake_push_check_state(RESET)
  set(CMAKE_REQUIRED_INCLUDES ${QMonitor_INCLUDE_DIR}
    ${PROJECT_SOURCE_DIR}/include ${PROJECT_SOURCE_DIR}/src/qmonitor)
  set(CMAKE_REQUIRED_LIBRARIES ${QMonitor_LIBRARY} QMonitor::Protobuf Threads::Threads)
  # Compile and link the actual bridge so an unsupported SDK selects fallback
  # at configure time instead of failing later while building nvtop.
  check_cxx_source_compiles("
    #include \"${PROJECT_SOURCE_DIR}/src/qmonitor/qmonitor.cpp\"
    int main() { return 0; }
  " QMonitor_API_USABLE)
  cmake_pop_check_state()
endif()

find_package_handle_standard_args(QMonitor REQUIRED_VARS
  QMonitor_INCLUDE_DIR QMonitor_PROTOCOL_HEADER QMonitor_LIBRARY
  QMonitor_PROTOBUF_FOUND Threads_FOUND QMonitor_API_USABLE)
if(QMonitor_FOUND AND NOT TARGET QMonitor::SDK)
  add_library(QMonitor::SDK UNKNOWN IMPORTED GLOBAL)
  set_target_properties(QMonitor::SDK PROPERTIES
    IMPORTED_LOCATION "${QMonitor_LIBRARY}"
    INTERFACE_INCLUDE_DIRECTORIES "${QMonitor_INCLUDE_DIR}"
    INTERFACE_LINK_LIBRARIES "QMonitor::Protobuf;Threads::Threads")
endif()
mark_as_advanced(QMonitor_INCLUDE_DIR QMonitor_LIBRARY QMonitor_PROTOBUF_LIBRARY
  QMonitor_SYSTEM_PROTOBUF_INCLUDE_DIR QMonitor_API_USABLE)
unset(_QMonitor_roots)
unset(_QMonitor_sdk_roots)
unset(_QMonitor_sdk_root)
unset(_QMonitor_name)
unset(_QMonitor_root)
unset(_QMonitor_proto_dirs)
unset(_QMonitor_include)
unset(_QMonitor_header_version)
unset(_QMonitor_protobuf_url)
