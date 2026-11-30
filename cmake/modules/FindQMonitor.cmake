# SPDX-License-Identifier: GPL-3.0-or-later
# Qualcomm's monitor API and protocol implementation are supplied by libQAic.
# Keep the SDK external; do not copy its proprietary headers into nvtop.
include(FindPackageHandleStandardArgs)
include(CMakePushCheckState)
include(CheckCXXSourceCompiles)
include("${CMAKE_CURRENT_LIST_DIR}/QMonitorProtobuf.cmake")

set(QMonitor_ROOT "" CACHE PATH "Qualcomm Cloud AI SDK installation root")
option(QMonitor_DOWNLOAD_PROTOBUF "Download missing Protobuf headers required by the Qualcomm SDK" ON)
set(_QMonitor_roots ${QMonitor_ROOT} $ENV{QMonitor_ROOT} /opt/qti-aic)
find_path(QMonitor_INCLUDE_DIR QAicApi.h
  HINTS ${_QMonitor_roots} PATH_SUFFIXES dev/inc include)
find_path(QMonitor_PROTOCOL_INCLUDE_DIR QAicMonitor.pb.h
  HINTS ${_QMonitor_roots} ${QMonitor_INCLUDE_DIR} PATH_SUFFIXES dev/inc include)
find_library(QMonitor_LIBRARY NAMES QAic
  HINTS ${_QMonitor_roots}
  PATH_SUFFIXES dev/lib/${CMAKE_SYSTEM_PROCESSOR} dev/lib/${CMAKE_LIBRARY_ARCHITECTURE} lib lib64)

set(QMonitor_PROTOBUF_VERSION "")
set(QMonitor_PROTOBUF_URL "")
set(QMonitor_PROTOBUF_VERSION_SOURCE "")
find_package(Threads QUIET)
if(QMonitor_INCLUDE_DIR AND QMonitor_PROTOCOL_INCLUDE_DIR AND QMonitor_LIBRARY AND Threads_FOUND)
  set(_QMonitor_proto_roots)
  foreach(_include IN ITEMS "${QMonitor_INCLUDE_DIR}" "${QMonitor_PROTOCOL_INCLUDE_DIR}")
    list(APPEND _QMonitor_proto_roots "${_include}/../proto" "${_include}/..")
  endforeach()
  foreach(_root IN LISTS _QMonitor_roots)
    list(APPEND _QMonitor_proto_roots "${_root}/dev/proto" "${_root}/dev" "${_root}")
  endforeach()
  find_library(QMonitor_PROTOBUF_LIBRARY NAMES protobuf
    HINTS ${_QMonitor_proto_roots}
    PATH_SUFFIXES lib lib64 "lib/${CMAKE_LIBRARY_ARCHITECTURE}" NO_DEFAULT_PATH)
  if(QMonitor_PROTOBUF_LIBRARY)
    set(_QMonitor_sdk_roots)
    foreach(_include IN ITEMS "${QMonitor_INCLUDE_DIR}" "${QMonitor_PROTOCOL_INCLUDE_DIR}")
      get_filename_component(_root "${_include}" DIRECTORY)
      get_filename_component(_name "${_root}" NAME)
      if(_name STREQUAL "dev")
        get_filename_component(_root "${_root}" DIRECTORY)
      endif()
      list(APPEND _QMonitor_sdk_roots "${_root}")
    endforeach()
    list(APPEND _QMonitor_sdk_roots ${_QMonitor_roots})
    list(REMOVE_DUPLICATES _QMonitor_sdk_roots)
    qmonitor_protobuf_version("${QMonitor_PROTOBUF_LIBRARY}" "${_QMonitor_sdk_roots}"
      QMonitor_PROTOBUF_VERSION QMonitor_PROTOBUF_VERSION_SOURCE)
    qmonitor_protobuf_download_url("${QMonitor_PROTOBUF_VERSION}" QMonitor_PROTOBUF_URL)
  endif()
  if(QMonitor_PROTOBUF_VERSION)
    message(STATUS "QMonitor bundled Protobuf version: ${QMonitor_PROTOBUF_VERSION} (${QMonitor_PROTOBUF_VERSION_SOURCE})")
  else()
    message(STATUS "QMonitor: bundled Protobuf version unavailable; using direct device queries")
  endif()
endif()
# The SDK may bundle the matching Protobuf library under dev/proto and its
# headers under dev/inc. Keep these hints local to this dependency lookup;
# ordinary system development files and explicit user paths still work.
function(_QMonitor_find_protobuf)
  foreach(_root IN LISTS _QMonitor_roots)
    list(APPEND CMAKE_PREFIX_PATH "${_root}/dev/proto" "${_root}/dev" "${_root}")
    list(APPEND CMAKE_INCLUDE_PATH "${_root}/dev/inc")
  endforeach()
  foreach(_include IN ITEMS "${QMonitor_INCLUDE_DIR}" "${QMonitor_PROTOCOL_INCLUDE_DIR}")
    if(_include)
      list(APPEND CMAKE_PREFIX_PATH "${_include}/../proto")
      list(APPEND CMAKE_INCLUDE_PATH "${_include}")
    endif()
  endforeach()
  find_package(Protobuf ${QMonitor_PROTOBUF_VERSION} EXACT QUIET)
  set(Protobuf_FOUND "${Protobuf_FOUND}" PARENT_SCOPE)
endfunction()
set(QMonitor_PROTOBUF_FOUND FALSE)
if(QMonitor_PROTOBUF_VERSION)
  _QMonitor_find_protobuf()
endif()
set(_QMonitor_protobuf_target protobuf::libprotobuf)
if(QMonitor_PROTOBUF_LIBRARY AND QMonitor_PROTOBUF_VERSION)
  # Use the selected SDK runtime, with matching headers. If its version cannot
  # be determined, keep the optional module disabled even if system headers exist.
  # A failed find_package may already have created a target for an incompatible
  # system Protobuf; use a separate target rather than changing that dependency.
  set(QMonitor_PROTOBUF_FOUND FALSE)
  set(QMonitor_PROTOBUF_INCLUDE_DIR "")
  if(TARGET protobuf::libprotobuf)
    get_target_property(_QMonitor_protobuf_includes protobuf::libprotobuf INTERFACE_INCLUDE_DIRECTORIES)
    foreach(_include IN LISTS _QMonitor_protobuf_includes)
      qmonitor_protobuf_header_version("${_include}" _header_version)
      if(_header_version VERSION_EQUAL QMonitor_PROTOBUF_VERSION)
        set(QMonitor_PROTOBUF_INCLUDE_DIR "${_include}")
        break()
      endif()
    endforeach()
  endif()
  if(NOT QMonitor_PROTOBUF_INCLUDE_DIR AND QMonitor_PROTOBUF_URL)
    qmonitor_download_protobuf_headers("${QMonitor_PROTOBUF_VERSION}" "${QMonitor_PROTOBUF_URL}"
      QMonitor_PROTOBUF_INCLUDE_DIR)
  endif()
  if(QMonitor_PROTOBUF_INCLUDE_DIR)
    if(NOT TARGET QMonitor::Protobuf)
      add_library(QMonitor::Protobuf UNKNOWN IMPORTED GLOBAL)
    endif()
    set_target_properties(QMonitor::Protobuf PROPERTIES
      IMPORTED_LOCATION "${QMonitor_PROTOBUF_LIBRARY}"
      INTERFACE_INCLUDE_DIRECTORIES "${QMonitor_PROTOBUF_INCLUDE_DIR}")
    set(_QMonitor_protobuf_target QMonitor::Protobuf)
    set(QMonitor_PROTOBUF_FOUND TRUE)
  endif()
endif()
if(QMonitor_PROTOBUF_VERSION AND NOT QMonitor_PROTOBUF_FOUND)
  message(STATUS "QMonitor: Protobuf ${QMonitor_PROTOBUF_VERSION} development headers and runtime unavailable")
endif()

# Recheck when the SDK or dependency paths change, including cached paths.
unset(QMonitor_API_USABLE CACHE)
if(QMonitor_INCLUDE_DIR AND QMonitor_PROTOCOL_INCLUDE_DIR AND QMonitor_LIBRARY AND
   QMonitor_PROTOBUF_FOUND AND Threads_FOUND)
  cmake_push_check_state(RESET)
  set(CMAKE_REQUIRED_INCLUDES ${QMonitor_PROTOCOL_INCLUDE_DIR} ${QMonitor_INCLUDE_DIR}
    ${PROJECT_SOURCE_DIR}/include ${PROJECT_SOURCE_DIR}/src/qmonitor)
  set(CMAKE_REQUIRED_LIBRARIES ${QMonitor_LIBRARY} ${_QMonitor_protobuf_target} Threads::Threads)
  # Compile and link the actual bridge so an unsupported SDK selects fallback
  # at configure time instead of failing later while building nvtop.
  check_cxx_source_compiles("
    #include \"${PROJECT_SOURCE_DIR}/src/qmonitor/qmonitor.cpp\"
    int main() { return 0; }
  " QMonitor_API_USABLE)
  cmake_pop_check_state()
endif()

find_package_handle_standard_args(QMonitor REQUIRED_VARS
  QMonitor_INCLUDE_DIR QMonitor_PROTOCOL_INCLUDE_DIR QMonitor_LIBRARY
  QMonitor_PROTOBUF_FOUND Threads_FOUND QMonitor_API_USABLE)
if(QMonitor_FOUND AND NOT TARGET QMonitor::SDK)
  add_library(QMonitor::SDK UNKNOWN IMPORTED GLOBAL)
  set_target_properties(QMonitor::SDK PROPERTIES
    IMPORTED_LOCATION "${QMonitor_LIBRARY}"
    INTERFACE_INCLUDE_DIRECTORIES "${QMonitor_PROTOCOL_INCLUDE_DIR};${QMonitor_INCLUDE_DIR}"
    INTERFACE_LINK_LIBRARIES "${_QMonitor_protobuf_target};Threads::Threads")
endif()
mark_as_advanced(QMonitor_INCLUDE_DIR QMonitor_PROTOCOL_INCLUDE_DIR QMonitor_LIBRARY
  QMonitor_PROTOBUF_LIBRARY QMonitor_API_USABLE)
unset(_QMonitor_roots)
unset(_QMonitor_proto_roots)
unset(_QMonitor_sdk_roots)
unset(_QMonitor_protobuf_target)
unset(_QMonitor_protobuf_includes)
