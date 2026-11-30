# SPDX-License-Identifier: GPL-3.0-or-later

# Read version declarations without evaluating SDK CMake code. Ignore comments
# and ambiguous declarations rather than guessing which release to download.
function(_qmonitor_protobuf_file_version path kind version_out)
  set(${version_out} "" PARENT_SCOPE)
  if(NOT EXISTS "${path}")
    return()
  endif()
  file(READ "${path}" _contents)
  string(REGEX REPLACE "#[^\n]*" "" _contents "${_contents}")
  if(kind STREQUAL "pc")
    file(STRINGS "${path}" _lines)
    set(_matches)
    foreach(_line IN LISTS _lines)
      if(_line MATCHES "^[ \t]*Version[ \t]*:[ \t]*[0-9]+[.][0-9]+[.][0-9]+[ \t\r]*(#.*)?$")
        list(APPEND _matches "${_line}")
      endif()
    endforeach()
  else()
    string(REGEX MATCHALL
      "[Ss][Ee][Tt][ \t\r\n]*[(][ \t\r\n]*(PACKAGE_VERSION|[Pp][Rr][Oo][Tt][Oo][Bb][Uu][Ff]_VERSION)[ \t\r\n]+\"?[0-9]+[.][0-9]+[.][0-9]+\"?[ \t\r\n]*[)]"
      _matches "${_contents}")
    if(kind STREQUAL "example")
      string(REGEX MATCHALL "protobuf-cpp-[0-9]+[.][0-9]+[.][0-9]+[.](zip|tar[.]gz)"
        _archives "${_contents}")
      list(APPEND _matches ${_archives})
    endif()
  endif()
  set(_versions)
  foreach(_match IN LISTS _matches)
    string(REGEX MATCH "[0-9]+[.][0-9]+[.][0-9]+" _version "${_match}")
    list(APPEND _versions "${_version}")
  endforeach()
  list(REMOVE_DUPLICATES _versions)
  list(LENGTH _versions _count)
  if(_count EQUAL 1)
    list(GET _versions 0 _version)
    set(${version_out} "${_version}" PARENT_SCOPE)
  endif()
endfunction()

# Search beside the selected runtime, not in unrelated system packages or
# another SDK. These cover a flat dev/proto directory and normal lib layouts.
function(qmonitor_protobuf_metadata_version library version_out source_out)
  set(${version_out} "" PARENT_SCOPE)
  set(${source_out} "" PARENT_SCOPE)
  if(NOT EXISTS "${library}")
    return()
  endif()
  get_filename_component(_directory "${library}" DIRECTORY)
  get_filename_component(_parent "${_directory}" DIRECTORY)
  set(_prefixes "${_directory}" "${_parent}")
  get_filename_component(_parent_name "${_parent}" NAME)
  if(_parent_name STREQUAL "lib" OR _parent_name STREQUAL "lib64" OR _parent_name STREQUAL "dev")
    get_filename_component(_prefix "${_parent}" DIRECTORY)
    list(APPEND _prefixes "${_prefix}")
  endif()
  set(_pc_files)
  set(_cmake_files)
  foreach(_prefix IN LISTS _prefixes)
    foreach(_suffix IN ITEMS "" pkgconfig lib/pkgconfig lib64/pkgconfig
        "lib/${CMAKE_LIBRARY_ARCHITECTURE}/pkgconfig" share/pkgconfig)
      list(APPEND _pc_files "${_prefix}/${_suffix}/protobuf.pc")
    endforeach()
    foreach(_suffix IN ITEMS "" cmake lib/cmake lib64/cmake
        "lib/${CMAKE_LIBRARY_ARCHITECTURE}/cmake" share/cmake share)
      foreach(_package IN ITEMS "" protobuf Protobuf)
        foreach(_name IN ITEMS protobuf-config-version.cmake ProtobufConfigVersion.cmake
            protobuf-config.cmake ProtobufConfig.cmake)
          list(APPEND _cmake_files "${_prefix}/${_suffix}/${_package}/${_name}")
        endforeach()
      endforeach()
    endforeach()
  endforeach()
  foreach(_kind IN ITEMS pc cmake)
    foreach(_path IN LISTS _${_kind}_files)
      _qmonitor_protobuf_file_version("${_path}" "${_kind}" _version)
      if(_version)
        set(${version_out} "${_version}" PARENT_SCOPE)
        set(${source_out} "${_path}" PARENT_SCOPE)
        return()
      endif()
    endforeach()
  endforeach()
endfunction()

# Prefer package metadata, then the linked runtime's diagnostic, then the
# release declared by the owning SDK's examples. The real bridge compile/link
# check remains the final compatibility gate, including for stale metadata.
function(qmonitor_protobuf_version library sdk_roots version_out source_out)
  set(${version_out} "" PARENT_SCOPE)
  set(${source_out} "" PARENT_SCOPE)
  if(NOT EXISTS "${library}")
    return()
  endif()
  qmonitor_protobuf_metadata_version("${library}" _version _source)
  if(NOT _version)
    qmonitor_protobuf_library_version("${library}" _version)
    set(_source "library probe")
  endif()
  if(NOT _version)
    foreach(_root IN LISTS sdk_roots)
      get_filename_component(_root "${_root}" ABSOLUTE)
      file(RELATIVE_PATH _relative "${_root}" "${library}")
      if(_relative MATCHES "^[.][.](/|$)" OR IS_ABSOLUTE "${_relative}")
        continue()
      endif()
      foreach(_example IN ITEMS examples/cpp/CMakeLists.txt examples/CMakeLists.txt
          dev/examples/cpp/CMakeLists.txt dev/examples/CMakeLists.txt)
        set(_source "${_root}/${_example}")
        _qmonitor_protobuf_file_version("${_source}" example _version)
        if(_version)
          break()
        endif()
      endforeach()
      if(_version)
        break()
      endif()
    endforeach()
  endif()
  if(_version)
    set(${version_out} "${_version}" PARENT_SCOPE)
    set(${source_out} "${_source}" PARENT_SCOPE)
  endif()
endfunction()

# Ask the legacy runtime's version-check routine for the linked Protobuf
# version without needing its missing headers.
# The helper links only Protobuf, never libQAic or an accelerator client.
function(qmonitor_protobuf_library_version library version_out)
  set(${version_out} "" PARENT_SCOPE)
  if(NOT EXISTS "${library}" OR
     (CMAKE_CROSSCOMPILING AND NOT CMAKE_CROSSCOMPILING_EMULATOR))
    return()
  endif()
  set(_directory "${CMAKE_BINARY_DIR}/CMakeFiles/qmonitor-protobuf-version")
  set(_probe "${_directory}/probe${CMAKE_EXECUTABLE_SUFFIX}")
  # Recheck even when an archive is replaced in place. Do not reuse a result
  # from a previous SDK or compiler, and allow cross builds to skip execution.
  unset(_QMonitor_protobuf_version_compiles CACHE)
  set(CMAKE_TRY_COMPILE_TARGET_TYPE EXECUTABLE)
  try_compile(_QMonitor_protobuf_version_compiles "${_directory}"
    "${CMAKE_CURRENT_FUNCTION_LIST_DIR}/QMonitorProtobufVersion.cpp"
    LINK_LIBRARIES "${library}" Threads::Threads
    CXX_STANDARD 11 CXX_STANDARD_REQUIRED ON COPY_FILE "${_probe}")
  if(_QMonitor_protobuf_version_compiles)
    execute_process(COMMAND ${CMAKE_CROSSCOMPILING_EMULATOR} "${_probe}"
      RESULT_VARIABLE _result OUTPUT_VARIABLE _output ERROR_QUIET TIMEOUT 5)
    if(_result STREQUAL "0" AND
       _output MATCHES "installed version [(]([0-9]+[.][0-9]+[.][0-9]+)[)]")
      set(${version_out} "${CMAKE_MATCH_1}" PARENT_SCOPE)
    endif()
  endif()
  unset(_QMonitor_protobuf_version_compiles CACHE)
endfunction()

function(qmonitor_protobuf_download_url version url_out)
  set(${url_out} "" PARENT_SCOPE)
  # Legacy 3.x releases supply the standalone C++ archive. From 3.21 onward,
  # the release tag omits the 3.x language-version prefix.
  if(version MATCHES "^3[.]([0-9]+)[.]([0-9]+)$")
    if(CMAKE_MATCH_1 GREATER_EQUAL 21)
      set(_release "${CMAKE_MATCH_1}.${CMAKE_MATCH_2}")
    else()
      set(_release "${version}")
    endif()
    set(${url_out}
      "https://github.com/protocolbuffers/protobuf/releases/download/v${_release}/protobuf-cpp-${version}.zip"
      PARENT_SCOPE)
  endif()
endfunction()

function(qmonitor_protobuf_header_version include_dir version_out)
  set(${version_out} "" PARENT_SCOPE)
  set(_common "${include_dir}/google/protobuf/stubs/common.h")
  if(NOT EXISTS "${_common}" OR NOT EXISTS "${include_dir}/google/protobuf/message.h")
    return()
  endif()
  file(STRINGS "${_common}" _version_line
    REGEX "^#define[ \t]+GOOGLE_PROTOBUF_VERSION[ \t]+[0-9]+")
  if(_version_line MATCHES "GOOGLE_PROTOBUF_VERSION[ \t]+([0-9]+)")
    set(_encoded "${CMAKE_MATCH_1}")
    math(EXPR _major "${_encoded} / 1000000")
    math(EXPR _minor "${_encoded} / 1000 % 1000")
    math(EXPR _patch "${_encoded} % 1000")
    set(${version_out} "${_major}.${_minor}.${_patch}" PARENT_SCOPE)
  endif()
endfunction()

# Download the source archive for its headers, using the SDK's bundled runtime
# without configuring or building Protobuf. Keep the cache in nvtop's build tree,
# independent of any files left by builds of Qualcomm's examples.
function(qmonitor_download_protobuf_headers version url include_out)
  set(${include_out} "" PARENT_SCOPE)
  set(_directory "${CMAKE_BINARY_DIR}/_deps/qmonitor-protobuf-${version}")
  set(_include "${_directory}/protobuf-${version}/src")
  qmonitor_protobuf_header_version("${_include}" _cached_version)
  if(_cached_version VERSION_EQUAL "${version}")
    set(${include_out} "${_include}" PARENT_SCOPE)
    return()
  endif()
  if(NOT QMonitor_DOWNLOAD_PROTOBUF)
    return()
  endif()

  message(STATUS "QMonitor: downloading Protobuf ${version} headers")
  file(MAKE_DIRECTORY "${_directory}")
  set(_archive "${_directory}/protobuf.archive")
  file(DOWNLOAD "${url}" "${_archive}" STATUS _status
    TLS_VERIFY ON TIMEOUT 60 INACTIVITY_TIMEOUT 15)
  list(GET _status 0 _code)
  if(NOT _code EQUAL 0)
    list(GET _status 1 _error)
    message(STATUS "QMonitor: Protobuf header download failed: ${_error}")
    file(REMOVE "${_archive}")
    return()
  endif()
  # Unlike file(ARCHIVE_EXTRACT), a subprocess lets a corrupt archive select
  # the optional-module fallback instead of aborting the nvtop configure.
  execute_process(COMMAND "${CMAKE_COMMAND}" -E tar xf "${_archive}"
    WORKING_DIRECTORY "${_directory}" RESULT_VARIABLE _result
    OUTPUT_QUIET ERROR_QUIET TIMEOUT 30)
  file(REMOVE "${_archive}")
  qmonitor_protobuf_header_version("${_include}" _downloaded_version)
  if(_result STREQUAL "0" AND _downloaded_version VERSION_EQUAL "${version}")
    set(${include_out} "${_include}" PARENT_SCOPE)
  else()
    file(REMOVE_RECURSE "${_directory}/protobuf-${version}")
    message(STATUS "QMonitor: downloaded archive does not provide Protobuf ${version} headers")
  endif()
endfunction()
