cmake_minimum_required(VERSION 3.18)

#///////////////////////////////////////////////////////////////////#
#                              PROJECT                              #
#///////////////////////////////////////////////////////////////////#

project(nvtop VERSION 3.4.0
  LANGUAGES C CXX)

option(NVTOP_BUILD_LAYOUT_PREVIEW "Build the interactive layout preview with simulated GPUs" OFF)
option(NVTOP_BUILD_AGGREGATOR "Build nvtop-aggregate when the C++ compiler has C++17 and threads are available" ON)

set(default_build_type "Release")
# Default build type
if(NOT CMAKE_BUILD_TYPE AND NOT CMAKE_CONFIGURATION_TYPES)
  message(STATUS "Setting build type to '${default_build_type}' as none was specified.")
  set(CMAKE_BUILD_TYPE "${default_build_type}" CACHE
    STRING "Choose the type of build." FORCE)
endif()
set_property(CACHE CMAKE_BUILD_TYPE PROPERTY STRINGS
  "Debug" "Release" "MinSizeRel" "RelWithDebInfo")
set(CMAKE_EXPORT_COMPILE_COMMANDS ON)

#///////////////////////////////////////////////////////////////////#
#                           DEPENDENCIES                            #
#///////////////////////////////////////////////////////////////////#

list(APPEND CMAKE_MODULE_PATH ${CMAKE_CURRENT_SOURCE_DIR}/cmake/modules ${CMAKE_CURRENT_SOURCE_DIR}/cmake)

set(CURSES_NEED_NCURSES TRUE)
# Try to find ncurses with unicode support first
set(CURSES_NEED_WIDE TRUE)
find_package(Curses QUIET)
if (NOT CURSES_FOUND)
  # Fallback to regular ncurses library, which may also support unicode!
  set(CURSES_NEED_WIDE FALSE)
  find_package(Curses REQUIRED)
endif()

add_library(ncurses INTERFACE IMPORTED)
set_property(TARGET ncurses PROPERTY
  INTERFACE_INCLUDE_DIRECTORIES ${CURSES_INCLUDE_DIRS})
set_property(TARGET ncurses PROPERTY
  INTERFACE_LINK_LIBRARIES ${CURSES_LIBRARIES})
# Only use the wide character API when the curses library found provides it.
# Which search succeeded does not tell: the header may enable the API for a
# narrow library (e.g. with a curses.h shared by both), a narrow library found
# by an earlier configure stays cached for the wide search, and some systems
# ship the wide functions in a library named ncurses. So build and link a
# program calling them. Checked on every configure, as the library may change.
# When it works, the code is built with NVTOP_HAVE_WIDE_CURSES, its only wide
# character switch, and with what makes the header declare the wide API, which
# it otherwise derives from the platform's feature-test macros:
# NCURSES_WIDECHAR, or _XOPEN_SOURCE_EXTENDED for older headers. The program is
# built the same way.
include(CheckCSourceCompiles)
set(CMAKE_REQUIRED_INCLUDES ${CURSES_INCLUDE_DIRS})
set(CMAKE_REQUIRED_DEFINITIONS -DNCURSES_WIDECHAR=1 -D_XOPEN_SOURCE_EXTENDED=1 -DNCURSES_ENABLE_STDBOOL_H=1)
set(CMAKE_REQUIRED_LIBRARIES ${CURSES_LIBRARIES})
unset(NVTOP_CURSES_HAS_WIDE_API CACHE)
check_c_source_compiles("
#include <ncurses.h>
#include <wchar.h>
int main(void) {
  cchar_t cell;
  wchar_t text[2] = {L'a', 0};
  setcchar(&cell, text, 0, 0, NULL);
  wadd_wch(stdscr, &cell);
  mvwin_wch(stdscr, 0, 0, &cell);
  getcchar(&cell, text, NULL, NULL, NULL);
  return waddnwstr(stdscr, text, 1);
}" NVTOP_CURSES_HAS_WIDE_API)
unset(CMAKE_REQUIRED_INCLUDES)
unset(CMAKE_REQUIRED_DEFINITIONS)
unset(CMAKE_REQUIRED_LIBRARIES)
if (NVTOP_CURSES_HAS_WIDE_API)
  set_property(TARGET ncurses PROPERTY
    INTERFACE_COMPILE_DEFINITIONS NVTOP_HAVE_WIDE_CURSES=1 NCURSES_WIDECHAR=1 _XOPEN_SOURCE_EXTENDED=1)
endif()
add_compile_definitions(NCURSES_ENABLE_STDBOOL_H=1)

#///////////////////////////////////////////////////////////////////#
#                        COMPILATION OPTIONS                        #
#///////////////////////////////////////////////////////////////////#

# Use full RPATH on build tree
set(CMAKE_SKIP_BUILD_RPATH FALSE)
# Do not build with install RPATH
set(CMAKE_BUILD_WITH_INSTALL_RPATH FALSE)
# Set the RPATH when install
set(CMAKE_INSTALL_RPATH_USE_LINK_PATH TRUE)
# Only set RPATH if the installation directory is not a system directory
LIST(FIND
  CMAKE_PLATFORM_IMPLICIT_LINK_DIRECTORIES "${CMAKE_INSTALL_PREFIX}/lib"
  isSystemDir)
if("${isSystemDir}" STREQUAL "-1")
  set(CMAKE_INSTALL_RPATH "${CMAKE_INSTALL_PREFIX}/lib")
else()
  set(CMAKE_INSTALL_RPATH "")
endif()

if(APPLE)
  set(APPLE_SUPPORT_DEFAULT ON)
  set(NVIDIA_SUPPORT_DEFAULT OFF)
  set(AMDGPU_SUPPORT_DEFAULT OFF)
  set(RADEON_SUPPORT_DEFAULT OFF)
  set(INTEL_SUPPORT_DEFAULT OFF)
  set(MSM_SUPPORT_DEFAULT OFF)
  set(PANFROST_SUPPORT_DEFAULT OFF)
  set(PANTHOR_SUPPORT_DEFAULT OFF)
  set(ASCEND_SUPPORT_DEFAULT OFF)
  set(METAX_SUPPORT_DEFAULT OFF)
  set(IXML_SUPPORT_DEFAULT OFF)
elseif(ASCEND_SUPPORT)
  set(APPLE_SUPPORT_DEFAULT OFF)
  set(NVIDIA_SUPPORT_DEFAULT OFF)
  set(AMDGPU_SUPPORT_DEFAULT OFF)
  set(RADEON_SUPPORT_DEFAULT OFF)
  set(INTEL_SUPPORT_DEFAULT OFF)
  set(MSM_SUPPORT_DEFAULT OFF)
  set(PANFROST_SUPPORT_DEFAULT OFF)
  set(PANTHOR_SUPPORT_DEFAULT OFF)
  set(ASCEND_SUPPORT_DEFAULT ON)
  set(METAX_SUPPORT_DEFAULT OFF)
  set(IXML_SUPPORT_DEFAULT OFF)
else()
  set(APPLE_SUPPORT_DEFAULT OFF)
  set(NVIDIA_SUPPORT_DEFAULT ON)
  set(AMDGPU_SUPPORT_DEFAULT ON)
  set(RADEON_SUPPORT_DEFAULT ON)
  set(INTEL_SUPPORT_DEFAULT ON)
  set(V3D_SUPPORT_DEFAULT ON)
  set(MSM_SUPPORT_DEFAULT ON)
  set(PANFROST_SUPPORT_DEFAULT ON)
  set(PANTHOR_SUPPORT_DEFAULT ON)
  set(ASCEND_SUPPORT_DEFAULT OFF)
  set(METAX_SUPPORT_DEFAULT ON)
  set(IXML_SUPPORT_DEFAULT ON)
endif()

# TPU, Enflame GCU, Gaudi and T-Head PPU support is only available on Linux
if (CMAKE_SYSTEM_NAME STREQUAL "Linux" AND NOT ASCEND_SUPPORT)
  # Check for libtpuinfo.so to set the default for TPU support
  find_library(LIBTPUINFO
    NAMES libtpuinfo.so
    PATHS /usr/lib /usr/lib64 /usr/local/lib /usr/local/lib64
    HINTS ${CMAKE_INSTALL_PREFIX}/lib ${CMAKE_INSTALL_PREFIX}/lib64 lib lib64
  )
  if (NOT LIBTPUINFO)
    set(TPU_SUPPORT_DEFAULT OFF)
  else()
    set(TPU_SUPPORT_DEFAULT ON)
  endif()
  set(ENFLAME_SUPPORT_DEFAULT ON)
  set(GAUDI_SUPPORT_DEFAULT ON)
  set(PPU_SUPPORT_DEFAULT ON)
else()
  set(TPU_SUPPORT_DEFAULT OFF)
  set(ENFLAME_SUPPORT_DEFAULT OFF)
  set(GAUDI_SUPPORT_DEFAULT OFF)
  set(PPU_SUPPORT_DEFAULT OFF)
endif()

# Rockchip support is only available on Linux on arm
# Enable Rockchip support only on ARM Linux
if (CMAKE_SYSTEM_NAME STREQUAL "Linux" AND NOT ASCEND_SUPPORT AND
    (CMAKE_SYSTEM_PROCESSOR MATCHES "armv7" OR CMAKE_SYSTEM_PROCESSOR MATCHES "aarch64"))
  set(ROCKCHIP_SUPPORT_DEFAULT ON)
else()
  set(ROCKCHIP_SUPPORT_DEFAULT OFF)
endif()

# NVIDIA Tegra (Jetson) support through the nvgpu driver is only available on
# Linux. It only reads sysfs, so it is also built where no Tegra exists.
if (CMAKE_SYSTEM_NAME STREQUAL "Linux" AND NOT ASCEND_SUPPORT)
  set(TEGRA_SUPPORT_DEFAULT ON)
else()
  set(TEGRA_SUPPORT_DEFAULT OFF)
endif()

# Intel NPU support (intel_vpu accel driver) is only available on Linux
if (CMAKE_SYSTEM_NAME STREQUAL "Linux" AND NOT ASCEND_SUPPORT)
  set(INTEL_NPU_SUPPORT_DEFAULT ON)
else()
  set(INTEL_NPU_SUPPORT_DEFAULT OFF)
endif()

# AMD NPU support (amdxdna accel driver) is only available on Linux
if (CMAKE_SYSTEM_NAME STREQUAL "Linux" AND NOT ASCEND_SUPPORT)
  set(AMD_NPU_SUPPORT_DEFAULT ON)
  set(QUALCOMM_CLOUD_AI_SUPPORT_DEFAULT ON)
else()
  set(AMD_NPU_SUPPORT_DEFAULT OFF)
  set(QUALCOMM_CLOUD_AI_SUPPORT_DEFAULT OFF)
endif()

# Tenstorrent support is only available on Linux
if (CMAKE_SYSTEM_NAME STREQUAL "Linux" AND NOT ASCEND_SUPPORT)
  set(TENSTORRENT_SUPPORT_DEFAULT ON)
else()
  set(TENSTORRENT_SUPPORT_DEFAULT OFF)
endif()

option(NVIDIA_SUPPORT "Build support for NVIDIA GPUs through libnvml" ${NVIDIA_SUPPORT_DEFAULT})
option(AMDGPU_SUPPORT "Build support for AMD GPUs through amdgpu driver" ${AMDGPU_SUPPORT_DEFAULT})
option(RADEON_SUPPORT "Build support for ATI/AMD GPUs through radeon driver" ${RADEON_SUPPORT_DEFAULT})
option(INTEL_SUPPORT "Build support for Intel GPUs through i915 or xe driver" ${INTEL_SUPPORT_DEFAULT})
option(MSM_SUPPORT "Build support for Adreno GPUs through msm driver" ${MSM_SUPPORT_DEFAULT})
option(APPLE_SUPPORT "Build support for Apple GPUs through Metal" ${APPLE_SUPPORT_DEFAULT})
option(PANFROST_SUPPORT "Build support for Mali GPUs through panfrost driver" ${PANFROST_SUPPORT_DEFAULT})
option(PANTHOR_SUPPORT "Build support for Mali GPUs through panthor driver" ${PANTHOR_SUPPORT_DEFAULT})
option(ASCEND_SUPPORT "Build support for Ascend NPUs through Ascend DCMI" ${ASCEND_SUPPORT_DEFAULT})
option(V3D_SUPPORT "Build support for Raspberrypi through v3d" ${V3D_SUPPORT_DEFAULT})
option(TPU_SUPPORT "Build support for Google TPUs through GRPC" ${TPU_SUPPORT_DEFAULT})
option(ROCKCHIP_SUPPORT "Enable support for Rockchip NPU" ${ROCKCHIP_SUPPORT_DEFAULT})
option(TEGRA_SUPPORT "Build support for NVIDIA Tegra (Jetson) GPUs through the nvgpu driver" ${TEGRA_SUPPORT_DEFAULT})
option(INTEL_NPU_SUPPORT "Build support for Intel NPUs through the intel_vpu driver" ${INTEL_NPU_SUPPORT_DEFAULT})
option(AMD_NPU_SUPPORT "Build support for AMD NPUs through the amdxdna driver" ${AMD_NPU_SUPPORT_DEFAULT})
option(QUALCOMM_CLOUD_AI_SUPPORT "Build support for Qualcomm Cloud AI accelerators through the qaic driver" ${QUALCOMM_CLOUD_AI_SUPPORT_DEFAULT})
option(QUALCOMM_CLOUD_AI_QMONITOR_SUPPORT "Use the Qualcomm QMonitor SDK for Qualcomm Cloud AI utilization when available" ON)
option(METAX_SUPPORT "Build support for MetaX GPUs through libmxsml" ${METAX_SUPPORT_DEFAULT})
option(ENFLAME_SUPPORT "Build support for Enflame GCUs through libefml" ${ENFLAME_SUPPORT_DEFAULT})
option(TENSTORRENT_SUPPORT "Build support for Tenstorrent accelerators through tt-kmd" ${TENSTORRENT_SUPPORT_DEFAULT})
option(IXML_SUPPORT "Build support for Iluvatar CoreX GPUs through libixml" ${IXML_SUPPORT_DEFAULT})
option(GAUDI_SUPPORT "Build support for Intel Gaudi HPUs through libhlml" ${GAUDI_SUPPORT_DEFAULT})

option(PPU_SUPPORT "Build support for T-Head PPUs through libhgml" ${PPU_SUPPORT_DEFAULT})

add_subdirectory(src)

#///////////////////////////////////////////////////////////////////#
#                             INSTALL                               #
#///////////////////////////////////////////////////////////////////#

string(TIMESTAMP TODAY_MANPAGE "%B %Y")
string(TIMESTAMP TODAY_ISO_8601 "%Y-%m-%d")
configure_file(
  "${CMAKE_CURRENT_SOURCE_DIR}/manpage/nvtop.in"
  "${CMAKE_CURRENT_BINARY_DIR}/manpage/nvtop"
  IMMEDIATE @ONLY)
configure_file(
  "${CMAKE_CURRENT_SOURCE_DIR}/desktop/nvtop.metainfo.xml.in"
  "${CMAKE_CURRENT_BINARY_DIR}/desktop/io.github.syllo.nvtop.metainfo.xml"
  IMMEDIATE @ONLY)
install(FILES
  "${CMAKE_CURRENT_BINARY_DIR}/manpage/nvtop"
  DESTINATION share/man/man1/
  PERMISSIONS OWNER_READ OWNER_WRITE GROUP_READ WORLD_READ
  RENAME nvtop.1)
if(NVTOP_AGGREGATOR_BUILT)
  configure_file(
    "${CMAKE_CURRENT_SOURCE_DIR}/manpage/nvtop-aggregate.in"
    "${CMAKE_CURRENT_BINARY_DIR}/manpage/nvtop-aggregate"
    IMMEDIATE @ONLY)
  install(FILES
    "${CMAKE_CURRENT_BINARY_DIR}/manpage/nvtop-aggregate"
    DESTINATION share/man/man1/
    PERMISSIONS OWNER_READ OWNER_WRITE GROUP_READ WORLD_READ
    RENAME nvtop-aggregate.1)
endif()
install(FILES
  "${CMAKE_CURRENT_SOURCE_DIR}/desktop/nvtop.svg"
  DESTINATION share/icons/hicolor/scalable/apps
  PERMISSIONS OWNER_READ OWNER_WRITE GROUP_READ WORLD_READ)
install(FILES
  "${CMAKE_CURRENT_SOURCE_DIR}/desktop/nvtop.desktop"
  DESTINATION share/applications
  PERMISSIONS OWNER_READ OWNER_WRITE GROUP_READ WORLD_READ)
install(FILES
  "${CMAKE_CURRENT_BINARY_DIR}/desktop/io.github.syllo.nvtop.metainfo.xml"
  DESTINATION share/metainfo
  PERMISSIONS OWNER_READ OWNER_WRITE GROUP_READ WORLD_READ)

configure_file(
  "${CMAKE_CURRENT_SOURCE_DIR}/cmake/cmake_uninstall.cmake.in"
  "${CMAKE_CURRENT_BINARY_DIR}/cmake_uninstall.cmake"
  IMMEDIATE @ONLY)
add_custom_target(uninstall
  COMMAND ${CMAKE_COMMAND} -P
  ${CMAKE_CURRENT_BINARY_DIR}/cmake_uninstall.cmake)

#///////////////////////////////////////////////////////////////////#
#                             TESTING                               #
#///////////////////////////////////////////////////////////////////#


if (NOT CMAKE_BUILD_TYPE STREQUAL "Debug")
  option(BUILD_TESTING "Build tests" OFF)
endif()
include(CTest)
add_subdirectory(tests)
