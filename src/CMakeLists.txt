include(CheckCSourceCompiles)

# The last year of the copyright notice in F1 help and --help, like the manual's date
string(TIMESTAMP NVTOP_BUILD_YEAR "%Y")
configure_file(
  "${PROJECT_SOURCE_DIR}/include/nvtop/version.h.in"
  "${PROJECT_BINARY_DIR}/include/nvtop/version.h"
  IMMEDIATE @ONLY)

# The interface and the process information, shared with the layout preview
set(nvtop_interface_sources
  interface.c
  process_filter.c
  hostname.c
  json/snapshot_writer.c
  interface_layout_selection.c
  interface_options.c
  interface_setup_win.c
  interface_ring_buffer.c
  extract_gpuinfo.c
  pcie_utilization.c
  time.c
  plot.c
  meter.c
  ini.c
)
if(UNIX AND NOT APPLE)
  set(nvtop_process_info_sources get_process_info_linux.c extract_processinfo_fdinfo.c)
elseif(APPLE)
  set(nvtop_process_info_sources get_process_info_mac.c get_process_info_mac_utils.c extract_processinfo_mac.c)
endif()

# Reading back the snapshots of nvtop -l, for the replay mode
set(nvtop_snapshot_reader_sources json/snapshot_reader.c json/cJSON.c)
# cJSON is kept as released, but for its global_error being _Thread_local, as
# the threads of nvtop-aggregate parse at once: do not warn about its code
# with the debug options
include(CheckCCompilerFlag)
check_c_compiler_flag(-Wno-float-equal compiler_has_Wno_float_equal)
if(compiler_has_Wno_float_equal)
  set_source_files_properties(json/cJSON.c PROPERTIES COMPILE_OPTIONS -Wno-float-equal)
endif()

add_executable(nvtop nvtop.c nvtop_monitor.c nvtop_replay.c ${nvtop_snapshot_reader_sources} ${nvtop_interface_sources} ${nvtop_process_info_sources})

if(NVTOP_BUILD_LAYOUT_PREVIEW)
  add_executable(nvtop-layout-preview
    layout_preview.c
    ${nvtop_interface_sources}
    ${nvtop_process_info_sources}
  )
  target_include_directories(nvtop-layout-preview PRIVATE ${PROJECT_SOURCE_DIR}/include ${PROJECT_BINARY_DIR}/include)
  target_compile_definitions(nvtop-layout-preview PRIVATE _GNU_SOURCE)
  set_property(TARGET nvtop-layout-preview PROPERTY C_STANDARD 11)
  target_link_libraries(nvtop-layout-preview PRIVATE ncurses m ${CMAKE_DL_LIBS})
endif()

check_c_source_compiles(
  "
  #include <stdlib.h>
  int main() {
    int *buf = NULL;
    buf = reallocarray(buf, 15, sizeof(*buf));
    return EXIT_SUCCESS;
  }
  "
  HAS_REALLOCARRAY
)

if(HAS_REALLOCARRAY)
  target_compile_definitions(nvtop PRIVATE HAS_REALLOCARRAY)
  if(NVTOP_BUILD_LAYOUT_PREVIEW)
    target_compile_definitions(nvtop-layout-preview PRIVATE HAS_REALLOCARRAY)
  endif()
endif()

option(USE_LIBUDEV_OVER_LIBSYSTEMD "Use libudev, even if libsystemd is present" OFF)

if(NVIDIA_SUPPORT)
  target_sources(nvtop PRIVATE extract_gpuinfo_nvidia.c)
endif()

if(NOUVEAU_SUPPORT)
  target_sources(nvtop PRIVATE extract_gpuinfo_nouveau.c)
endif()

if(ASCEND_SUPPORT)
  target_sources(nvtop PRIVATE extract_gpuinfo_ascend.c)
  find_package(Threads REQUIRED)
  set(ASCEND_ROOT "" CACHE PATH "Ascend toolkit/driver root (for example /usr/local/Ascend)")
  set(ASCEND_DCMI_HINTS
    "/usr/local/Ascend/driver/lib64/driver"
    "/usr/local/Ascend/driver/lib64"
    "/usr/local/Ascend/lib64")
  if(ASCEND_ROOT)
    list(PREPEND ASCEND_DCMI_HINTS
      "${ASCEND_ROOT}/driver/lib64/driver"
      "${ASCEND_ROOT}/driver/lib64"
      "${ASCEND_ROOT}/lib64")
  endif()
  find_library(DCMI_LIBRARY
    NAMES dcmi
    HINTS ${ASCEND_DCMI_HINTS}
    PATH_SUFFIXES driver lib64)
  if(NOT DCMI_LIBRARY)
    message(FATAL_ERROR "Ascend support enabled, but libdcmi.so was not found. Set ASCEND_ROOT to the Ascend installation root.")
  endif()
  message(STATUS "Found Ascend DCMI: ${DCMI_LIBRARY}")
  target_link_libraries(nvtop PRIVATE "${DCMI_LIBRARY}" Threads::Threads)
endif()

if(AMDGPU_SUPPORT OR RADEON_SUPPORT OR INTEL_SUPPORT OR V3D_SUPPORT OR QUALCOMM_CLOUD_AI_SUPPORT OR NOUVEAU_SUPPORT)
  find_package(UDev)
  find_package(Systemd)
  if((SYSTEMD_FOUND AND UDEV_FOUND AND USE_LIBUDEV_OVER_LIBSYSTEMD) OR(NOT SYSTEMD_FOUND AND UDEV_FOUND))
    set(NVTOP_DEVICE_DISCOVERY_DEFINITION USING_LIBUDEV)
    set(NVTOP_DEVICE_DISCOVERY_LIBRARY udev)
  elseif(SYSTEMD_FOUND)
    set(NVTOP_DEVICE_DISCOVERY_DEFINITION USING_LIBSYSTEMD)
    set(NVTOP_DEVICE_DISCOVERY_LIBRARY systemd)
  else()
    message(FATAL_ERROR "Neither libsystemd nor libudev were found; These are required for AMDGPU, INTEL, V3D, nouveau and Qualcomm Cloud AI support")
  endif()

  target_compile_definitions(nvtop PRIVATE ${NVTOP_DEVICE_DISCOVERY_DEFINITION})
  target_link_libraries(nvtop PRIVATE ${NVTOP_DEVICE_DISCOVERY_LIBRARY})
  target_sources(nvtop PRIVATE device_discovery_linux.c)
  # For the tests of the device discovery
  set(NVTOP_DEVICE_DISCOVERY_DEFINITION ${NVTOP_DEVICE_DISCOVERY_DEFINITION} PARENT_SCOPE)
  set(NVTOP_DEVICE_DISCOVERY_LIBRARY ${NVTOP_DEVICE_DISCOVERY_LIBRARY} PARENT_SCOPE)
endif()

if(AMDGPU_SUPPORT OR RADEON_SUPPORT OR INTEL_SUPPORT OR MSM_SUPPORT OR PANFROST_SUPPORT OR PANTHOR_SUPPORT)
  # Search for libdrm for AMDGPU and radeon support
  find_package(Libdrm)

  if(Libdrm_FOUND)
    message(STATUS "Found libdrm; Enabling support")
    target_include_directories(nvtop PRIVATE ${Libdrm_INCLUDE_DIRS})
  else()
    message(FATAL_ERROR "libdrm not found; This library is required for AMDGPU, INTEL, MSM, PANFROST and PANTHOR support")
    # CMake will exit if libdrm is not found
  endif()
endif()

if (AMDGPU_SUPPORT)
  target_sources(nvtop PRIVATE extract_gpuinfo_amdgpu.c)
  target_sources(nvtop PRIVATE extract_gpuinfo_amdgpu_utils.c)
endif()

if (RADEON_SUPPORT)
  target_sources(nvtop PRIVATE extract_gpuinfo_radeon.c)
endif()

if (MSM_SUPPORT)
  target_sources(nvtop PRIVATE extract_gpuinfo_msm.c)
  target_sources(nvtop PRIVATE extract_gpuinfo_msm_utils.c)

  pkg_check_modules(NPUPERF qcnpuperf)
  if (NPUPERF_FOUND)
    target_include_directories(nvtop
      PRIVATE
        ${NPUPERF_INCLUDE_DIRS}
    )

    target_link_libraries(nvtop
      PRIVATE
        ${NPUPERF_LIBRARIES}
    )
    target_sources(nvtop PRIVATE extract_npuinfo_qualcomm.c)
  else()
    message(STATUS "libqcnpuperf not found: Qualcomm NPU monitoring disabled")
  endif()
endif()

if(INTEL_SUPPORT)
  target_sources(nvtop PRIVATE extract_gpuinfo_intel.c)
  target_sources(nvtop PRIVATE extract_gpuinfo_intel_i915.c)
  target_sources(nvtop PRIVATE extract_gpuinfo_intel_xe.c)
endif()

if(V3D_SUPPORT)
  target_sources(nvtop PRIVATE extract_gpuinfo_v3d.c)
  target_sources(nvtop PRIVATE extract_gpuinfo_v3d_utils.c)
endif()

if(APPLE_SUPPORT)
  target_sources(nvtop PRIVATE
    extract_gpuinfo_apple.m
    extract_gpuinfo_apple_ioreport.c
    extract_gpuinfo_apple_pci.c
    extract_gpuinfo_apple_smc.c
    extract_gpuinfo_apple_utils.m)
  target_link_libraries(nvtop PRIVATE
    "-framework Metal"
    "-framework AppKit"
    "-framework CoreFoundation"
    "-framework Foundation"
    "-framework QuartzCore"
    "-framework IOKit")
endif()

if (PANFROST_SUPPORT)
  target_sources(nvtop PRIVATE extract_gpuinfo_panfrost.c)
  target_sources(nvtop PRIVATE extract_gpuinfo_panfrost_utils.c)
endif()

if (PANTHOR_SUPPORT)
  target_sources(nvtop PRIVATE extract_gpuinfo_panthor.c)
  target_sources(nvtop PRIVATE extract_gpuinfo_panthor_utils.c)
endif()

if ((PANFROST_SUPPORT) OR (PANTHOR_SUPPORT))
  target_sources(nvtop PRIVATE extract_gpuinfo_mali_common.c)
endif()

if(TPU_SUPPORT)
  find_library(LIBTPUINFO
    NAMES libtpuinfo.so
    PATHS /usr/lib /usr/lib64 /usr/local/lib /usr/local/lib64
    HINTS ${CMAKE_INSTALL_PREFIX}/lib ${CMAKE_INSTALL_PREFIX}/lib64 lib lib64
  )
  if (NOT LIBTPUINFO)
    message(WARNING "TPU Support enabled, but libtpuinfo.so not found in ldconfig path, we will not be able to read TPU usage")
    set(TPU_SUPPORT_DEFAULT OFF)
  endif()
  target_sources(nvtop PRIVATE extract_gpuinfo_tpu.c)
endif()

if(INTEL_NPU_SUPPORT)
  message(STATUS "Building with Intel NPU support")
  target_sources(nvtop PRIVATE extract_npuinfo_intel.c)
endif()

# The gpu_metrics table of amdgpu, which also has the NPU of the APUs
if(AMDGPU_SUPPORT OR AMD_NPU_SUPPORT)
  target_sources(nvtop PRIVATE extract_gpuinfo_amdgpu_metrics.c)
endif()

# The runtime PM pacing of the devices that a read can keep awake
if(AMDGPU_SUPPORT OR AMD_NPU_SUPPORT OR INTEL_SUPPORT OR NOUVEAU_SUPPORT)
  target_sources(nvtop PRIVATE device_runtime_pm.c)
  target_compile_definitions(nvtop PRIVATE NVTOP_DEVICE_RUNTIME_PM)
endif()

if(AMD_NPU_SUPPORT)
  message(STATUS "Building with AMD NPU support")
  target_sources(nvtop PRIVATE extract_npuinfo_amd.c)
endif()

if(QUALCOMM_CLOUD_AI_SUPPORT)
  if(NOT CMAKE_SYSTEM_NAME STREQUAL "Linux")
    message(FATAL_ERROR "Qualcomm Cloud AI support requires Linux")
  endif()
  message(STATUS "Building with Qualcomm Cloud AI support")
  target_sources(nvtop PRIVATE extract_npuinfo_qaic.c generic_netlink.c)
  if(QUALCOMM_CLOUD_AI_QMONITOR_SUPPORT)
    include(GNUInstallDirs)
    target_sources(nvtop PRIVATE qmonitor/qmonitor_loader.c)
    target_compile_definitions(nvtop PRIVATE NVTOP_HAVE_QMONITOR)
    # An explicit installed path avoids adding a custom executable RPATH,
    # including builds without the SDK that may load a separately built module.
    target_compile_definitions(nvtop PRIVATE NVTOP_QMONITOR_DIR="${CMAKE_INSTALL_FULL_LIBDIR}/nvtop")
    find_package(QMonitor QUIET)
    if(QMonitor_FOUND)
      add_subdirectory(qmonitor)
      message(STATUS "Qualcomm Cloud AI: optional QMonitor module enabled")
    else()
      message(STATUS "Qualcomm Cloud AI: QMonitor module not built; using PCI/firmware/hwmon queries")
    endif()
  endif()
endif()

if(ROCKCHIP_SUPPORT)
  message(STATUS "Building with Rockchip NPU support")

  target_sources(nvtop PRIVATE extract_npuinfo_rockchip.c)
endif()

if(TEGRA_SUPPORT)
  message(STATUS "Building with NVIDIA Tegra GPU support")
  find_package(Threads REQUIRED)
  target_sources(nvtop PRIVATE extract_gpuinfo_tegra.c)
  target_link_libraries(nvtop PRIVATE Threads::Threads)
  # The NVIDIA backend leaves the GPU of nvgpu to the Tegra backend.
  target_compile_definitions(nvtop PRIVATE TEGRA_SUPPORT)
endif()

if(METAX_SUPPORT)
  target_sources(nvtop PRIVATE extract_gpuinfo_metax.c)
endif()

if(ENFLAME_SUPPORT)
  message(STATUS "Building with Enflame GCU support")
  target_sources(nvtop PRIVATE extract_gcuinfo_enflame.c)
endif()

if(TENSTORRENT_SUPPORT)
  target_sources(nvtop PRIVATE extract_gpuinfo_tenstorrent.c)
endif()

if(PPU_SUPPORT)
  target_sources(nvtop PRIVATE extract_gpuinfo_ppu.c)
endif()

if(IXML_SUPPORT)
  message(STATUS "Building with Iluvatar CoreX GPU support")
  target_sources(nvtop PRIVATE extract_gpuinfo_ixml.c)
endif()

if(GAUDI_SUPPORT)
  message(STATUS "Building with Intel Gaudi HPU support")
  find_package(Threads REQUIRED)
  target_sources(nvtop PRIVATE extract_gpuinfo_gaudi.c)
  target_link_libraries(nvtop PRIVATE Threads::Threads)
  if(NVTOP_GAUDI_HAS_RESERVED_DRAM_SIZE)
    target_compile_definitions(nvtop PRIVATE NVTOP_GAUDI_HAS_RESERVED_DRAM_SIZE)
  endif()
endif()

target_include_directories(nvtop PRIVATE
  ${PROJECT_SOURCE_DIR}/include
  ${PROJECT_BINARY_DIR}/include)

find_package(Sanitizers)

add_sanitizers(nvtop)
if(NVTOP_BUILD_LAYOUT_PREVIEW)
  add_sanitizers(nvtop-layout-preview)
endif()

set_property(TARGET nvtop PROPERTY C_STANDARD 11)

target_compile_definitions(nvtop PRIVATE _GNU_SOURCE)

target_link_libraries(nvtop
  PRIVATE ncurses m ${CMAKE_DL_LIBS})

install(TARGETS nvtop
  RUNTIME DESTINATION bin)

include(compile-flags-helpers)
include(${PROJECT_SOURCE_DIR}/cmake/optimization_flags.cmake)

add_compiler_option_to_target_type(nvtop Debug PRIVATE ${ADDITIONAL_DEBUG_COMPILE_OPTIONS})
add_linker_option_to_all_but_target_type(nvtop dummy PRIVATE ${ADDITIONAL_RELEASE_LINK_OPTIONS})

# nvtop-aggregate merges the snapshots of several sources for nvtop --replay.
# It reuses the reader and the writer of the snapshots, without ncurses or the
# GPU backends.
set(NVTOP_AGGREGATOR_BUILT OFF PARENT_SCOPE)
if(NVTOP_BUILD_AGGREGATOR AND UNIX)
  find_package(Threads)
  if(Threads_FOUND AND "cxx_std_17" IN_LIST CMAKE_CXX_COMPILE_FEATURES)
    set(nvtop_aggregator_core_sources
      aggregator_core.c
      ${nvtop_snapshot_reader_sources}
      json/snapshot_writer.c
      process_filter.c)
    list(TRANSFORM nvtop_aggregator_core_sources PREPEND "${CMAKE_CURRENT_SOURCE_DIR}/")
    set(nvtop_aggregator_core_sources ${nvtop_aggregator_core_sources} PARENT_SCOPE)
    add_executable(nvtop-aggregate nvtop_aggregate.cpp aggregator_source.cpp aggregator_config.cpp ini.c
      ${nvtop_aggregator_core_sources})
    # Its configuration file holds commands: no inline comment cuts one at
    # " ;", no indented line is taken for another source, a section is
    # checked even without keys, and a line of more than 4096 bytes is an
    # error rather than cut short
    target_compile_definitions(nvtop-aggregate PRIVATE INI_ALLOW_INLINE_COMMENTS=0 INI_ALLOW_MULTILINE=0
      INI_STOP_ON_FIRST_ERROR=1 INI_CALL_HANDLER_ON_NEW_SECTION=1 INI_MAX_LINE=4097)
    target_include_directories(nvtop-aggregate PRIVATE ${PROJECT_SOURCE_DIR}/include ${PROJECT_BINARY_DIR}/include)
    target_compile_definitions(nvtop-aggregate PRIVATE _GNU_SOURCE)
    if(HAS_REALLOCARRAY)
      target_compile_definitions(nvtop-aggregate PRIVATE HAS_REALLOCARRAY)
    endif()
    set_property(TARGET nvtop-aggregate PROPERTY C_STANDARD 11)
    target_compile_features(nvtop-aggregate PRIVATE cxx_std_17)
    target_link_libraries(nvtop-aggregate PRIVATE Threads::Threads m)
    add_sanitizers(nvtop-aggregate)
    foreach(option ${ADDITIONAL_DEBUG_COMPILE_OPTIONS})
      target_compile_options(nvtop-aggregate PRIVATE $<$<AND:$<CONFIG:Debug>,$<COMPILE_LANGUAGE:C>>:${option}>)
    endforeach()
    target_compile_options(nvtop-aggregate PRIVATE
      $<$<AND:$<CONFIG:Debug>,$<COMPILE_LANGUAGE:CXX>>:-Wall -Wextra -Wshadow -Wformat-security>)
    install(TARGETS nvtop-aggregate RUNTIME DESTINATION bin)
    set(NVTOP_AGGREGATOR_BUILT ON PARENT_SCOPE)
    message(STATUS "Building nvtop-aggregate")
  else()
    message(STATUS "Not building nvtop-aggregate: it needs C++17 and threads")
  endif()
endif()
