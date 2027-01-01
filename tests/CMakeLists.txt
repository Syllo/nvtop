find_package(GTest)

# Profiling setup and restoration tests, sharing one fixture source across Mali drivers.
function(add_mali_profiling_tests driver driver_upper test_prefix)
  find_package(Libdrm REQUIRED)
  set(target ${driver}Tests)
  add_executable(${target}
    maliProfilingTests.c
    ${PROJECT_SOURCE_DIR}/src/extract_gpuinfo_mali_common.c
    ${PROJECT_SOURCE_DIR}/src/extract_gpuinfo_${driver}_utils.c
    ${PROJECT_SOURCE_DIR}/src/extract_gpuinfo.c
    ${PROJECT_SOURCE_DIR}/src/extract_processinfo_fdinfo.c
    ${PROJECT_SOURCE_DIR}/src/get_process_info_linux.c
    ${PROJECT_SOURCE_DIR}/src/time.c
  )
  target_include_directories(${target} PRIVATE ${PROJECT_SOURCE_DIR}/include ${Libdrm_INCLUDE_DIRS})
  target_compile_definitions(${target} PRIVATE _GNU_SOURCE TEST_${driver_upper})
  if(HAS_REALLOCARRAY)
    target_compile_definitions(${target} PRIVATE HAS_REALLOCARRAY)
  endif()
  set_property(TARGET ${target} PROPERTY C_STANDARD 11)
  target_link_libraries(${target} PRIVATE m ${CMAKE_DL_LIBS})
  add_sanitizers(${target})
  foreach(test_case states read_only read_only_enabled missing malformed read_failure enable_failure
                   restore_failure reopen_failure interrupted multiple rejected fdinfo_types)
    add_test(NAME ${test_prefix}.${test_case} COMMAND ${target} ${test_case})
  endforeach()
endfunction()

if(BUILD_TESTING AND PANFROST_SUPPORT AND CMAKE_SYSTEM_NAME STREQUAL "Linux")
  add_mali_profiling_tests(panfrost PANFROST Panfrost)
endif()
if(BUILD_TESTING AND PANTHOR_SUPPORT AND CMAKE_SYSTEM_NAME STREQUAL "Linux")
  add_mali_profiling_tests(panthor PANTHOR Panthor)
endif()

if (BUILD_TESTING AND INTEL_SUPPORT AND CMAKE_SYSTEM_NAME STREQUAL "Linux")
  find_package(Libdrm REQUIRED)
  add_executable(intelTests
    intelTests.c
    ${PROJECT_SOURCE_DIR}/src/extract_gpuinfo_intel_i915.c
    ${PROJECT_SOURCE_DIR}/src/extract_gpuinfo_intel_xe.c
    ${PROJECT_SOURCE_DIR}/src/device_runtime_pm.c
    ${PROJECT_SOURCE_DIR}/src/device_discovery_linux.c
    ${PROJECT_SOURCE_DIR}/src/extract_gpuinfo.c
    ${PROJECT_SOURCE_DIR}/src/extract_processinfo_fdinfo.c
    ${PROJECT_SOURCE_DIR}/src/get_process_info_linux.c
    ${PROJECT_SOURCE_DIR}/src/time.c
  )
  target_include_directories(intelTests PRIVATE ${PROJECT_SOURCE_DIR}/include ${Libdrm_INCLUDE_DIRS})
  target_compile_definitions(intelTests PRIVATE _GNU_SOURCE ${NVTOP_DEVICE_DISCOVERY_DEFINITION}
    clock_gettime=intel_test_clock_gettime fopen=intel_test_fopen ioctl=intel_test_ioctl
    nvtop_readlink=intel_test_readlink)
  if (HAS_REALLOCARRAY)
    target_compile_definitions(intelTests PRIVATE HAS_REALLOCARRAY)
  endif()
  set_property(TARGET intelTests PROPERTY C_STANDARD 11)
  target_link_libraries(intelTests PRIVATE m ${NVTOP_DEVICE_DISCOVERY_LIBRARY})
  add_sanitizers(intelTests)
  foreach (test_case suspending suspended unavailable_status shared_sleep shared_cooldown shared_memory_unavailable
                    resume_sampling cooldown_sampling unavailable_autosuspend decreasing_counters
                    baseline_required busy_clients grace_process_values grace_process_values_resuming
                    energy_long_pause energy_zero energy_channel_change display_active busy_hold
                    sriov_discovery sriov_vf_memory sriov_vf_memory_from_processes sriov_function_load sriov_vf_processes
                    fdinfo_types hwmon_fan_channels hwmon_fan_speed xe_mem_max_freq hwmon_power_cap_max
                    xe_multitile_memory xe_multitile_fdinfo)
    add_test(NAME Intel.${test_case} COMMAND intelTests ${test_case})
  endforeach()

  add_executable(intelDisplayTests intelDisplayTests.c ${PROJECT_SOURCE_DIR}/src/extract_gpuinfo.c)
  target_include_directories(intelDisplayTests PRIVATE ${PROJECT_SOURCE_DIR}/include ${PROJECT_BINARY_DIR}/include)
  target_compile_definitions(intelDisplayTests PRIVATE _GNU_SOURCE)
  if (HAS_REALLOCARRAY)
    target_compile_definitions(intelDisplayTests PRIVATE HAS_REALLOCARRAY)
  endif()
  set_property(TARGET intelDisplayTests PROPERTY C_STANDARD 11)
  target_compile_options(intelDisplayTests PRIVATE -ffunction-sections -fdata-sections)
  target_link_options(intelDisplayTests PRIVATE -Wl,--gc-sections)
  target_link_libraries(intelDisplayTests PRIVATE ncurses m)
  add_sanitizers(intelDisplayTests)
  add_test(NAME Intel.display COMMAND intelDisplayTests)
  set_tests_properties(Intel.display PROPERTIES SKIP_RETURN_CODE 77)

  add_executable(sriovInterfaceTests sriovInterfaceTests.c ${PROJECT_SOURCE_DIR}/src/extract_gpuinfo.c
    ${PROJECT_SOURCE_DIR}/src/meter.c ${PROJECT_SOURCE_DIR}/src/get_process_info_linux.c ${PROJECT_SOURCE_DIR}/src/time.c
    ${PROJECT_SOURCE_DIR}/src/interface_options.c)
  target_include_directories(sriovInterfaceTests PRIVATE ${PROJECT_SOURCE_DIR}/include ${PROJECT_BINARY_DIR}/include)
  target_compile_definitions(sriovInterfaceTests PRIVATE _GNU_SOURCE)
  if (HAS_REALLOCARRAY)
    target_compile_definitions(sriovInterfaceTests PRIVATE HAS_REALLOCARRAY)
  endif()
  set_property(TARGET sriovInterfaceTests PROPERTY C_STANDARD 11)
  target_compile_options(sriovInterfaceTests PRIVATE -ffunction-sections -fdata-sections)
  target_link_options(sriovInterfaceTests PRIVATE -Wl,--gc-sections)
  target_link_libraries(sriovInterfaceTests PRIVATE ncurses m)
  add_sanitizers(sriovInterfaceTests)
  foreach (test_case tree_order flat_order filter_keeps_vfs tree_glyphs selection_over_vfs draw_rows draw_types
                    device_row_like_header line_columns header_rows header_room sriov_memory_width draw_header_cells
                    process_memory_of_vf pf_memory_counts_vf_quotas)
    add_test(NAME SriovInterface.${test_case} COMMAND sriovInterfaceTests ${test_case})
  endforeach()
endif()

if(BUILD_TESTING AND V3D_SUPPORT AND CMAKE_SYSTEM_NAME STREQUAL "Linux")
  add_executable(v3dTests v3dTests.c
    ${PROJECT_SOURCE_DIR}/src/extract_gpuinfo_v3d_utils.c
    ${PROJECT_SOURCE_DIR}/src/device_discovery_linux.c
    ${PROJECT_SOURCE_DIR}/src/extract_gpuinfo.c
    ${PROJECT_SOURCE_DIR}/src/extract_processinfo_fdinfo.c
    ${PROJECT_SOURCE_DIR}/src/get_process_info_linux.c
    ${PROJECT_SOURCE_DIR}/src/pcie_utilization.c
    ${PROJECT_SOURCE_DIR}/src/time.c)
  target_include_directories(v3dTests PRIVATE ${PROJECT_SOURCE_DIR}/include)
  target_compile_definitions(v3dTests PRIVATE _GNU_SOURCE ${NVTOP_DEVICE_DISCOVERY_DEFINITION})
  if(HAS_REALLOCARRAY)
    target_compile_definitions(v3dTests PRIVATE HAS_REALLOCARRAY)
  endif()
  set_property(TARGET v3dTests PROPERTY C_STANDARD 11)
  target_link_libraries(v3dTests PRIVATE m ${CMAKE_DL_LIBS} ${NVTOP_DEVICE_DISCOVERY_LIBRARY})
  add_sanitizers(v3dTests)
  add_test(NAME V3d.fdinfo_types COMMAND v3dTests)
endif()

if(BUILD_TESTING AND NVTOP_BUILD_LAYOUT_PREVIEW AND UNIX)
  find_package(Python3 COMPONENTS Interpreter QUIET)
  if(Python3_Interpreter_FOUND)
    set(layout_preview_test_args $<TARGET_FILE:nvtop-layout-preview>)
    if(CMAKE_SYSTEM_NAME STREQUAL "Linux")
      # Exercise the real interface with the preview's hardware-free sources.
      get_target_property(interface_runtime_sources nvtop-layout-preview SOURCES)
      list(REMOVE_ITEM interface_runtime_sources layout_preview.c)
      list(TRANSFORM interface_runtime_sources PREPEND "${PROJECT_SOURCE_DIR}/src/")
      add_executable(interfaceRuntimeTests interfaceRuntimeTests.c ${interface_runtime_sources})
      target_include_directories(interfaceRuntimeTests PRIVATE
        ${PROJECT_SOURCE_DIR}/include ${PROJECT_BINARY_DIR}/include)
      target_compile_definitions(interfaceRuntimeTests PRIVATE _GNU_SOURCE)
      if(HAS_REALLOCARRAY)
        target_compile_definitions(interfaceRuntimeTests PRIVATE HAS_REALLOCARRAY)
      endif()
      set_property(TARGET interfaceRuntimeTests PROPERTY C_STANDARD 11)
      target_link_libraries(interfaceRuntimeTests PRIVATE ncurses m ${CMAKE_DL_LIBS})
      target_link_options(interfaceRuntimeTests PRIVATE "-Wl,--wrap=newwin")
      add_sanitizers(interfaceRuntimeTests)
      list(APPEND layout_preview_test_args --interface-tests $<TARGET_FILE:interfaceRuntimeTests>)

      # Run nvtop's actual CLI and snapshot loop against deterministic devices.
      add_executable(processFilterCliTests processFilterCliFixture.c
        ${PROJECT_SOURCE_DIR}/src/nvtop.c ${PROJECT_SOURCE_DIR}/src/nvtop_monitor.c
        ${PROJECT_SOURCE_DIR}/src/nvtop_replay.c
        ${PROJECT_SOURCE_DIR}/src/json/snapshot_reader.c ${PROJECT_SOURCE_DIR}/src/json/cJSON.c
        ${interface_runtime_sources})
      target_include_directories(processFilterCliTests PRIVATE
        ${PROJECT_SOURCE_DIR}/include ${PROJECT_BINARY_DIR}/include)
      target_compile_definitions(processFilterCliTests PRIVATE _GNU_SOURCE)
      if(HAS_REALLOCARRAY)
        target_compile_definitions(processFilterCliTests PRIVATE HAS_REALLOCARRAY)
      endif()
      set_property(TARGET processFilterCliTests PROPERTY C_STANDARD 11)
      target_link_libraries(processFilterCliTests PRIVATE ncurses m ${CMAKE_DL_LIBS})
      target_link_options(processFilterCliTests PRIVATE "-Wl,--wrap=read")
      add_sanitizers(processFilterCliTests)
      add_test(NAME ProcessFilterCLI COMMAND ${Python3_EXECUTABLE}
        ${CMAKE_CURRENT_SOURCE_DIR}/processFilterCliTests.py $<TARGET_FILE:processFilterCliTests>)
      set_tests_properties(ProcessFilterCLI PROPERTIES TIMEOUT 90)
    endif()
    add_test(NAME LayoutPreview
      COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_SOURCE_DIR}/layoutPreviewTests.py
              ${layout_preview_test_args})
  endif()
endif()

# Exercise the real snapshot entry point with a fake backend and clock, without
# accelerator hardware, an SDK service, or wall-clock startup delays.
if(BUILD_TESTING AND CMAKE_SYSTEM_NAME STREQUAL "Linux")
  add_executable(snapshotTests snapshotTests.c
    ${PROJECT_SOURCE_DIR}/src/json/snapshot_reader.c
    ${PROJECT_SOURCE_DIR}/src/json/cJSON.c
    ${PROJECT_SOURCE_DIR}/src/interface.c
    ${PROJECT_SOURCE_DIR}/src/process_filter.c
    ${PROJECT_SOURCE_DIR}/src/hostname.c
    ${PROJECT_SOURCE_DIR}/src/json/snapshot_writer.c
    ${PROJECT_SOURCE_DIR}/src/interface_layout_selection.c
    ${PROJECT_SOURCE_DIR}/src/interface_options.c
    ${PROJECT_SOURCE_DIR}/src/interface_setup_win.c
    ${PROJECT_SOURCE_DIR}/src/interface_ring_buffer.c
    ${PROJECT_SOURCE_DIR}/src/extract_gpuinfo.c
    ${PROJECT_SOURCE_DIR}/src/extract_processinfo_fdinfo.c
    ${PROJECT_SOURCE_DIR}/src/get_process_info_linux.c
    ${PROJECT_SOURCE_DIR}/src/pcie_utilization.c
    ${PROJECT_SOURCE_DIR}/src/time.c
    ${PROJECT_SOURCE_DIR}/src/plot.c
    ${PROJECT_SOURCE_DIR}/src/meter.c
    ${PROJECT_SOURCE_DIR}/src/ini.c)
  target_include_directories(snapshotTests PRIVATE ${PROJECT_SOURCE_DIR}/include ${PROJECT_BINARY_DIR}/include)
  target_compile_definitions(snapshotTests PRIVATE _GNU_SOURCE)
  if(HAS_REALLOCARRAY)
    target_compile_definitions(snapshotTests PRIVATE HAS_REALLOCARRAY)
  endif()
  set_property(TARGET snapshotTests PROPERTY C_STANDARD 11)
  target_link_libraries(snapshotTests PRIVATE ncurses m ${CMAKE_DL_LIBS})
  add_sanitizers(snapshotTests)
  foreach(test_case ready dual idle missing partial video shared sriov loop logging logging_loop none clock hidden_host)
    add_test(NAME Snapshot.${test_case} COMMAND snapshotTests ${test_case})
  endforeach()

  # Reading the snapshots back: framing a stream of them, and parsing what
  # print_snapshot writes
  add_executable(snapshotReaderTests snapshotReaderTests.c
    ${PROJECT_SOURCE_DIR}/src/json/snapshot_reader.c
    ${PROJECT_SOURCE_DIR}/src/json/cJSON.c
    ${PROJECT_SOURCE_DIR}/src/interface.c
    ${PROJECT_SOURCE_DIR}/src/process_filter.c
    ${PROJECT_SOURCE_DIR}/src/hostname.c
    ${PROJECT_SOURCE_DIR}/src/json/snapshot_writer.c
    ${PROJECT_SOURCE_DIR}/src/interface_layout_selection.c
    ${PROJECT_SOURCE_DIR}/src/interface_options.c
    ${PROJECT_SOURCE_DIR}/src/interface_setup_win.c
    ${PROJECT_SOURCE_DIR}/src/interface_ring_buffer.c
    ${PROJECT_SOURCE_DIR}/src/extract_gpuinfo.c
    ${PROJECT_SOURCE_DIR}/src/extract_processinfo_fdinfo.c
    ${PROJECT_SOURCE_DIR}/src/get_process_info_linux.c
    ${PROJECT_SOURCE_DIR}/src/pcie_utilization.c
    ${PROJECT_SOURCE_DIR}/src/time.c
    ${PROJECT_SOURCE_DIR}/src/plot.c
    ${PROJECT_SOURCE_DIR}/src/meter.c
    ${PROJECT_SOURCE_DIR}/src/ini.c)
  target_include_directories(snapshotReaderTests PRIVATE ${PROJECT_SOURCE_DIR}/include ${PROJECT_BINARY_DIR}/include
                                                   ${PROJECT_SOURCE_DIR}/src/json)
  target_compile_definitions(snapshotReaderTests PRIVATE _GNU_SOURCE)
  if(HAS_REALLOCARRAY)
    target_compile_definitions(snapshotReaderTests PRIVATE HAS_REALLOCARRAY)
  endif()
  set_property(TARGET snapshotReaderTests PROPERTY C_STANDARD 11)
  target_link_libraries(snapshotReaderTests PRIVATE ncurses m ${CMAKE_DL_LIBS})
  add_sanitizers(snapshotReaderTests)
  foreach(test_case framer_pieces framer_updates framer_too_large parse_limits parse_invalid parse_format parse_time
                    parse_unexpected parse_nulls parse_default_charts parse_units parse_no_processes parse_control_characters parse_cpu_time
                    write_cpu_time roundtrip roundtrip_no_host roundtrip_types)
    add_test(NAME SnapshotReader.${test_case} COMMAND snapshotReaderTests ${test_case})
  endforeach()

  # The replay mode without a terminal: matching the devices of the updates,
  # and taking the updates from a pipe or a file
  add_executable(replayTests replayTests.c
    ${PROJECT_SOURCE_DIR}/src/json/snapshot_reader.c
    ${PROJECT_SOURCE_DIR}/src/json/cJSON.c
    ${PROJECT_SOURCE_DIR}/src/interface.c
    ${PROJECT_SOURCE_DIR}/src/process_filter.c
    ${PROJECT_SOURCE_DIR}/src/hostname.c
    ${PROJECT_SOURCE_DIR}/src/json/snapshot_writer.c
    ${PROJECT_SOURCE_DIR}/src/interface_layout_selection.c
    ${PROJECT_SOURCE_DIR}/src/interface_options.c
    ${PROJECT_SOURCE_DIR}/src/interface_setup_win.c
    ${PROJECT_SOURCE_DIR}/src/interface_ring_buffer.c
    ${PROJECT_SOURCE_DIR}/src/extract_gpuinfo.c
    ${PROJECT_SOURCE_DIR}/src/extract_processinfo_fdinfo.c
    ${PROJECT_SOURCE_DIR}/src/get_process_info_linux.c
    ${PROJECT_SOURCE_DIR}/src/pcie_utilization.c
    ${PROJECT_SOURCE_DIR}/src/time.c
    ${PROJECT_SOURCE_DIR}/src/plot.c
    ${PROJECT_SOURCE_DIR}/src/meter.c
    ${PROJECT_SOURCE_DIR}/src/ini.c)
  target_include_directories(replayTests PRIVATE ${PROJECT_SOURCE_DIR}/include ${PROJECT_BINARY_DIR}/include)
  target_compile_definitions(replayTests PRIVATE _GNU_SOURCE)
  if(HAS_REALLOCARRAY)
    target_compile_definitions(replayTests PRIVATE HAS_REALLOCARRAY)
  endif()
  set_property(TARGET replayTests PROPERTY C_STANDARD 11)
  target_link_libraries(replayTests PRIVATE ncurses m ${CMAKE_DL_LIBS})
  # Records the label of the shortcut bar that the replay sets
  target_link_options(replayTests PRIVATE "-Wl,--wrap=interface_set_shortcut_bar_label")
  add_sanitizers(replayTests)
  foreach(test_case match_order missing_and_extra match_position wait_first_update busy_pipe file_updates pace pace_gap pace_live
                    local_options join join_without_pci join_other_machine label faster_stream)
    add_test(NAME Replay.${test_case} COMMAND replayTests ${test_case})
  endforeach()
endif()

if (BUILD_TESTING AND CMAKE_SYSTEM_NAME STREQUAL "Linux")
  add_executable(deviceRuntimePmTests deviceRuntimePmTests.c ${PROJECT_SOURCE_DIR}/src/time.c)
  target_include_directories(deviceRuntimePmTests PRIVATE ${PROJECT_SOURCE_DIR}/include)
  target_compile_definitions(deviceRuntimePmTests PRIVATE _GNU_SOURCE)
  set_property(TARGET deviceRuntimePmTests PROPERTY C_STANDARD 11)
  add_sanitizers(deviceRuntimePmTests)
  foreach(test_case default_policy idle_pause busy_hold awake_hold need_sample display_on cannot_suspend
                    sleep_disabled hold_policy suspended_after_quiet_period startup_hold)
    add_test(NAME DeviceRuntimePm.${test_case} COMMAND deviceRuntimePmTests ${test_case})
  endforeach()

  add_executable(fdinfoTests fdinfoTests.c)
  target_include_directories(fdinfoTests PRIVATE ${PROJECT_SOURCE_DIR}/include)
  target_compile_definitions(fdinfoTests PRIVATE _GNU_SOURCE)
  if (HAS_REALLOCARRAY)
    target_compile_definitions(fdinfoTests PRIVATE HAS_REALLOCARRAY)
  endif()
  set_property(TARGET fdinfoTests PROPERTY C_STANDARD 11)
  add_sanitizers(fdinfoTests)
  add_test(NAME Fdinfo.sweep COMMAND fdinfoTests)
endif()

# Plot rendering, checked through an off-screen ncurses window. The braille
# cases need the wide character ncurses API (NVTOP_HAVE_WIDE_CURSES) and a
# UTF-8 locale; without the API, only the other cases are built.
if (BUILD_TESTING)
  add_executable(plotTests plotTests.c ${PROJECT_SOURCE_DIR}/src/plot.c)
  target_include_directories(plotTests PRIVATE ${PROJECT_SOURCE_DIR}/include ${PROJECT_BINARY_DIR}/include)
  # Same feature-test macros as nvtop, which builds plot.c with them.
  target_compile_definitions(plotTests PRIVATE _GNU_SOURCE)
  set_property(TARGET plotTests PROPERTY C_STANDARD 11)
  target_link_libraries(plotTests PRIVATE ncurses m)
  add_sanitizers(plotTests)
  # A single test running every case, so a case cannot be left out; failing
  # cases are named in the output.
  add_test(NAME Plot COMMAND plotTests)
  # The braille capability is checked once per run: on its own.
  add_test(NAME Plot.linux_console COMMAND plotTests linux_console)
  set_tests_properties(Plot Plot.linux_console PROPERTIES SKIP_RETURN_CODE 77)
endif()

# Utilization meter rendering, checked the same way as the plots.
if (BUILD_TESTING)
  add_executable(meterTests meterTests.c ${PROJECT_SOURCE_DIR}/src/meter.c)
  target_include_directories(meterTests PRIVATE ${PROJECT_SOURCE_DIR}/include ${PROJECT_BINARY_DIR}/include)
  target_compile_definitions(meterTests PRIVATE _GNU_SOURCE)
  set_property(TARGET meterTests PROPERTY C_STANDARD 11)
  target_link_libraries(meterTests PRIVATE ncurses m)
  add_sanitizers(meterTests)
  add_test(NAME Meter COMMAND meterTests)
  set_tests_properties(Meter PROPERTIES SKIP_RETURN_CODE 77)
endif()

if (BUILD_TESTING AND ENFLAME_SUPPORT AND CMAKE_SYSTEM_NAME STREQUAL "Linux")
  add_executable(enflameTests
    enflameTests.c
    ${PROJECT_SOURCE_DIR}/src/extract_gpuinfo.c
    ${PROJECT_SOURCE_DIR}/src/extract_processinfo_fdinfo.c
    ${PROJECT_SOURCE_DIR}/src/get_process_info_linux.c
    ${PROJECT_SOURCE_DIR}/src/time.c
  )
  target_include_directories(enflameTests PRIVATE ${PROJECT_SOURCE_DIR}/include)
  target_compile_definitions(enflameTests PRIVATE _GNU_SOURCE)
  if (HAS_REALLOCARRAY)
    target_compile_definitions(enflameTests PRIVATE HAS_REALLOCARRAY)
  endif()
  set_property(TARGET enflameTests PROPERTY C_STANDARD 11)
  target_link_libraries(enflameTests PRIVATE m ${CMAKE_DL_LIBS})
  add_sanitizers(enflameTests)
  add_test(NAME Enflame.query_status COMMAND enflameTests)
endif()

# The NVIDIA backend tests use injected NVML entry points and need neither
# GTest nor an NVIDIA driver/SDK, so they can also run on CPU-only CI hosts.
if (BUILD_TESTING AND NVIDIA_SUPPORT AND CMAKE_SYSTEM_NAME STREQUAL "Linux")
  add_executable(nvidiaTests
    nvidiaTests.c
    ${PROJECT_SOURCE_DIR}/src/extract_gpuinfo.c
    ${PROJECT_SOURCE_DIR}/src/extract_processinfo_fdinfo.c
    ${PROJECT_SOURCE_DIR}/src/get_process_info_linux.c
    ${PROJECT_SOURCE_DIR}/src/time.c
  )
  target_include_directories(nvidiaTests PRIVATE ${PROJECT_SOURCE_DIR}/include)
  # The NVIDIA backend leaves the GPU of nvgpu to the Tegra backend; the test
  # also covers a build without it.
  target_compile_definitions(nvidiaTests PRIVATE _GNU_SOURCE TEGRA_SUPPORT)
  if (HAS_REALLOCARRAY)
    target_compile_definitions(nvidiaTests PRIVATE HAS_REALLOCARRAY)
  endif()
  set_property(TARGET nvidiaTests PROPERTY C_STANDARD 11)
  target_link_libraries(nvidiaTests PRIVATE m ${CMAKE_DL_LIBS})
  add_sanitizers(nvidiaTests)
  foreach (test_case uma_version legacy_fallback mixed_processes process_query empty_process_memory
                    shared_memory_accounting shared_memory_cap shared_memory_buffers
                    system_memory_counters
                    c2c_link c2c_link_count c2c_field_types unavailable_memory
                    memory_probes pcie_preserved uma_idle frozen_process_memory
                    utilization_probe_not_found utilization_buffered_not_found utilization_samples
                    multi_fan_max multi_fan_legacy_fallback fan_count_zero
                    hotspot_temp hotspot_temp_unavailable mem_temp_field_types
                    nvgpu_duplicate)
    add_test(NAME Nvidia.${test_case} COMMAND nvidiaTests ${test_case})
  endforeach()
endif()
if (BUILD_TESTING AND GTest_FOUND)

  option(THOROUGH_TESTING "Enable extensive testing (takes hours, e.g., use once per release)" OFF)

  # Create a library for testing
  add_library(testLib
    ${PROJECT_SOURCE_DIR}/src/interface_layout_selection.c
    ${PROJECT_SOURCE_DIR}/src/interface_options.c
    ${PROJECT_SOURCE_DIR}/src/pcie_utilization.c
    ${PROJECT_SOURCE_DIR}/src/ini.c
    ${PROJECT_SOURCE_DIR}/src/time.c
  )
  if (UNIX AND NOT APPLE)
    target_sources(testLib PRIVATE ${PROJECT_SOURCE_DIR}/src/extract_processinfo_fdinfo.c)
  elseif (APPLE)
    target_sources(testLib PRIVATE ${PROJECT_SOURCE_DIR}/src/extract_processinfo_mac.c)
  endif()
  target_include_directories(testLib PUBLIC
    ${PROJECT_SOURCE_DIR}/include
    ${PROJECT_BINARY_DIR}/include)

  # Tests
  add_executable(
    interfaceTests
    interfaceTests.cpp
  )
  target_link_libraries(interfaceTests PRIVATE testLib GTest::gtest_main)
  gtest_discover_tests(interfaceTests)

  # The command lines of processes, read from /proc. The tests run their own
  # binary as one of these processes, so they have their own main.
  if (CMAKE_SYSTEM_NAME STREQUAL "Linux")
    add_executable(
      processInfoTests
      processInfoTests.cpp
      ${PROJECT_SOURCE_DIR}/src/get_process_info_linux.c
      ${PROJECT_SOURCE_DIR}/src/time.c
    )
    target_include_directories(processInfoTests PRIVATE ${PROJECT_SOURCE_DIR}/include)
    target_compile_definitions(processInfoTests PRIVATE _GNU_SOURCE)
    target_link_libraries(processInfoTests PRIVATE GTest::gtest)
    add_sanitizers(processInfoTests)
    gtest_discover_tests(processInfoTests)
  endif()

  if(APPLE)
    add_executable(
      appleTests
      appleTests.mm
      ${PROJECT_SOURCE_DIR}/src/extract_gpuinfo_apple_utils.m
      ${PROJECT_SOURCE_DIR}/src/get_process_info_mac_utils.c
    )
    target_include_directories(appleTests PRIVATE
      ${PROJECT_SOURCE_DIR}/include
      ${PROJECT_SOURCE_DIR}/src
      ${PROJECT_BINARY_DIR}/include)
    target_link_libraries(appleTests PRIVATE GTest::gtest_main
      "-framework Foundation")
    if (HAS_REALLOCARRAY)
      target_compile_definitions(appleTests PRIVATE HAS_REALLOCARRAY)
    endif()
    add_sanitizers(appleTests)
    gtest_discover_tests(appleTests)
  endif()

  if (THOROUGH_TESTING)
    target_compile_definitions(interfaceTests PRIVATE THOROUGH_TESTING)
  endif()


endif()

if(BUILD_TESTING AND PPU_SUPPORT)
  add_executable(ppuTests ppuTests.c)
  target_include_directories(ppuTests PRIVATE ${PROJECT_SOURCE_DIR}/include)
  if (HAS_REALLOCARRAY)
    target_compile_definitions(ppuTests PRIVATE HAS_REALLOCARRAY)
  endif()
  set_property(TARGET ppuTests PROPERTY C_STANDARD 11)
  target_link_libraries(ppuTests PRIVATE ${CMAKE_DL_LIBS})
  add_sanitizers(ppuTests)
  add_test(NAME ppuTests COMMAND ppuTests)
endif()

if(BUILD_TESTING AND GAUDI_SUPPORT)
  add_executable(gaudiTests gaudiTests.c)
  target_include_directories(gaudiTests PRIVATE ${PROJECT_SOURCE_DIR}/include)
  if (HAS_REALLOCARRAY)
    target_compile_definitions(gaudiTests PRIVATE HAS_REALLOCARRAY)
  endif()
  set_property(TARGET gaudiTests PROPERTY C_STANDARD 11)
  target_compile_definitions(gaudiTests PRIVATE _GNU_SOURCE)
  if(NVTOP_GAUDI_HAS_RESERVED_DRAM_SIZE)
    target_compile_definitions(gaudiTests PRIVATE NVTOP_GAUDI_HAS_RESERVED_DRAM_SIZE)
  endif()
  find_package(Threads REQUIRED)
  target_link_libraries(gaudiTests PRIVATE Threads::Threads ${CMAKE_DL_LIBS})
  add_sanitizers(gaudiTests)
  add_test(NAME gaudiTests COMMAND gaudiTests)
endif()

# The Qualcomm Cloud AI tests exercise firmware replies, hwmon files, and PCI discovery.
if(BUILD_TESTING AND QUALCOMM_CLOUD_AI_SUPPORT AND CMAKE_SYSTEM_NAME STREQUAL "Linux")
  add_executable(qaicTests
    qaicTests.c
    ${PROJECT_SOURCE_DIR}/src/device_discovery_linux.c
    ${PROJECT_SOURCE_DIR}/src/extract_gpuinfo.c
    ${PROJECT_SOURCE_DIR}/src/extract_processinfo_fdinfo.c
    ${PROJECT_SOURCE_DIR}/src/get_process_info_linux.c
    ${PROJECT_SOURCE_DIR}/src/time.c)
  target_include_directories(qaicTests PRIVATE ${PROJECT_SOURCE_DIR}/include)
  target_compile_definitions(qaicTests PRIVATE _GNU_SOURCE ${NVTOP_DEVICE_DISCOVERY_DEFINITION})
  if(HAS_REALLOCARRAY)
    target_compile_definitions(qaicTests PRIVATE HAS_REALLOCARRAY)
  endif()
  set_property(TARGET qaicTests PROPERTY C_STANDARD 11)
  target_link_libraries(qaicTests PRIVATE m ${CMAKE_DL_LIBS} ${NVTOP_DEVICE_DISCOVERY_LIBRARY})
  add_sanitizers(qaicTests)
  add_test(NAME Qaic.monitoring COMMAND qaicTests)
endif()

# Module loading is tested with C fixtures and needs no SDK or hardware.
if(BUILD_TESTING AND QUALCOMM_CLOUD_AI_SUPPORT AND QUALCOMM_CLOUD_AI_QMONITOR_SUPPORT
   AND CMAKE_SYSTEM_NAME STREQUAL "Linux")
  # Local archives exercise header downloads and offline fallback without an SDK.
  foreach(test_case release download cached unavailable corrupt disabled wrong_version)
    set(_qmonitor_protobuf_test_dir "${CMAKE_CURRENT_BINARY_DIR}/qmonitor-protobuf/${test_case}")
    file(MAKE_DIRECTORY "${_qmonitor_protobuf_test_dir}")
    add_test(NAME QMonitorProtobuf.${test_case} COMMAND "${CMAKE_COMMAND}"
      "-DSOURCE_DIR=${PROJECT_SOURCE_DIR}" "-DCASE=${test_case}"
      -P "${CMAKE_CURRENT_SOURCE_DIR}/qmonitorProtobufTests.cmake")
    set_tests_properties(QMonitorProtobuf.${test_case} PROPERTIES
      WORKING_DIRECTORY "${_qmonitor_protobuf_test_dir}")
  endforeach()
  foreach(test_case version changed unsupported bad_message cross example example_variable
      example_bad_message example_cross no_version ambiguous_example other_sdk
      include_dir include_dir_mismatch system_headers)
    add_test(NAME QMonitorProtobuf.${test_case} COMMAND "${CMAKE_COMMAND}"
      -S "${CMAKE_CURRENT_SOURCE_DIR}/qmonitorProtobufVersion"
      -B "${CMAKE_CURRENT_BINARY_DIR}/qmonitor-protobuf/${test_case}"
      "-DNVTOP_SOURCE_DIR=${PROJECT_SOURCE_DIR}" "-DCASE=${test_case}")
  endforeach()
  foreach(fixture valid missing_export bad_abi dependency)
    add_library(qmonitor_stub_${fixture} MODULE qmonitorModuleStub.c)
    target_include_directories(qmonitor_stub_${fixture} PRIVATE ${PROJECT_SOURCE_DIR}/include)
    set_target_properties(qmonitor_stub_${fixture} PROPERTIES C_STANDARD 11
      OUTPUT_NAME nvtop_qmonitor
      LIBRARY_OUTPUT_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}/qmonitor-fixtures/${fixture}")
  endforeach()
  target_compile_definitions(qmonitor_stub_missing_export PRIVATE QMONITOR_STUB_MISSING_READ)
  target_compile_definitions(qmonitor_stub_bad_abi PRIVATE QMONITOR_STUB_BAD_ABI)
  target_compile_definitions(qmonitor_stub_dependency PRIVATE QMONITOR_STUB_DEPENDENCY)
  add_library(qmonitor_stub_helper SHARED qmonitorModuleDependency.c)
  set_target_properties(qmonitor_stub_helper PROPERTIES
    LIBRARY_OUTPUT_DIRECTORY "${CMAKE_CURRENT_BINARY_DIR}/qmonitor-fixtures/dependency")
  target_link_libraries(qmonitor_stub_dependency PRIVATE qmonitor_stub_helper)
  set_target_properties(qmonitor_stub_dependency PROPERTIES BUILD_RPATH_USE_ORIGIN ON)
  set(_qmonitor_orphan "${CMAKE_CURRENT_BINARY_DIR}/qmonitor-fixtures/orphan/libnvtop_qmonitor.so")
  # Copy only the module: its required helper library must be unavailable.
  add_custom_command(TARGET qmonitor_stub_dependency POST_BUILD
    COMMAND ${CMAKE_COMMAND} -E make_directory "${CMAKE_CURRENT_BINARY_DIR}/qmonitor-fixtures/orphan"
    COMMAND ${CMAKE_COMMAND} -E copy "$<TARGET_FILE:qmonitor_stub_dependency>" "${_qmonitor_orphan}")

  add_executable(qmonitorLoaderTests qmonitorLoaderTests.c ${PROJECT_SOURCE_DIR}/src/qmonitor/qmonitor_loader.c)
  target_include_directories(qmonitorLoaderTests PRIVATE ${PROJECT_SOURCE_DIR}/include ${PROJECT_SOURCE_DIR}/src/qmonitor)
  target_compile_definitions(qmonitorLoaderTests PRIVATE _GNU_SOURCE
    NVTOP_QMONITOR_DIR="$<TARGET_FILE_DIR:qmonitor_stub_valid>"
    QMONITOR_STUB_PATH="$<TARGET_FILE:qmonitor_stub_valid>"
    QMONITOR_MISSING_EXPORT_PATH="$<TARGET_FILE:qmonitor_stub_missing_export>"
    QMONITOR_BAD_ABI_PATH="$<TARGET_FILE:qmonitor_stub_bad_abi>"
    QMONITOR_ORPHAN_PATH="${_qmonitor_orphan}")
  set_property(TARGET qmonitorLoaderTests PROPERTY C_STANDARD 11)
  target_link_libraries(qmonitorLoaderTests PRIVATE ${CMAKE_DL_LIBS})
  add_dependencies(qmonitorLoaderTests qmonitor_stub_valid qmonitor_stub_missing_export
    qmonitor_stub_bad_abi qmonitor_stub_dependency)
  add_sanitizers(qmonitorLoaderTests)
  foreach(test_case absent missing_export wrong_abi missing_dependency create_failure reads lifetime reload filename installed_path)
    add_test(NAME QMonitorLoader.${test_case} COMMAND qmonitorLoaderTests ${test_case})
  endforeach()
  set_tests_properties(QMonitorLoader.filename PROPERTIES
    ENVIRONMENT "LD_LIBRARY_PATH=$<TARGET_FILE_DIR:qmonitor_stub_valid>")
endif()

# These tests use the SDK protocol implementation and mock all device calls.
if(BUILD_TESTING AND TARGET nvtop_qmonitor)
  add_executable(qmonitorTests qmonitorTests.cpp $<TARGET_OBJECTS:nvtop_qmonitor_objects>)
  target_compile_features(qmonitorTests PRIVATE cxx_std_11)
  target_include_directories(qmonitorTests PRIVATE ${PROJECT_SOURCE_DIR}/src/qmonitor ${PROJECT_SOURCE_DIR}/include)
  target_link_libraries(qmonitorTests PRIVATE QMonitor::SDK)
  add_sanitizers(qmonitorTests)
  foreach(test_case metrics worker failure reconnect sdk_version callback_buffers initial_read)
    add_test(NAME QMonitor.${test_case} COMMAND qmonitorTests ${test_case})
  endforeach()
endif()

# The Intel NPU tests parse fdinfo fixture files and need no NPU.
if(BUILD_TESTING AND INTEL_NPU_SUPPORT AND CMAKE_SYSTEM_NAME STREQUAL "Linux")
  add_executable(ivpuTests
    ivpuTests.c
    ${PROJECT_SOURCE_DIR}/src/extract_gpuinfo.c
    ${PROJECT_SOURCE_DIR}/src/extract_processinfo_fdinfo.c
    ${PROJECT_SOURCE_DIR}/src/get_process_info_linux.c
    ${PROJECT_SOURCE_DIR}/src/time.c
  )
  target_include_directories(ivpuTests PRIVATE ${PROJECT_SOURCE_DIR}/include)
  target_compile_definitions(ivpuTests PRIVATE _GNU_SOURCE
    IVPU_FIXTURE_DIR="${CMAKE_CURRENT_SOURCE_DIR}/ivpu")
  if (HAS_REALLOCARRAY)
    target_compile_definitions(ivpuTests PRIVATE HAS_REALLOCARRAY)
  endif()
  set_property(TARGET ivpuTests PROPERTY C_STANDARD 11)
  target_link_libraries(ivpuTests PRIVATE m ${CMAKE_DL_LIBS})
  add_sanitizers(ivpuTests)
  foreach (test_case fdinfo_active fdinfo_idle fdinfo_imported fdinfo_unpopulated
                    fdinfo_no_memory fdinfo_other_driver fdinfo_size fdinfo_callback memory_display device_discovery
                    zero_usage_claim)
    add_test(NAME Ivpu.${test_case} COMMAND ivpuTests ${test_case})
  endforeach()
endif()

# The AMD NPU tests parse fdinfo fixture files and need no NPU.
if(BUILD_TESTING AND AMD_NPU_SUPPORT)
  add_executable(amdxdnaTests
    amdxdnaTests.c
    ${PROJECT_SOURCE_DIR}/src/extract_gpuinfo_amdgpu_metrics.c
    ${PROJECT_SOURCE_DIR}/src/device_runtime_pm.c
    ${PROJECT_SOURCE_DIR}/src/extract_gpuinfo.c
    ${PROJECT_SOURCE_DIR}/src/extract_processinfo_fdinfo.c
    ${PROJECT_SOURCE_DIR}/src/get_process_info_linux.c
    ${PROJECT_SOURCE_DIR}/src/time.c
  )
  target_include_directories(amdxdnaTests PRIVATE ${PROJECT_SOURCE_DIR}/include)
  target_compile_definitions(amdxdnaTests PRIVATE _GNU_SOURCE
    AMDXDNA_FIXTURE_DIR="${CMAKE_CURRENT_SOURCE_DIR}/amdxdna")
  if (HAS_REALLOCARRAY)
    target_compile_definitions(amdxdnaTests PRIVATE HAS_REALLOCARRAY)
  endif()
  set_property(TARGET amdxdnaTests PROPERTY C_STANDARD 11)
  target_link_libraries(amdxdnaTests PRIVATE m ${CMAKE_DL_LIBS})
  add_sanitizers(amdxdnaTests)
  foreach (test_case fdinfo_idle fdinfo_active fdinfo_total_fallback fdinfo_other_driver
                    fdinfo_callback fdinfo_engine_key_precedence process_utilization memory_display
                    device_discovery firmware_utilization
                    firmware_utilization_absent firmware_utilization_retry
                    firmware_utilization_retry_limit firmware_respects_gpu_runtime_pm
                    firmware_lookup_skips_rejected)
    add_test(NAME Amdxdna.${test_case} COMMAND amdxdnaTests ${test_case})
  endforeach()
endif()

# The Tegra tests read fixture files and a copy of the sysfs files of a Jetson, and need no Tegra.
if(BUILD_TESTING AND TEGRA_SUPPORT AND CMAKE_SYSTEM_NAME STREQUAL "Linux")
  add_executable(tegraTests
    tegraTests.c
    ${PROJECT_SOURCE_DIR}/src/extract_gpuinfo.c
    ${PROJECT_SOURCE_DIR}/src/extract_processinfo_fdinfo.c
    ${PROJECT_SOURCE_DIR}/src/get_process_info_linux.c
    ${PROJECT_SOURCE_DIR}/src/time.c
  )
  target_include_directories(tegraTests PRIVATE ${PROJECT_SOURCE_DIR}/include)
  target_compile_definitions(tegraTests PRIVATE _GNU_SOURCE
    TEGRA_FIXTURE_DIR="${CMAKE_CURRENT_SOURCE_DIR}/tegra")
  if (HAS_REALLOCARRAY)
    target_compile_definitions(tegraTests PRIVATE HAS_REALLOCARRAY)
  endif()
  set_property(TARGET tegraTests PROPERTY C_STANDARD 11)
  find_package(Threads REQUIRED)
  target_link_libraries(tegraTests PRIVATE m Threads::Threads ${CMAKE_DL_LIBS})
  add_sanitizers(tegraTests)
  foreach (test_case nvmap_clients nvmap_incomplete nvmap_stale_pid nvmap_client_line device_root device_user
                    memory_clock pid_namespace gpu_counters counters_long_refresh counters_thread video_engines sampler_thread sampler_blocked
                    device_unreadable trip_points sensors_renumbered device_other power_rail)
    add_test(NAME Tegra.${test_case} COMMAND tegraTests ${test_case})
  endforeach()
endif()

# The nouveau tests parse pstate and fixture files and need no nouveau GPU.
if(BUILD_TESTING AND NOUVEAU_SUPPORT AND CMAKE_SYSTEM_NAME STREQUAL "Linux")
  add_executable(nouveauTests
    nouveauTests.c
    ${PROJECT_SOURCE_DIR}/src/device_discovery_linux.c
    ${PROJECT_SOURCE_DIR}/src/device_runtime_pm.c
    ${PROJECT_SOURCE_DIR}/src/extract_gpuinfo.c
    ${PROJECT_SOURCE_DIR}/src/extract_processinfo_fdinfo.c
    ${PROJECT_SOURCE_DIR}/src/get_process_info_linux.c
    ${PROJECT_SOURCE_DIR}/src/time.c
  )
  target_include_directories(nouveauTests PRIVATE ${PROJECT_SOURCE_DIR}/include)
  target_compile_definitions(nouveauTests PRIVATE _GNU_SOURCE ${NVTOP_DEVICE_DISCOVERY_DEFINITION})
  if (HAS_REALLOCARRAY)
    target_compile_definitions(nouveauTests PRIVATE HAS_REALLOCARRAY)
  endif()
  set_property(TARGET nouveauTests PROPERTY C_STANDARD 11)
  target_link_libraries(nouveauTests PRIVATE m ${NVTOP_DEVICE_DISCOVERY_LIBRARY})
  add_sanitizers(nouveauTests)
  foreach (test_case pstate_clocks pstate_dc_and_flags pstate_extra_clocks pstate_current_only pstate_malformed
                    pstate_zero_clock vram_used_einval
                    model_names sysfs_integer fdinfo_client hwmon_sensors temperature_thresholds
                    runtime_suspended runtime_pm_pause unmonitor_restarts_pause dmem_capacity render_node_from_sysfs
                    pstate_guard
                    integrated_gpu ioctl_wakes pstate_unknown_runtime_pm node_open_only_when_needed integrated_pause
                    runtime_pm_disabled)
    add_test(NAME Nouveau.${test_case} COMMAND nouveauTests ${test_case})
  endforeach()
endif()

# The PCIe link lookup, checked on the PCI devices of the machine running the tests.
if(BUILD_TESTING AND NVTOP_DEVICE_DISCOVERY_LIBRARY)
  add_executable(pcieLinkTests pcieLinkTests.c ${PROJECT_SOURCE_DIR}/src/device_discovery_linux.c)
  target_include_directories(pcieLinkTests PRIVATE ${PROJECT_SOURCE_DIR}/include)
  target_compile_definitions(pcieLinkTests PRIVATE _GNU_SOURCE ${NVTOP_DEVICE_DISCOVERY_DEFINITION})
  set_property(TARGET pcieLinkTests PROPERTY C_STANDARD 11)
  target_link_libraries(pcieLinkTests PRIVATE ${NVTOP_DEVICE_DISCOVERY_LIBRARY})
  add_sanitizers(pcieLinkTests)
  add_test(NAME PcieLink.sysfs COMMAND pcieLinkTests)
  set_tests_properties(PcieLink.sysfs PROPERTIES SKIP_RETURN_CODE 77)
endif()

# The amdgpu tests decode gpu_metrics and fdinfo without an AMD GPU.
if(BUILD_TESTING AND AMDGPU_SUPPORT AND CMAKE_SYSTEM_NAME STREQUAL "Linux")
  find_package(Libdrm REQUIRED)
  add_executable(amdgpuTests
    amdgpuTests.c
    ${PROJECT_SOURCE_DIR}/src/extract_gpuinfo_amdgpu_utils.c
    ${PROJECT_SOURCE_DIR}/src/device_discovery_linux.c
    ${PROJECT_SOURCE_DIR}/src/pcie_utilization.c
    ${PROJECT_SOURCE_DIR}/src/extract_gpuinfo_amdgpu_metrics.c
    ${PROJECT_SOURCE_DIR}/src/device_runtime_pm.c
    ${PROJECT_SOURCE_DIR}/src/extract_gpuinfo.c
    ${PROJECT_SOURCE_DIR}/src/extract_processinfo_fdinfo.c
    ${PROJECT_SOURCE_DIR}/src/get_process_info_linux.c
    ${PROJECT_SOURCE_DIR}/src/time.c
  )
  target_include_directories(amdgpuTests PRIVATE ${PROJECT_SOURCE_DIR}/include ${Libdrm_INCLUDE_DIRS})
  target_compile_definitions(amdgpuTests PRIVATE _GNU_SOURCE ${NVTOP_DEVICE_DISCOVERY_DEFINITION})
  if (HAS_REALLOCARRAY)
    target_compile_definitions(amdgpuTests PRIVATE HAS_REALLOCARRAY)
  endif()
  set_property(TARGET amdgpuTests PROPERTY C_STANDARD 11)
  target_link_libraries(amdgpuTests PRIVATE m ${CMAKE_DL_LIBS} ${NVTOP_DEVICE_DISCOVERY_LIBRARY})
  add_sanitizers(amdgpuTests)
  foreach (test_case metrics_navi31_passthrough metrics_speeds metrics_v1_0_layout metrics_v1_0_x86_32_layout
                    metrics_unreported metrics_other_tables metrics_truncated metrics_v1_5_to_v1_8
                    metrics_v1_9_stream metrics_v1_9_unreported metrics_v1_9_malformed
                    metrics_video_v1_3 metrics_video_v1_5 metrics_video_v1_7_v1_8 metrics_video_v1_9 metrics_video_apu
                    metrics_pcie_bandwidth_fixed metrics_pcie_bandwidth_v1_9
                    metrics_clocks_dgpu metrics_clocks_mi300 metrics_clocks_apu metrics_gfx_power
                    metrics_dram_throughput metrics_npu fdinfo_types kfd_types pcie_bw_option reserved_memory_regions
                    runtime_pm_quiet_period runtime_pm_busy runtime_pm_hardware_busy runtime_pm_held_awake runtime_pm_suspend
                    runtime_pm_always_active runtime_pm_suspend_before_sample runtime_pm_startup_hold)
    add_test(NAME Amdgpu.${test_case} COMMAND amdgpuTests ${test_case})
  endforeach()
endif()

if(BUILD_TESTING AND NVTOP_AGGREGATOR_BUILT)
  add_executable(aggregatorTests aggregatorTests.cpp ${nvtop_aggregator_core_sources})
  target_include_directories(aggregatorTests PRIVATE ${PROJECT_SOURCE_DIR}/include ${PROJECT_BINARY_DIR}/include)
  target_compile_definitions(aggregatorTests PRIVATE _GNU_SOURCE)
  if(HAS_REALLOCARRAY)
    target_compile_definitions(aggregatorTests PRIVATE HAS_REALLOCARRAY)
  endif()
  set_property(TARGET aggregatorTests PROPERTY C_STANDARD 11)
  target_compile_features(aggregatorTests PRIVATE cxx_std_17)
  target_link_libraries(aggregatorTests PRIVATE Threads::Threads m)
  add_sanitizers(aggregatorTests)
  foreach(test_case triple_buffer triple_buffer_threads label clear_readings merge merge_too_long)
    add_test(NAME Aggregator.${test_case} COMMAND aggregatorTests ${test_case})
  endforeach()

  # The program against fake sources: naming, failures, restarts and its end,
  # and nvtop --replay showing what it writes
  find_package(Python3 COMPONENTS Interpreter QUIET)
  if(Python3_Interpreter_FOUND)
    add_test(NAME Aggregator.sources
      COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_SOURCE_DIR}/aggregatorTests.py $<TARGET_FILE:nvtop-aggregate>)
    set_tests_properties(Aggregator.sources PROPERTIES TIMEOUT 120)
    # On its own, so that what it shows is reported whatever the time the
    # others take
    add_test(NAME Aggregator.replay
      COMMAND ${Python3_EXECUTABLE} ${CMAKE_CURRENT_SOURCE_DIR}/aggregatorTests.py $<TARGET_FILE:nvtop-aggregate>
      --nvtop $<TARGET_FILE:nvtop> AggregatorTests.test_replay_shows_the_sources)
    set_tests_properties(Aggregator.replay PROPERTIES TIMEOUT 60)
  endif()
endif()

# The test target only runs the test programs. check builds the ones of this
# directory first, then runs them all, for the configuration being built
# (multi-configuration generators need it).
if (BUILD_TESTING)
  get_property(test_targets DIRECTORY PROPERTY BUILDSYSTEM_TARGETS)
  add_custom_target(check
    COMMAND ${CMAKE_CTEST_COMMAND} --output-on-failure "$<$<BOOL:$<CONFIG>>:-C;$<CONFIG>>"
    COMMAND_EXPAND_LISTS
    WORKING_DIRECTORY ${PROJECT_BINARY_DIR}
    USES_TERMINAL)
  add_dependencies(check ${test_targets})
  # The layout preview tests run the preview, which is built in src/
  if (TARGET nvtop-layout-preview)
    add_dependencies(check nvtop-layout-preview)
  endif()
  # The aggregator tests run the program, which is built in src/
  if (TARGET nvtop-aggregate)
    add_dependencies(check nvtop-aggregate)
  endif()
endif()
