# SPDX-License-Identifier: GPL-3.0-or-later
include(GNUInstallDirs)
add_library(nvtop_qmonitor_objects OBJECT qmonitor.cpp)
target_compile_features(nvtop_qmonitor_objects PRIVATE cxx_std_11)
target_include_directories(nvtop_qmonitor_objects PRIVATE ${PROJECT_SOURCE_DIR}/include)
target_link_libraries(nvtop_qmonitor_objects PRIVATE QMonitor::SDK)
target_compile_definitions(nvtop_qmonitor_objects PRIVATE NVTOP_QMONITOR_BUILDING_MODULE)
set_target_properties(nvtop_qmonitor_objects PROPERTIES
  POSITION_INDEPENDENT_CODE ON CXX_VISIBILITY_PRESET hidden VISIBILITY_INLINES_HIDDEN ON)

add_library(nvtop_qmonitor MODULE $<TARGET_OBJECTS:nvtop_qmonitor_objects>)
target_link_libraries(nvtop_qmonitor PRIVATE QMonitor::SDK)
get_filename_component(_qmonitor_sdk_directory "${QMonitor_LIBRARY}" DIRECTORY)
set_property(TARGET nvtop_qmonitor PROPERTY INSTALL_RPATH "${_qmonitor_sdk_directory}")
# Keep all C++ implementation symbols private, including template RTTI.
set(_qmonitor_exports "${CMAKE_CURRENT_SOURCE_DIR}/qmonitor.exports")
target_link_options(nvtop_qmonitor PRIVATE "LINKER:--version-script=${_qmonitor_exports}")
set_property(TARGET nvtop_qmonitor APPEND PROPERTY LINK_DEPENDS "${_qmonitor_exports}")
install(TARGETS nvtop_qmonitor LIBRARY DESTINATION ${CMAKE_INSTALL_LIBDIR}/nvtop)

# Build-tree dlopen uses the executable's build runpath; installed builds
# use the NVTOP_QMONITOR_DIR fallback. Keep the SDK's runpath and dependencies
# in the module.
add_dependencies(nvtop nvtop_qmonitor)
set_property(TARGET nvtop APPEND PROPERTY BUILD_RPATH "$<TARGET_FILE_DIR:nvtop_qmonitor>")
