# ==============================================================================
# Copyright (c) 2016-present Allan CORNET (Nelson)
# ==============================================================================
# This file is part of Nelson.
# =============================================================================
# LICENCE_BLOCK_BEGIN
# SPDX-License-Identifier: LGPL-3.0-or-later
# LICENCE_BLOCK_END
# ==============================================================================
set(module_name graph_algorithms)
set(module_library_name nlsGraph_algorithms)
set(module_library_builtin_name ${module_library_name}_builtin)
# ==============================================================================
nelson_module_sources_from_glob(
  GRAPH_ALGORITHMS_SRC
  DIRS
  ${CMAKE_CURRENT_SOURCE_DIR}/src/cpp
)

add_library(${module_library_name} ${GRAPH_ALGORITHMS_SRC})
target_compile_definitions(${module_library_name}
  PRIVATE NLSGRAPH_ALGORITHMS_EXPORTS
)

target_include_directories(${module_library_name}
  PUBLIC
    $<BUILD_INTERFACE:${CMAKE_CURRENT_SOURCE_DIR}/src/include>
    $<INSTALL_INTERFACE:include/${PROJECT_NAME}/${module_name}>
)

nelson_install_library(${module_library_name})
# ==============================================================================
# The graph core above is always built: other modules may use it even when the
# graph_algorithms user module is disabled (NELSON_GRAPH_ALGORITHMS_CORE_ONLY).
# ==============================================================================
if(NELSON_GRAPH_ALGORITHMS_CORE_ONLY)
  return()
endif()

nelson_module_sources_from_glob(
  GRAPH_ALGORITHMS_BUILTIN
  DIRS
  ${CMAKE_CURRENT_SOURCE_DIR}/builtin/cpp
)

add_library(${module_library_builtin_name} ${GRAPH_ALGORITHMS_BUILTIN})
target_compile_definitions(${module_library_builtin_name}
  PRIVATE NLSGRAPH_ALGORITHMS_BUILTIN_EXPORTS
)

target_include_directories(${module_library_builtin_name}
  PUBLIC
    $<BUILD_INTERFACE:${CMAKE_CURRENT_SOURCE_DIR}/builtin/include>
    $<INSTALL_INTERFACE:include/${PROJECT_NAME}/${module_name}>
  PRIVATE
    ${CMAKE_CURRENT_SOURCE_DIR}/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../error_manager/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../interpreter/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../types/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../stream_manager/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../i18n/src/include
)

target_link_libraries(${module_library_builtin_name}
  PRIVATE
    ${module_library_name}
    nlsError_manager
    nlsI18n
    nlsInterpreter
    nlsTypes
)

nelson_install_library(${module_library_builtin_name})
nelson_install_module_data(${module_name})
