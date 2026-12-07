# ==============================================================================
# Copyright (c) 2016-present Allan CORNET (Nelson)
# ==============================================================================
# This file is part of Nelson.
# =============================================================================
# LICENCE_BLOCK_BEGIN
# SPDX-License-Identifier: LGPL-3.0-or-later
# LICENCE_BLOCK_END
# ==============================================================================
set(module_name nflow_ssp)
set(module_library_name nlsNflow_ssp)
set(module_library_builtin_name nlsNflow_ssp_builtin)
# ==============================================================================
# SSP 1.0 / 2.0 XML tree reader, writer and XSD validator (libxml2).
# ==============================================================================
nelson_module_sources_from_glob(
  NFLOW_SSP_SRC
  DIRS
  ${CMAKE_CURRENT_SOURCE_DIR}/src/cpp
)
add_library(${module_library_name} ${NFLOW_SSP_SRC})
target_include_directories(${module_library_name}
  PUBLIC
    $<BUILD_INTERFACE:${CMAKE_CURRENT_SOURCE_DIR}/src/include>
    $<INSTALL_INTERFACE:include/${PROJECT_NAME}/${module_name}>
)
target_link_libraries(${module_library_name} PRIVATE LibXml2::LibXml2)
nelson_install_library(${module_library_name})
# ==============================================================================
# Builtin library
# ==============================================================================
nelson_module_sources_from_glob(
  NFLOW_SSP_BUILTIN
  DIRS
  ${CMAKE_CURRENT_SOURCE_DIR}/builtin/cpp
)
add_library(${module_library_builtin_name} ${NFLOW_SSP_BUILTIN})
target_include_directories(${module_library_builtin_name}
  PUBLIC
    $<BUILD_INTERFACE:${CMAKE_CURRENT_SOURCE_DIR}/builtin/include>
    $<INSTALL_INTERFACE:include/${PROJECT_NAME}/${module_name}>
  PRIVATE
    ${CMAKE_CURRENT_SOURCE_DIR}/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../interpreter/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../types/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../error_manager/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../i18n/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../commons/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../characters_encoding/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../stream_manager/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../nelson_manager/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../modules_manager/src/include
)
target_link_libraries(${module_library_builtin_name}
  PRIVATE
    nlsError_manager
    nlsNelson_manager
    nlsI18n
    nlsCommons
    nlsTypes
    nlsInterpreter
    nlsCharacters_encoding
    nlsNflow_ssp
)
nelson_install_library(${module_library_builtin_name})
# ==============================================================================
nelson_install_module_data(
  ${module_name}
  EXTRA_TEST_PATTERNS
  "*.ssp"
  "*.ssd"
  "*.ssv"
  "*.ssm"
  "*.ssb"
  "*.csv"
  "*.nflow"
  "LICENSE*"
  "README.md"
  "*.py"
  EXTRA_DIR_PATTERNS
  "resources/schema:*.xsd,*.txt"
)
# ==============================================================================
