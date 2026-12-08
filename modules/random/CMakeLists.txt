# ==============================================================================
# Copyright (c) 2016-present Allan CORNET (Nelson)
# ==============================================================================
# This file is part of Nelson.
# =============================================================================
# LICENCE_BLOCK_BEGIN
# SPDX-License-Identifier: LGPL-3.0-or-later
# LICENCE_BLOCK_END
# ==============================================================================
set(module_name random)
set(module_library_name nlsRandom)
set(module_library_builtin_name ${module_library_name}_builtin)
# ==============================================================================
nelson_module_sources_from_glob(
  RANDOM_SRC
  DIRS
  ${CMAKE_CURRENT_SOURCE_DIR}/src/cpp
  ${CMAKE_CURRENT_SOURCE_DIR}/src/c/mt19937
  ${CMAKE_CURRENT_SOURCE_DIR}/src/c/dsfmt
)

add_library(${module_library_name} ${RANDOM_SRC})

# dSFMT period exponent: same value dSFMT.h assumes by default, set explicitly so
# every translation unit agrees and the header stops emitting its #warning.
target_compile_definitions(${module_library_name} PRIVATE DSFMT_MEXP=19937)
# With SSE2 (any x86-64 target), dSFMT refills its buffer with vector code: same
# sequence as the scalar code, faster. Tested on the target, so a cross build to
# arm64 keeps the scalar code.
include(CheckCSourceCompiles)
check_c_source_compiles(
  "#include <emmintrin.h>
int main(void) { __m128i a = _mm_setzero_si128(); (void)a; return 0; }"
  NELSON_RANDOM_HAVE_SSE2
)
if(NELSON_RANDOM_HAVE_SSE2)
  target_compile_definitions(${module_library_name} PRIVATE HAVE_SSE2)
endif()

target_include_directories(${module_library_name}
  PUBLIC
    $<BUILD_INTERFACE:${CMAKE_CURRENT_SOURCE_DIR}/src/include>
    $<INSTALL_INTERFACE:include/${PROJECT_NAME}/${module_name}>
  PRIVATE
    ${OpenMP_CXX_INCLUDE_DIRS}
    ${CMAKE_CURRENT_SOURCE_DIR}/src/c/mt19937
    ${CMAKE_CURRENT_SOURCE_DIR}/src/c/dsfmt
    ${CMAKE_CURRENT_SOURCE_DIR}/src/c/philox
    ${CMAKE_CURRENT_SOURCE_DIR}/src/c/threefry
    ${CMAKE_CURRENT_SOURCE_DIR}/../commons/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../types/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../error_manager/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../nelson_manager/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../stream_manager/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../i18n/src/include
)

target_link_libraries(${module_library_name}
  PRIVATE
    nlsError_manager
    nlsI18n
    nlsNelson_manager
    nlsTypes
    ${OpenMP_CXX_LIBRARIES}
)
# ==============================================================================
# Builtin library
# ==============================================================================
nelson_module_sources_from_glob(
  RANDOM_BUILTIN
  DIRS
  ${CMAKE_CURRENT_SOURCE_DIR}/builtin/cpp
)

add_library(${module_library_builtin_name} ${RANDOM_BUILTIN})

target_include_directories(${module_library_builtin_name}
  PUBLIC
    $<BUILD_INTERFACE:${CMAKE_CURRENT_SOURCE_DIR}/builtin/include>
    $<INSTALL_INTERFACE:include/${PROJECT_NAME}/${module_name}>
  PRIVATE
    ${CMAKE_CURRENT_SOURCE_DIR}/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../interpreter/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../commons/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../types/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../stream_manager/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../overload/src/include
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
# ==============================================================================
nelson_install_library(${module_library_name})
nelson_install_library(${module_library_builtin_name})
nelson_install_module_data(${module_name})
