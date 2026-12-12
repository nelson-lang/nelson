# ==============================================================================
# Copyright (c) 2016-present Allan CORNET (Nelson)
# ==============================================================================
# This file is part of Nelson.
# =============================================================================
# LICENCE_BLOCK_BEGIN
# SPDX-License-Identifier: LGPL-3.0-or-later
# LICENCE_BLOCK_END
# ==============================================================================
set(module_name graphics)
set(module_library_name nlsGraphics)
set(module_library_builtin_name ${module_library_name}_builtin)
# ==============================================================================
if(NOT NELSON_WASM_BUILD)
  find_package(OpenGL REQUIRED)
endif()
# ==============================================================================
nelson_module_sources_from_glob(
  GRAPHICS_SRC
  DIRS
  ${CMAKE_CURRENT_SOURCE_DIR}/src/cpp
  EXCLUDE
  "moc_.*\\.cpp$"
)

add_library(${module_library_name} ${GRAPHICS_SRC})

target_include_directories(${module_library_name}
  PUBLIC
    $<BUILD_INTERFACE:${CMAKE_CURRENT_SOURCE_DIR}/src/include>
    $<INSTALL_INTERFACE:include/${PROJECT_NAME}/${module_name}>
  PRIVATE
    ${CMAKE_CURRENT_SOURCE_DIR}/src/cpp
    ${EIGEN3_INCLUDE_DIR}
    ${CMAKE_CURRENT_SOURCE_DIR}/../font_metrics/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../render_web/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../engine/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../commons/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../commons/src/fmt/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../types/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../interpreter/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../stream_manager/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../error_manager/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../json/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../random/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../nelson_manager/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../characters_encoding/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../elementary_functions/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../i18n/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../core/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../files_folders_functions/src/include
)

target_link_libraries(${module_library_name}
  PRIVATE
    nlsCharacters_encoding
    nlsCommons
    nlsFontMetrics
    nlsRenderWeb
    nlsError_manager
    nlsI18n
    nlsEngine
    nlsStream_manager
    nlsElementary_functions
    nlsNelson_manager
    nlsInterpreter
    nlsTypes
)

# uihtml carries Data as JSON in both directions, so it needs the json module.
# Resolve the optional target at generation time, after all modules are configured.
target_link_libraries(${module_library_name}
  PRIVATE "$<TARGET_NAME_IF_EXISTS:nlsJson>"
)

# scatter jitter draws from a 'simdTwister' stream of the random module; without
# that module it falls back to a stream of the standard library.
target_link_libraries(${module_library_name}
  PRIVATE "$<TARGET_NAME_IF_EXISTS:nlsRandom>"
)
target_compile_definitions(${module_library_name}
  PRIVATE "$<$<NOT:$<TARGET_EXISTS:nlsRandom>>:NELSON_WITHOUT_RANDOM_MODULE>"
)

if(NOT WITHOUT_TBB AND TBB_FOUND)
  target_link_libraries(${module_library_name} PRIVATE ${TBB_LIBRARY})
endif()

if(APPLE)
  target_link_libraries(${module_library_name}
    PRIVATE
      "-framework CoreFoundation"
      "-framework CoreGraphics"
  )
endif()

# the Linux screen fallback loads X11 at run time
if(UNIX AND NOT APPLE AND NOT EMSCRIPTEN)
  target_link_libraries(${module_library_name} PRIVATE ${CMAKE_DL_LIBS})
endif()
# ==============================================================================
# Builtin library
# ==============================================================================
nelson_module_sources_from_glob(
  GRAPHICS_BUILTIN
  DIRS
  ${CMAKE_CURRENT_SOURCE_DIR}/builtin/cpp
)

add_library(${module_library_builtin_name} ${GRAPHICS_BUILTIN})

target_include_directories(${module_library_builtin_name}
  PUBLIC
    $<BUILD_INTERFACE:${CMAKE_CURRENT_SOURCE_DIR}/builtin/include>
    $<INSTALL_INTERFACE:include/${PROJECT_NAME}/${module_name}>
  PRIVATE
    ${CMAKE_CURRENT_SOURCE_DIR}/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../interpreter/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../commons/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../types/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../engine/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../stream_manager/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../nelson_manager/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../overload/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../characters_encoding/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../display_format/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../i18n/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../font_metrics/src/include
)

target_link_libraries(${module_library_builtin_name}
  PRIVATE
    ${module_library_name}
    nlsFontMetrics
    nlsCharacters_encoding
    nlsDisplay_format
    nlsError_manager
    nlsNelson_manager
    nlsI18n
    nlsCommons
    nlsInterpreter
    nlsTypes
)
# ==============================================================================
nelson_install_library(${module_library_name})
nelson_install_library(${module_library_builtin_name})
nelson_install_module_data(
  ${module_name}
  EXTRA_DIRS
  resources
  examples
  EXTRA_DIR_PATTERNS
  "tests/images:*.*"
)
