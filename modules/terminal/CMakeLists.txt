# ==============================================================================
# Copyright (c) 2016-present Allan CORNET (Nelson)
# ==============================================================================
# This file is part of Nelson.
# =============================================================================
# LICENCE_BLOCK_BEGIN
# SPDX-License-Identifier: LGPL-3.0-or-later
# LICENCE_BLOCK_END
# ==============================================================================
set(module_name terminal)
set(module_library_name nlsTerminal)
# ==============================================================================
nelson_module_sources_from_glob(
  TERMINAL_SRC
  DIRS
  ${CMAKE_CURRENT_SOURCE_DIR}/src/cpp
)
list(FILTER TERMINAL_SRC EXCLUDE REGEX "TerminalDevice(Windows|Posix)\\.cpp$")
if(WIN32)
  list(APPEND TERMINAL_SRC
    ${CMAKE_CURRENT_SOURCE_DIR}/src/cpp/TerminalDeviceWindows.cpp
  )
else()
  list(APPEND TERMINAL_SRC
    ${CMAKE_CURRENT_SOURCE_DIR}/src/cpp/TerminalDevicePosix.cpp
  )
endif()
# ==============================================================================
add_library(${module_library_name} ${TERMINAL_SRC})

target_include_directories(${module_library_name}
  PUBLIC
    $<BUILD_INTERFACE:${CMAKE_CURRENT_SOURCE_DIR}/src/include>
    $<INSTALL_INTERFACE:include/${PROJECT_NAME}/${module_name}>
  PRIVATE
    ${CMAKE_CURRENT_SOURCE_DIR}/src/c
    ${CMAKE_CURRENT_SOURCE_DIR}/src/cpp
    ${CMAKE_CURRENT_SOURCE_DIR}/../types/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../interpreter/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../stream_manager/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../nelson_manager/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../text_completion/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../commons/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../commons/src/fmt/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../error_manager/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../characters_encoding/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../history_manager/src/include
    ${CMAKE_CURRENT_SOURCE_DIR}/../i18n/src/include
)

target_link_libraries(${module_library_name}
  PRIVATE
    nlsCharacters_encoding
    nlsCommons
    nlsHistory_manager
    nlsInterpreter
    nlsStream_manager
    nlsTypes
    nlsError_manager
    nlsNelson_manager
    nlsI18n
)

if(NOT WITHOUT_TEXT_COMPLETION_MODULE)
  target_link_libraries(${module_library_name} PRIVATE nlsText_completion)
endif()
# ==============================================================================
nelson_install_library(${module_library_name})

if(NELSON_PORTABLE_BUILD AND NELSON_PORTABLE_ENABLE_TESTS)
  add_executable(terminal_line_editor_tests
    tests/cpp/line_editor_tests.cpp
    src/cpp/LineEditor.cpp
  )
  target_include_directories(terminal_line_editor_tests PRIVATE src/cpp)
  target_link_libraries(terminal_line_editor_tests
    PRIVATE nlsCharacters_encoding
  )
  add_test(NAME terminal_line_editor_tests COMMAND terminal_line_editor_tests)
endif()
