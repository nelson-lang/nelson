;==============================================================================
; Copyright (c) 2016-present Allan CORNET (Nelson)
;==============================================================================
; This file is part of Nelson.
;==============================================================================
; LICENCE_BLOCK_BEGIN
; SPDX-License-Identifier: LGPL-3.0-or-later
; LICENCE_BLOCK_END
;==============================================================================
#define MODULE_NAME "spreadsheet"
;==============================================================================
Source: {#RootPath}bin\{#BinPath}\libnlsSpreadsheet.dll; DestDir: {app}\bin\{#BinPath}\;Components: {#COMPONENT_SPREADSHEET};
Source: {#RootPath}bin\{#BinPath}\libnlsSpreadsheet_builtin.dll; DestDir: {app}\bin\{#BinPath}\;Components: {#COMPONENT_SPREADSHEET};
;==============================================================================
Source: {#RootPath}modules\{#MODULE_NAME}\loader.m; DestDir: {app}\modules\{#MODULE_NAME}\;Components: {#COMPONENT_SPREADSHEET};
Source: {#RootPath}modules\{#MODULE_NAME}\etc\startup.m; DestDir: {app}\modules\{#MODULE_NAME}\etc\;Components: {#COMPONENT_SPREADSHEET};
Source: {#RootPath}modules\{#MODULE_NAME}\etc\finish.m; DestDir: {app}\modules\{#MODULE_NAME}\etc\;Components: {#COMPONENT_SPREADSHEET};
;==============================================================================
Source: {#RootPath}modules\{#MODULE_NAME}\functions\*.m; DestDir: {app}\modules\{#MODULE_NAME}\functions\;Components: {#COMPONENT_SPREADSHEET};
Source: {#RootPath}modules\{#MODULE_NAME}\functions\+nelson\+io\+text\*.m; DestDir: {app}\modules\{#MODULE_NAME}\functions\+nelson\+io\+text\;Components: {#COMPONENT_SPREADSHEET};
Source: {#RootPath}modules\{#MODULE_NAME}\functions\+nelson\+io\+json\*.m; DestDir: {app}\modules\{#MODULE_NAME}\functions\+nelson\+io\+json\;Components: {#COMPONENT_SPREADSHEET};
Source: {#RootPath}modules\{#MODULE_NAME}\functions\+nelson\+io\+spreadsheet\*.m; DestDir: {app}\modules\{#MODULE_NAME}\functions\+nelson\+io\+spreadsheet\;Components: {#COMPONENT_SPREADSHEET};
Source: {#RootPath}modules\{#MODULE_NAME}\functions\+nelson\+io\+internal\*.m; DestDir: {app}\modules\{#MODULE_NAME}\functions\+nelson\+io\+internal\; Flags: recursesubdirs;Components: {#COMPONENT_SPREADSHEET};
Source: {#RootPath}modules\{#MODULE_NAME}\functions\private\*.m; DestDir: {app}\modules\{#MODULE_NAME}\functions\private\;Components: {#COMPONENT_SPREADSHEET};
;==============================================================================
Source: {#RootPath}modules\{#MODULE_NAME}\examples\*; DestDir: {app}\modules\{#MODULE_NAME}\examples\; Flags: recursesubdirs;Components: {#COMPONENT_SPREADSHEET};
;==============================================================================
Source: {#RootPath}modules\{#MODULE_NAME}\help\*.nhz; DestDir: {app}\modules\{#MODULE_NAME}\help\; Flags: recursesubdirs;Components: {#COMPONENT_SPREADSHEET} and {#COMPONENT_HELP_FILES};
;==============================================================================
Source: {#RootPath}modules\{#MODULE_NAME}\tests\*.m; DestDir: {app}\modules\{#MODULE_NAME}\tests\; Flags: recursesubdirs;Components: {#COMPONENT_SPREADSHEET} and {#COMPONENT_TESTS_MANAGER} and {#COMPONENT_UNIT_TESTS};
Source: {#RootPath}modules\{#MODULE_NAME}\tests\*.xls; DestDir: {app}\modules\{#MODULE_NAME}\tests\; Flags: recursesubdirs;Components: {#COMPONENT_SPREADSHEET} and {#COMPONENT_TESTS_MANAGER} and {#COMPONENT_UNIT_TESTS};
Source: {#RootPath}modules\{#MODULE_NAME}\tests\*.xlsx; DestDir: {app}\modules\{#MODULE_NAME}\tests\; Flags: recursesubdirs;Components: {#COMPONENT_SPREADSHEET} and {#COMPONENT_TESTS_MANAGER} and {#COMPONENT_UNIT_TESTS};
Source: {#RootPath}modules\{#MODULE_NAME}\tests\*.csv; DestDir: {app}\modules\{#MODULE_NAME}\tests\; Flags: recursesubdirs;Components: {#COMPONENT_SPREADSHEET} and {#COMPONENT_TESTS_MANAGER} and {#COMPONENT_UNIT_TESTS};
Source: {#RootPath}modules\{#MODULE_NAME}\tests\*.xml; DestDir: {app}\modules\{#MODULE_NAME}\tests\; Flags: recursesubdirs;Components: {#COMPONENT_SPREADSHEET} and {#COMPONENT_TESTS_MANAGER} and {#COMPONENT_UNIT_TESTS};
;==============================================================================
