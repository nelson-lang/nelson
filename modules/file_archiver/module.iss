;==============================================================================
; Copyright (c) 2016-present Allan CORNET (Nelson)
;==============================================================================
; This file is part of Nelson.
;==============================================================================
; LICENCE_BLOCK_BEGIN
; SPDX-License-Identifier: LGPL-3.0-or-later
; LICENCE_BLOCK_END
;==============================================================================
#define MODULE_NAME "file_archiver"
;==============================================================================
Source: {#RootPath}bin\{#BinPath}\{#ZLIB_DLL}; DestDir: {app}\bin\{#BinPath}\;Components: {#COMPONENT_FILE_ARCHIVER};
; Zstandard ZIP entries; absent when the third-party zstd folder was not present at build time.
Source: {#RootPath}bin\{#BinPath}\zstd.dll; DestDir: {app}\bin\{#BinPath}\;Components: {#COMPONENT_FILE_ARCHIVER}; Flags: skipifsourcedoesntexist;
; libarchive and its dependencies.
Source: {#RootPath}bin\{#BinPath}\archive.dll; DestDir: {app}\bin\{#BinPath}\;Components: {#COMPONENT_FILE_ARCHIVER};
Source: {#RootPath}bin\{#BinPath}\bz2.dll; DestDir: {app}\bin\{#BinPath}\;Components: {#COMPONENT_FILE_ARCHIVER};
Source: {#RootPath}bin\{#BinPath}\liblzma.dll; DestDir: {app}\bin\{#BinPath}\;Components: {#COMPONENT_FILE_ARCHIVER};
Source: {#RootPath}bin\{#BinPath}\lz4.dll; DestDir: {app}\bin\{#BinPath}\;Components: {#COMPONENT_FILE_ARCHIVER};
;==============================================================================
Source: {#RootPath}bin\{#BinPath}\libnlsFile_archiver.dll; DestDir: {app}\bin\{#BinPath}\;Components: {#COMPONENT_FILE_ARCHIVER};
; The reduced no- stub only satisfies the static import from the full ipc
; module (compiler and nflow force FILE_ARCHIVER on). A CLI-only install has
; no importer, so it ships only when ipc is present but FILE_ARCHIVER is not.
Source: {#RootPath}bin\{#BinPath}\libno-nlsFile_archiver.dll; DestDir: {app}\bin\{#BinPath}\;DestName:libnlsFile_archiver.dll;Components: {#COMPONENT_IPC} and not {#COMPONENT_FILE_ARCHIVER};
Source: {#RootPath}bin\{#BinPath}\libnlsFile_archiver_builtin.dll; DestDir: {app}\bin\{#BinPath}\;Components: {#COMPONENT_FILE_ARCHIVER};
;==============================================================================
Source: {#RootPath}modules\{#MODULE_NAME}\loader.m; DestDir: {app}\modules\{#MODULE_NAME}\;Components: {#COMPONENT_FILE_ARCHIVER};
Source: {#RootPath}modules\{#MODULE_NAME}\etc\startup.m; DestDir: {app}\modules\{#MODULE_NAME}\etc\;Components: {#COMPONENT_FILE_ARCHIVER};
Source: {#RootPath}modules\{#MODULE_NAME}\etc\finish.m; DestDir: {app}\modules\{#MODULE_NAME}\etc\;Components: {#COMPONENT_FILE_ARCHIVER};
;==============================================================================
Source: {#RootPath}modules\{#MODULE_NAME}\functions\*; DestDir: {app}\modules\{#MODULE_NAME}\functions\; Flags: recursesubdirs;Components: {#COMPONENT_FILE_ARCHIVER};
;==============================================================================
Source: {#RootPath}modules\{#MODULE_NAME}\examples\*; DestDir: {app}\modules\{#MODULE_NAME}\examples\; Flags: recursesubdirs;Components: {#COMPONENT_FILE_ARCHIVER};
;==============================================================================
Source: {#RootPath}modules\{#MODULE_NAME}\help\*.nhz; DestDir: {app}\modules\{#MODULE_NAME}\help\; Flags: recursesubdirs;Components: {#COMPONENT_FILE_ARCHIVER} and {#COMPONENT_HELP_FILES};
;==============================================================================
Source: {#RootPath}modules\{#MODULE_NAME}\tests\*.m; DestDir: {app}\modules\{#MODULE_NAME}\tests\; Flags: recursesubdirs;Components: {#COMPONENT_FILE_ARCHIVER} and {#COMPONENT_TESTS_MANAGER} and {#COMPONENT_UNIT_TESTS};
Source: {#RootPath}modules\{#MODULE_NAME}\tests\*.zip; DestDir: {app}\modules\{#MODULE_NAME}\tests\; Flags: recursesubdirs;Components: {#COMPONENT_FILE_ARCHIVER} and {#COMPONENT_TESTS_MANAGER} and {#COMPONENT_UNIT_TESTS};
Source: {#RootPath}modules\{#MODULE_NAME}\tests\*.7z; DestDir: {app}\modules\{#MODULE_NAME}\tests\; Flags: recursesubdirs;Components: {#COMPONENT_FILE_ARCHIVER} and {#COMPONENT_TESTS_MANAGER} and {#COMPONENT_UNIT_TESTS};
Source: {#RootPath}modules\{#MODULE_NAME}\tests\*.cpio; DestDir: {app}\modules\{#MODULE_NAME}\tests\; Flags: recursesubdirs;Components: {#COMPONENT_FILE_ARCHIVER} and {#COMPONENT_TESTS_MANAGER} and {#COMPONENT_UNIT_TESTS};
Source: {#RootPath}modules\{#MODULE_NAME}\tests\*.gz; DestDir: {app}\modules\{#MODULE_NAME}\tests\; Flags: recursesubdirs;Components: {#COMPONENT_FILE_ARCHIVER} and {#COMPONENT_TESTS_MANAGER} and {#COMPONENT_UNIT_TESTS};
;==============================================================================
