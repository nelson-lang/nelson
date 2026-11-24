@echo off
rem =============================================================================
rem Copyright (c) 2016-present Allan CORNET (Nelson)
rem =============================================================================
rem This file is part of Nelson.
rem =============================================================================
rem # LICENCE_BLOCK_BEGIN
rem # SPDX-License-Identifier: LGPL-3.0-or-later
rem # LICENCE_BLOCK_END
rem =============================================================================
rem Windows ARM64 counterpart of copy-dependencies-x64.bat.
rem Differences with x64: no Intel MKL (BLAS/LAPACK comes from the OpenBLAS
rem wrapper libnlsblaslapack.dll, FFT from the fftw folder) and no MS-MPI.
rem
rem Scope all working variables so they do not leak into the caller's
rem environment. In particular this script uses a "rc" variable for robocopy
rem exit codes; without setlocal it would export RC=<code> (env vars are
rem case-insensitive on Windows), which cmake later reads as the resource
rem compiler (CMAKE_RC_COMPILER) and fails with "Could not find the compiler
rem specified in the environment variable RC".
setlocal EnableExtensions

rem Resolve THIRD_PARTY__DIR to absolute path
pushd "%~dp0..\..\..\nelson-thirdparty-arm64" 2>nul
if errorlevel 1 (
    echo ERROR: Third-party directory not found: "%~dp0..\..\..\nelson-thirdparty-arm64"
    exit /b 1
)
set "THIRD_PARTY__DIR=%CD%"
popd

rem Resolve BIN_DIR to absolute path
pushd "%~dp0..\..\bin\ARM64" 2>nul
if errorlevel 1 (
    echo ERROR: Bin directory not found: "%~dp0..\..\bin\ARM64"
    exit /b 1
)
set "BIN_DIR=%CD%"
popd

rem =============================================================================
rem Install dll files in bin directory
rem robocopy exit codes 0-7 are informational (success), 8+ indicate errors.
rem Order matters when several packages ship a DLL with the same name: the last
rem copy wins (same order as copy-dependencies-x64.bat).
for %%p in (
    arpack-ng
    curl
    libgif
    libpng
    libwebp
    hdf5
    icu
    libffi
    libgit2
    libsndfile
    libxml2
    libxslt
    matio
    netcdf
    openblas
    pcre
    portaudio
    sundials
    highs
    qhull
    arrow
    taglib
    tiff
    libjpeg-turbo
    umfpack
    fftw
    zlib
) do (
    call :_copy_package_dlls %%p
    if errorlevel 1 exit /b 1
)

rem zstd is optional: without it, ZIP Zstandard entries are not supported.
set "SRC=%THIRD_PARTY__DIR%\zstd\bin"
if exist "%SRC%\" (
    robocopy "%SRC%" "%BIN_DIR%" *.dll /NJH /NJS /NFL /NDL >nul 2>&1
    if errorlevel 8 ( echo ERROR: Failed to copy zstd DLLs & exit /b 1 )
) else (
    echo WARNING: zstd folder not found, ZIP Zstandard entries disabled: "%SRC%"
)

rem libarchive: copied after arrow and tiff so its newer liblzma and lz4 win.
call :_copy_package_dlls libarchive
if errorlevel 1 exit /b 1

rem BLAS/LAPACK import library, next to the binaries like the x64 MKL wrapper
rem (used to link user code against libnlsblaslapack.dll).
set "SRC=%THIRD_PARTY__DIR%\openblas\lib"
robocopy "%SRC%" "%BIN_DIR%" libnlsblaslapack.lib /NJH /NJS /NFL /NDL >nul 2>&1
set rc=%ERRORLEVEL%
if %rc% GEQ 8 ( echo ERROR: Failed to copy libnlsblaslapack.lib (robocopy rc=%rc%) & exit /b 1 )

rem dawn (WebGPU) - optional dependency of the gpu_engine module; skip if absent.
rem On ARM64, webgpu_dawn.dll links abseil_dll.dll and uses the DXC compiler.
set "SRC=%THIRD_PARTY__DIR%\dawn\bin"
if not exist "%SRC%\" (
    echo INFO: dawn not found in "%SRC%", skipping optional gpu_engine dependency.
    goto :dawn_done
)
robocopy "%SRC%" "%BIN_DIR%" webgpu_dawn.dll abseil_dll.dll dxcompiler.dll dxil.dll /NJH /NJS /NFL /NDL >nul 2>&1
set rc=%ERRORLEVEL%
if %rc% GEQ 8 ( echo ERROR: Failed to copy dawn DLLs (robocopy rc=%rc%) & exit /b 1 )
:dawn_done

rem WebView2 loader - required by the web_engine module to host nflow/open_system in
rem an embedded WebView2 window. WebUI resolves it at runtime with
rem LoadLibraryA("WebView2Loader.dll"), so it must sit next to the binaries; the
rem system-wide WebView2 Runtime alone is NOT enough. Without it WebUI silently
rem falls back to an app-mode browser window. Optional; skip if absent.
set "SRC=%THIRD_PARTY__DIR%\webview\bin"
if not exist "%SRC%\" (
    echo INFO: webview not found in "%SRC%", skipping optional WebView2 loader.
    goto :webview_done
)
robocopy "%SRC%" "%BIN_DIR%" WebView2Loader.dll /NJH /NJS /NFL /NDL >nul 2>&1
set rc=%ERRORLEVEL%
if %rc% GEQ 8 ( echo ERROR: Failed to copy WebView2 loader (robocopy rc=%rc%) & exit /b 1 )
:webview_done

rem visual c++ runtime
set "SRC=%THIRD_PARTY__DIR%\vc14.5-runtime"
if not exist "%SRC%\" (
    echo ERROR: Source folder not found: "%SRC%"
    exit /b 1
)
robocopy "%SRC%" "%BIN_DIR%" *.dll vc_redist.arm64.exe /NJH /NJS /NFL /NDL >nul 2>&1
set rc=%ERRORLEVEL%
if %rc% GEQ 8 ( echo ERROR: Failed to copy vc14.5-runtime files (robocopy rc=%rc%) & exit /b 1 )
rem =============================================================================
rem Copy optional tooling (clang-format / cmake) into nelson/tools
rem Resolve NELSON_DIR to absolute path
pushd "%~dp0\..\.." 2>nul
if %ERRORLEVEL% GEQ 1 (
    echo WARNING: Nelson directory not found: "%~dp0\..\.."
    set "NELSON_DIR="
) else (
    set "NELSON_DIR=%CD%"
    popd
)

rem ClangFormat
echo Copying clang-format runtime/tools...
if not defined NELSON_DIR goto :skip_clangformat_nelson
if exist "%THIRD_PARTY__DIR%\clang-format\" goto :copy_clangformat
echo Skipping clang-format (not available in third-party sources).
goto :after_clangformat

:copy_clangformat
if not exist "%NELSON_DIR%\tools\clang-format\" (
    mkdir "%NELSON_DIR%\tools\clang-format" >nul 2>&1
)
xcopy /E /I /Y "%THIRD_PARTY__DIR%\clang-format" "%NELSON_DIR%\tools\clang-format" >nul 2>&1
goto :after_clangformat

:skip_clangformat_nelson
echo Skipping clang-format (NELSON_DIR not resolved).

:after_clangformat

rem CMake helper files
echo Copying cmake helper files...
if not defined NELSON_DIR goto :skip_cmake_nelson
if exist "%THIRD_PARTY__DIR%\cmake\" goto :copy_cmake
echo Skipping cmake helper files (not available in third-party sources).
goto :after_cmake

:copy_cmake
if not exist "%NELSON_DIR%\tools\cmake\" (
    mkdir "%NELSON_DIR%\tools\cmake" >nul 2>&1
)
rem Keep stdout quiet (long file list) but let copy errors surface on stderr.
xcopy /E /I /Y "%THIRD_PARTY__DIR%\cmake" "%NELSON_DIR%\tools\cmake" >nul
if errorlevel 1 echo WARNING: xcopy reported an error while copying cmake helper files.
rem The share directory holds cmake's Modules; without it cmake fails at runtime
rem with "Could not find CMAKE_ROOT". Verify the copy actually brought it over.
if not exist "%NELSON_DIR%\tools\cmake\bin\cmake.exe" echo WARNING: cmake executable missing after copy: "%NELSON_DIR%\tools\cmake\bin\cmake.exe".
if not exist "%NELSON_DIR%\tools\cmake\share\" echo WARNING: cmake share directory missing after copy - dlmake/mex will fail with "Could not find CMAKE_ROOT". Check the third-party source "%THIRD_PARTY__DIR%\cmake\share".
goto :after_cmake

:skip_cmake_nelson
echo Skipping cmake helper files (NELSON_DIR not resolved).

:after_cmake

rem =============================================================================
rem End of the main flow. Terminate here so execution does NOT fall through into
rem the subroutine definitions below.
exit /b 0

rem helper: copy <package>\bin\*.dll into BIN_DIR (the package is required)
:_copy_package_dlls
rem %1 = package folder name in the third-party directory
set "SRC=%THIRD_PARTY__DIR%\%~1\bin"
if not exist "%SRC%\" (
    echo ERROR: Source folder not found: "%SRC%"
    exit /b 1
)
robocopy "%SRC%" "%BIN_DIR%" *.dll /NJH /NJS /NFL /NDL >nul 2>&1
set rc=%ERRORLEVEL%
if %rc% GEQ 8 (
    echo ERROR: Failed to copy %~1 DLLs - robocopy rc=%rc%
    exit /b 1
)
exit /b 0
