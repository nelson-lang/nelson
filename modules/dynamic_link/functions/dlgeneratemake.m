%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [status, message, generatedfilename] = dlgeneratemake(varargin)
  % dlgeneratemake('f:/demo', 'toto', {'f:/demo/toto.cpp'}, {'f:/demo/'}, {'NLSDYNAMIC_LINK_EXPORTS'}, {'msvcrt.lib'},'Debug')
  % dlgeneratemake(destinationdir, libname, c_cpp_files, includes, defines, external_libraries, build_configuration, c_flags, cxx_flags)
  % dlgeneratemake('f:/demo', 'toto', {'f:/demo/toto.cpp'}, {'f:/demo/'}, {'NLSDYNAMIC_LINK_EXPORTS'})

  generatedfilename = [];
  message = '';
  if nargin < 4
    error('Nelson:dlgeneratemake:least4InputArgumentsExpected2', 'At least 4 input arguments expected.');
  end
  if nargin > 10
    error('Nelson:dlgeneratemake:wrongNumberOutputArguments2', 'Wrong number of output arguments.');
  end

  maketype = 'dynamic_library';
  indexstart = 1;
  if strcmp(varargin{1}, 'executable') == true
    maketype = 'executable';
    indexstart = 2;
  end
  if strcmp(varargin{1}, 'dynamic_library') == true
    maketype = 'dynamic_library';
    indexstart = 2;
  end

  destinationdir = varargin{indexstart};
  libname = varargin{indexstart + 1};
  c_cpp_files = varargin{indexstart + 2};
  includes = varargin{indexstart + 3};
  if nargin > indexstart + 3
    defines = varargin{indexstart + 4};
  else
    defines = [];
  end
  if nargin > indexstart + 4
    external_libraries = varargin{indexstart + 5};
  else
    external_libraries = [];
  end
  build_configuration = [];
  if nargin > indexstart + 5
    build_configuration = varargin{indexstart + 6};
  end
  c_flags = [];
  if nargin > indexstart + 6
    c_flags = varargin{indexstart + 7};
  end
  if isempty(c_flags)
    c_flags = '';
  end
  cxx_flags = [];
  if nargin > indexstart + 7
    cxx_flags = varargin{indexstart + 8};
  end
  if isempty(cxx_flags)
    cxx_flags = '';
  end

  r = checkDestinationDir(destinationdir);
  if ~r
    status = r;
    message = _('A valid destination directory expected.');
    if nargout == 0
      error('Nelson:dlgeneratemake:failed', '%s', message);
    end
    return
  end
  r = checkLibraryName(libname);
  if ~r
    status = r;
    message = 'A valid destination library name expected.';
    if nargout == 0
      error('Nelson:dlgeneratemake:failed', '%s', message);
    end
    return
  end
  [r, c_cpp_files] = checkAndPrepareCppFiles(c_cpp_files);
  if ~r
    status = r;
    message = 'A valid list of c/cpp files expected.';
    if nargout == 0
      error('Nelson:dlgeneratemake:failed', '%s', message);
    end
    return
  end
  [r, includes] = checkAndPrepareIncludesDirectories(includes);
  if ~r
    status = r;
    message = 'A valid list of includes directories expected.';
    if nargout == 0
      error('Nelson:dlgeneratemake:failed', '%s', message);
    end
    return
  end
  [r, defines] = checkAndPrepareDefines(defines);
  if ~r
    status = r;
    message = 'A valid list of define expected.';
    if nargout == 0
      error('Nelson:dlgeneratemake:failed', '%s', message);
    end
    return
  end
  [r, external_libraries] = checkAndPrepareExternalLibraries(external_libraries);
  if ~r
    status = r;
    message = 'A valid list of external libraries expected.';
    if nargout == 0
      error('Nelson:dlgeneratemake:failed', '%s', message);
    end
    return
  end
  [r, build_configuration] = checkAndPrepareBuildConfiguration(build_configuration);
  if ~r
    status = r;
    message = 'A valid build configuration value expected.';
    if nargout == 0
      error('Nelson:dlgeneratemake:failed', '%s', message);
    end
    return
  end
  [r, c_flags] = checkAndPrepareCflags(c_flags);
  if ~r
    status = r;
    message = 'A valid c_flags configuration value expected.';
    if nargout == 0
      error('Nelson:dlgeneratemake:failed', '%s', message);
    end
    return
  end
  [r, cxx_flags] = checkAndPrepareCflags(cxx_flags);
  if ~r
    status = r;
    message = 'A valid cxx_flags configuration value expected.';
    if nargout == 0
      error('Nelson:dlgeneratemake:failed', '%s', message);
    end
    return
  end
  wasm32 = strcmp(dltarget(), 'wasm32');
  if wasm32 && strcmp(maketype, 'executable')
    error('Nelson:dlgeneratemake:wasm32Executable', _('wasm32 target only builds dynamic libraries (side modules).'));
  end
  if wasm32
    templatefilename = [modulepath('dynamic_link'), '/resources/template_cmake_wasm.txt'];
  elseif strcmp(maketype, 'executable') == true
    templatefilename = [modulepath('dynamic_link'), '/resources/template_executable_cmake.txt'];
  else
    templatefilename = [modulepath('dynamic_link'), '/resources/template_cmake.txt'];
  end
  if ~isfile(templatefilename)
    error('Nelson:dlgeneratemake:templateMissing', 'template file is missing.');
  end
  template_cmake = fileread(templatefilename);
  template_cmake = replace(template_cmake, '__OUTPUT_DIRECTORY__', destinationdir);
  template_cmake = replace(template_cmake, '__C_FLAGS__', c_flags);
  template_cmake = replace(template_cmake, '__CXX_FLAGS__', cxx_flags);
  template_cmake = replace(template_cmake, '__DEFINES__', defines);
  template_cmake = replace(template_cmake, '__C_CPP_FILES__', c_cpp_files);
  template_cmake = replace(template_cmake, '__INCLUDES__', includes);
  template_cmake = replace(template_cmake, '__EXTERNAL_LIBRARIES__', external_libraries);
  template_cmake = replace(template_cmake, '__CMAKE_BUILD_TYPE__', build_configuration);
  if wasm32
    template_cmake = replace(template_cmake, '__WASM_SIDE_MODULE_CONFIG__', wasmSideModuleConfig());
  end
  if strcmp(maketype, 'executable') == true
    template_cmake = replace(template_cmake, '__EXECUTABLE_NAME__', libname);
  else
    template_cmake = replace(template_cmake, '__LIBRARY_NAME__', libname);
  end
  template_cmake = replace(template_cmake, [newline, newline], newline);
  generatedfilename = [destinationdir, '/CMakeLists.txt'];
  filewrite(generatedfilename, template_cmake);
  status = true;
end
%=============================================================================
function r = checkDestinationDir(destinationdir)
  if ischar(destinationdir)
    r = isdir(destinationdir);
  else
    r = false;
  end
end
%=============================================================================
function r = checkLibraryName(libname)
  if ischar(libname)
    r = true;
  else
    r = false;
  end
end
%=============================================================================
function [r, c_cpp_files_modified] = checkAndPrepareCppFiles(c_cpp_files)
  c_cpp_files_modified = '';
  if ischar(c_cpp_files)
    c_cpp_files = {uniformizePath(c_cpp_files)};
  end
  if isempty(c_cpp_files)
    c_cpp_files = {};
  end
  if (isempty(c_cpp_files) && iscell(c_cpp_files))
    r = true;
    return
  end
  if iscellstr(c_cpp_files)
    for k = c_cpp_files(:)'
      if ~isfile(k{1})
        c_cpp_files_modified = '';
        r = false;
        return
      end
      c_cpp_files_modified = [c_cpp_files_modified, newline, ['"', uniformizePath(k{1}), '"']];
    end
    r = true;
  else
    r = false;
  end
end
%=============================================================================
function [r, includes_modified] = checkAndPrepareIncludesDirectories(includes)
  includes_modified = '';
  if ischar(includes)
    includes = {uniformizePath(includes)};
  end
  if isempty(includes)
    includes = {};
  end
  if (isempty(includes) && iscell(includes))
    r = true;
    return
  end
  if iscellstr(includes)
    for k = includes(:)'
      if ~isdir(k{1})
        includes_modified = '';
        r = false;
        return
      end
      includes_modified = [includes_modified, newline, ['"', uniformizePath(k{1}), '"']];
    end
    r = true;
  else
    r = false;
  end
end
%=============================================================================
function [r, defines_modified] = checkAndPrepareDefines(defines)
  defines_modified = '';
  if ischar(defines)
    defines = {defines};
  end
  if isempty(defines)
    defines = {};
  end
  if (isempty(defines) && iscell(defines))
    r = true;
    return
  end
  if iscellstr(defines)
    for k = defines(:)'
      if ~ischar(k{1})
        defines_modified = '';
        r = false;
        return
      end
      defines_modified = [defines_modified, newline, ['add_compile_definitions(', k{1}, ')']];
    end
    r = true;
  else
    r = false;
  end
end
%=============================================================================
function modifiedName = addLibrarySuffix(libraryName)
  modifiedName = libraryName;
  if ispc()
    if ~(endsWith(libraryName, '.a') || endsWith(libraryName, '.lib'))
      modifiedName = [libraryName, '.lib'];
    end
  else
    % Leave an already resolved library file untouched (full path to an
    % unversioned '.so'/'.dylib' or a versioned 'libfoo.so.N'); otherwise add
    % the shared library extension so a bare name becomes 'libfoo.so'.
    if ~hasLibrarySuffix(libraryName)
      modifiedName = [libraryName, getdynlibext()];
    end
  end
end
%=============================================================================
function r = hasLibrarySuffix(libraryName)
  r = endsWith(libraryName, '.a') || ...
    endsWith(libraryName, '.dylib') || ...
    ~isempty(regexp(libraryName, '\.so(\.[0-9]+)*$', 'once'));
end
%=============================================================================
function [r, external_libraries_modified] = checkAndPrepareExternalLibraries(external_libraries)
  external_libraries_modified = '';
  if ischar(external_libraries)
    external_libraries = {uniformizePath(addLibrarySuffix(external_libraries))};
  end
  if isempty(external_libraries)
    external_libraries = {};
  end
  if (isempty(external_libraries) && iscell(external_libraries))
    r = true;
    return
  end
  if iscellstr(external_libraries)
    for k = external_libraries(:)'
      if ~ischar(k{1})
        external_libraries_modified = '';
        r = false;
        return
      end
      external_libraries_modified = [external_libraries_modified, newline, ['"', ...
        uniformizePath(addLibrarySuffix(k{1})), '"']];
    end
    r = true;
  else
    r = false;
  end
end
%=============================================================================
function [r, build_configuration_modified] = checkAndPrepareBuildConfiguration(build_configuration)
  build_configuration_modified = '';
  if isempty(build_configuration)
    % default follows the build type of Nelson itself
    ver_comp = version('-compiler');
    if strcmp(ver_comp{2}, 'debug')
      build_configuration = 'Debug';
    else
      build_configuration = 'Release';
    end
  end
  if ischar(build_configuration)
    r = strcmp(build_configuration, 'Debug') || strcmp(build_configuration, 'Release');
    if r
      build_configuration_modified = ['set(CMAKE_BUILD_TYPE ', build_configuration, ')'];
    end
  else
    r = false;
  end
end
%=============================================================================
function [r, c_flags_modified] = checkAndPrepareCflags(c_flags)
  if isempty(c_flags)
    r = true;
    c_flags_modified = '';
  else
    if ischar(c_flags)
      r = true;
      c_flags_modified = ['set(CMAKE_C_FLAGS "', c_flags, '")'];
    else
      r = false;
      c_flags_modified = '';
    end
  end
end
%=============================================================================
function [r, cxx_flags_modified] = checkAndPrepareCppflags(cxx_flags)
  if isempty(cxx_flags)
    r = true;
    cxx_flags_modified = '';
  else
    if ischar(cxx_flags)
      r = true;
      cxx_flags_modified = ['set(CMAKE_CXX_FLAGS "', cxx_flags, '")'];
    else
      r = false;
      cxx_flags_modified = '';
    end
  end
end
%=============================================================================
function pathOut = uniformizePath(pathIn)
  pathOut = replace(pathIn, '\', '/');
end
%=============================================================================
function configFile = wasmSideModuleConfig()
  % Flags shared with the WebAssembly engine, written by its CMake configure
  % step under <build dir>/generated/wasm-runtime/side-module.cmake.
  buildDir = getenv('NELSON_WASM_BUILD_DIR');
  if isempty(buildDir)
    buildDir = [nelsonroot(), '/temp/build-wasm'];
  end
  buildDir = regexprep(strrep(buildDir, '\', '/'), '/+$', '');
  configFile = [buildDir, '/generated/wasm-runtime/side-module.cmake'];
  if ~isfile(configFile)
    error('Nelson:dlgeneratemake:wasmConfigMissing', _('WebAssembly engine configuration not found: %s (configure the wasm preset or set NELSON_WASM_BUILD_DIR).'), configFile);
  end
end
%=============================================================================
