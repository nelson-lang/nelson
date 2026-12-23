%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 4-->
if ~ispc(); skip_testsuite('Visual Studio requires Windows.'); end
try
  installation = vswhere();
catch
  installation = [];
end
skip_testsuite(isempty(installation), 'Visual Studio is not installed.');
check_missing_toolset();
%=============================================================================
function check_missing_toolset()
  % The saved configuration names a toolset that a Visual Studio update removed.
  directory = tempname();
  mkdir(directory);
  cleanup = onCleanup(@() rmdir(directory, 's'));
  missing = [directory, '\VC\Tools\MSVC\0.0.0'];
  config = struct();
  config.PATH = [missing, '\bin'];
  config.LIB = [missing, '\ATLMFC\lib\x64;', missing, '\lib\x64'];
  config.LIBPATH = config.LIB;
  config.INCLUDE = [missing, '\include'];
  for name = {'VS150COMNTOOLS', 'VS160COMNTOOLS', 'VS170COMNTOOLS', 'VS180COMNTOOLS'}
    config.(name{1}) = missing;
  end
  config.COMPILER_CHOICE = 'msvc';
  jsonfile = [directory, '/compiler_', computer('arch'), '.json'];
  filewrite(jsonfile, jsonencode(config));
  script = [directory, '/configure.m'];
  filewrite(script, ['try, assert(contains(getenv(''LIB''), ''0.0.0'')); [s, m] = configuremsvc(); ', ...
    'assert(s, m); assert(~contains(getenv(''LIB''), ''0.0.0'')); exit(0); ', ...
    'catch e, disp(e.message); exit(1); end']);
  % The child process reads and writes only this configuration.
  names = [fieldnames(config)', {'NELSON_PREFERENCES_PATH'}];
  names = names(~ismember(names, {'PATH', 'COMPILER_CHOICE'}));
  restore = {};
  for name = names
    previous = getenv(name{1});
    variable = name{1};
    restore{end + 1} = onCleanup(@() setenv(variable, previous));
    setenv(variable, '');
  end
  setenv('NELSON_PREFERENCES_PATH', directory);
  executable = [modulepath('nelson', 'bin'), '/nelson-adv-cli.exe'];
  [status, output] = system(['"', executable, '" --quiet --no-ipc --no-user-startup -f "', script, '"'], 120);
  asserts.isequal(status, 0, output);
  saved = jsondecode(jsonfile, '-file');
  for name = {'PATH', 'LIB', 'INCLUDE'}
    value = saved.(name{1});
    asserts.istrue(contains(lower(value), '\vc\tools\msvc\'), name{1});
    asserts.istrue(all(cellfun(@isfolder, strsplit(value, ';'))), value);
  end
end
%=============================================================================
