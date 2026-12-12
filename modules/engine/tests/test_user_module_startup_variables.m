%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--WEIGHT 8-->
%=============================================================================
% A variable set by the startup of a user module does not stay in the workspace:
% a module that assigns 'message' would hide the message class.
modulesRoot = [tempdir(), 'test_user_module_startup_variables_', createGUID(), '/'];
moduleRoot = [modulesRoot, 'leaking_module/1.0.0/'];
mkdir(moduleRoot);
previousModulesPath = getenv('NELSON_EXTERNAL_MODULES_PATH');
cleanupModules = onCleanup(@() rmdir(modulesRoot, 's'));
cleanupPath = onCleanup(@() setenv('NELSON_EXTERNAL_MODULES_PATH', previousModulesPath));
filewrite([moduleRoot, 'loader.m'], ['message = ''hidden'';', newline, 'leaked = 1;', newline]);
modulesInfo.leaking_module.path = moduleRoot;
modulesInfo.leaking_module.load = true;
modulesInfo.leaking_module.version = '1.0.0';
filewrite([modulesRoot, 'modules.json'], jsonprettyprint(jsonencode(modulesInfo)));
setenv('NELSON_EXTERNAL_MODULES_PATH', modulesRoot);
%=============================================================================
nelson_cli = [modulepath('nelson', 'bin'), '/nelson-cli'];
probe = 'fprintf(''[%d %s]'', numel(who()), class(message(''Nelson:engine:moduleAlreadyLoaded''))); exit';
command = ['"', replace(nelson_cli, '"', '\"'), '" --quiet --no-ipc --no-user-startup -e "', probe, '"'];
[status, output] = system(command, 60);
assert_isequal(status, 0);
assert_istrue(contains(output, '[0 message]'), output);
%=============================================================================
