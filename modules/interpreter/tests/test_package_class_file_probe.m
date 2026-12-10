%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--REUSE PROCESS-->
directory = tempname();
mkdir(directory);
cleanup = onCleanup(@() rmdir(directory, 's'));
previousPath = path();
restore = onCleanup(@() path(previousPath));
packageFolder = fullfile(directory, '+nc_probe_pkg');
mkdir(packageFolder);
addpath(directory);
%=============================================================================
% A class file written after a failed lookup is found without rehash.
threw = false;
try
  eval('obj = nc_probe_pkg.LateClass();');
catch
  threw = true;
end
asserts.istrue(threw);
filewrite(fullfile(packageFolder, 'LateClass.m'), {'classdef LateClass', 'properties', 'Value = 5', 'end', 'end'});
eval('obj = nc_probe_pkg.LateClass();');
asserts.isequal(obj.Value, 5);
%=============================================================================
% A frozen directory is read again by rehash.
frozenDirectory = fullfile(directory, 'frozen');
mkdir(fullfile(frozenDirectory, '+nc_probe_frozen'));
addpath(frozenDirectory, '-frozen');
lateClass = {'classdef Late', 'properties', 'Value = 9', 'end', 'end'};
filewrite(fullfile(frozenDirectory, '+nc_probe_frozen', 'Late.m'), lateClass);
rehash();
eval('obj = nc_probe_frozen.Late();');
asserts.isequal(obj.Value, 9);
%=============================================================================
% A dotted builtin still resolves next to a package folder of the same name.
mkdir(fullfile(directory, '+crypto'));
rehash();
eval('bytes = crypto.random(4);');
asserts.isequal(size(bytes), [1 4]);
%=============================================================================
clear restore;
clear cleanup;
%=============================================================================
