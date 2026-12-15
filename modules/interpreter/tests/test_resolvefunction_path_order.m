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
pathA = tempname();
pathB = tempname();
mkdir(pathA);
mkdir(pathB);
cleanupA = onCleanup(@() rmdir(pathA, 's')); %#ok<NLS0004>
cleanupB = onCleanup(@() rmdir(pathB, 's')); %#ok<NLS0004>
filewrite(fullfile(pathA, 'resolvefunction_path_target.m'), ...
  ["function y = resolvefunction_path_target()"; ...
   "  y = 'first';"; ...
   "end"]);
filewrite(fullfile(pathB, 'resolvefunction_path_target.m'), ...
  ["function y = resolvefunction_path_target()"; ...
   "  y = 'second';"; ...
   "end"]);
source = 'y = resolvefunction_path_target();';
astBeforePathChange = nelson.introspection.astparse(source, 'Source', 'text', 'Format', 'json');
addpath(pathA, '-begin');
addpath(pathB, '-end');
first = nelson.introspection.resolvefunction('resolvefunction_path_target', 'Trace', true);
assert_isequal(first.Status, 'resolved');
assert_istrue(contains(first.FullPath, pathA) || contains(first.FullPath, pathB));
assert_isequal(numel(first.Candidates), 2);
assert_isequal(first.Trace(1).Outcome, 'selected');
assert_isequal(first.Trace(2).Outcome, 'rejected');
assert_istrue(~isempty(first.Trace(2).Reason));
rmpath(pathA);
rmpath(pathB);
addpath(pathB, '-begin');
addpath(pathA, '-end');
second = nelson.introspection.resolvefunction('resolvefunction_path_target', 'Trace', true);
assert_isequal(second.Status, 'resolved');
assert_istrue(contains(second.FullPath, pathA) || contains(second.FullPath, pathB));
assert_istrue(~strcmp(first.FullPath, second.FullPath));
astAfterPathChange = nelson.introspection.astparse(source, 'Source', 'text', 'Format', 'json');
assert_isequal(astAfterPathChange, astBeforePathChange);
rmpath(pathA);
rmpath(pathB);
