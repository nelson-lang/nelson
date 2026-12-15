%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--SEQUENTIAL TEST REQUIRED-->
% Cancellation uses the background pool when the parallel module is available.
if ~ismodule('parallel')
  return
end
previousThreads = maxNumCompThreads(2);
threadsCleanup = onCleanup(@() maxNumCompThreads(previousThreads)); %#ok<NLS0004>
pool = backgroundPool();
first = parfeval(pool, @nelson.introspection.astparse, 1, 'a = 1;', 'Source', 'text');
second = parfeval(pool, @nelson.introspection.astparse, 1, 'function y = broken(', 'Source', 'text');
third = parfeval(pool, @nelson.introspection.astparse, 1, 'b = 2;', 'Source', 'text');
firstTree = fetchOutputs(first);
secondTree = fetchOutputs(second);
thirdTree = fetchOutputs(third);
assert_istrue(firstTree.complete);
assert_istrue(~secondTree.complete);
assert_istrue(thirdTree.complete);
source = repmat(['x = 1;' char(10)], 1, 50000);
future = parfeval(pool, @nelson.introspection.astparse, 1, source, 'Source', 'text');
timer = tic;
while strcmp(future.State, 'queued') && toc(timer) < 20
  pause(0.01);
end
assert_isequal(future.State, 'running');
pause(0.05);
cancel(future);
wait(future, 'finished', 20);
assert_isequal(future.State, 'finished');
assert_istrue(~isempty(future.Error));
tree = nelson.introspection.astparse('x = 1;', 'Source', 'text');
assert_istrue(tree.complete);
clear threadsCleanup
