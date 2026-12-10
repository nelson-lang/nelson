%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
a = gpuArray(single(rand(256)));
t = gputimeit(@() a * a);
assert_istrue(isa(t, 'double'));
assert_istrue(isscalar(t) && t > 0 && isfinite(t));
%=============================================================================
% explicit output count
t = gputimeit(@() sum(a(:)), 1);
assert_istrue(t > 0);
t = gputimeit(@() max(a(:)), 0);
assert_istrue(t > 0);
t = gputimeit(@() size(a), 2);
assert_istrue(t >= 0);
%=============================================================================
% a function without output
t = gputimeit(@() disp(''));
assert_istrue(t >= 0);
%=============================================================================
% the clock stops when the device is done: a heavy product is not timed as a launch
b = gpuArray(single(rand(1024)));
% the first large product of a session chooses the kernel of this device: not timed here
c = b * b;
wait(gpuDevice);
tQueued = tic;
c = b * b * b * b;
queued = toc(tQueued);
wait(gpuDevice);
tDone = gputimeit(@() b * b * b * b);
assert_istrue(tDone > 0);
assert_istrue(tDone >= queued * 0.5);
%=============================================================================
assert_checkerror('gputimeit(3)', _('First argument must be a function handle that takes no input argument.'));
assert_checkerror('gputimeit(@() a, -1)', _('Second argument must be a non-negative integer.'));
assert_checkerror('gputimeit()', _('Not enough input arguments.'));
%=============================================================================
