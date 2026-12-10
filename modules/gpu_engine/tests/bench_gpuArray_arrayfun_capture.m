%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Situational benchmark: arrayfun with a scalar captured by the anonymous
% function. The captured value changes at every call (a parameter sweep), then
% stays the same. A kernel that embeds the value has to be compiled again each
% time it changes. Each device timing ends with wait(gpuDevice).
% Performance only; correctness is in the tests.
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
d = gpuDevice();
n = 1024;
count = 12;
a = rand(n, n, 'single');
A = gpuArray(a);
% warm-up: the first call of the session compiles the common kernels
c = single(0.5);
R = arrayfun(@(x) x * c + 1, A); wait(d);
%=============================================================================
tic;
for k = 1:count
  c = single(k);
  R = arrayfun(@(x) x * c + 1, A);
  wait(d);
end
t_changing = toc();
%=============================================================================
c = single(2);
tic;
for k = 1:count
  R = arrayfun(@(x) x * c + 1, A);
  wait(d);
end
t_same = toc();
%=============================================================================
tic;
for k = 1:count
  c = single(k);
  r = a * c + 1;
end
t_cpu = toc();
fprintf('%-34s %10.3f ms per call\n', 'captured value changes every call', t_changing / count * 1e3);
fprintf('%-34s %10.3f ms per call\n', 'captured value never changes', t_same / count * 1e3);
fprintf('%-34s %10.3f ms per call\n', 'host', t_cpu / count * 1e3);
%=============================================================================
