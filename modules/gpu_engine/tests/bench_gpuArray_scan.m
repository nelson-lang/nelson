%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Situational benchmark: device-resident cumulative functions against the host
% in single precision, along the columns of a square matrix and along a long
% vector. Each device timing ends with wait(gpuDevice). Performance only;
% correctness is in the tests.
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
d = gpuDevice();
runs = 3;
fprintf('%-10s %-12s %14s %14s %10s\n', 'function', 'shape', 'cpu', 'gpu', 'speedup');
shapes = {[2048, 2048], [4096, 4096], [1e7, 1]};
names = {'cumsum', 'cumprod', 'cummax', 'cummin'};
for s = 1:numel(shapes)
  shape = shapes{s};
  a = 1 + 1e-6 * rand(shape(1), shape(2), 'single');
  A = gpuArray(a);
  for f = 1:numel(names)
    fun = str2func(names{f});
    R = fun(A); wait(d);
    t_cpu = inf;
    t_gpu = inf;
    for r = 1:runs
      tic; c = fun(a); t_cpu = min(t_cpu, toc());
      tic; R = fun(A); wait(d); t_gpu = min(t_gpu, toc());
    end
    fprintf('%-10s %-12s %12.6fs %12.6fs %9.2fx\n', names{f}, ...
      sprintf('%dx%d', shape(1), shape(2)), t_cpu, t_gpu, t_cpu / t_gpu);
    clear R c
  end
  clear a A
end
%=============================================================================
