%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Situational benchmark: element-wise functions whose result may leave the real
% domain (sqrt, log, asin, acos) against ones that cannot (exp, abs, sin). The
% first group has to know, before it can return, whether any element left the
% domain. Measured on tiny arrays, where the fixed cost of a call dominates, then
% on 4096 x 4096 elements. Each device call is awaited with wait(gpuDevice), so the
% time is the one of a call and of the work it asks for.
% Performance only; correctness is in the tests.
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
d = gpuDevice();
names = {'exp', 'abs', 'sin', 'sqrt', 'log', 'asin', 'acos'};
%=============================================================================
count = 200;
a = single(linspace(0.1, 0.9, 16));
A = gpuArray(a);
fprintf('%-8s %12s %12s   (16 elements, per call)\n', 'function', 'cpu', 'gpu');
for f = 1:numel(names)
  fun = str2func(names{f});
  R = fun(A); wait(d);
  tic;
  for k = 1:count
    c = fun(a);
  end
  t_cpu = toc();
  tic;
  for k = 1:count
    R = fun(A);
    wait(d);
  end
  t_gpu = toc();
  fprintf('%-8s %10.3f us %10.3f us\n', names{f}, t_cpu / count * 1e6, t_gpu / count * 1e6);
end
clear a A R c
%=============================================================================
runs = 3;
a = rand(4096, 4096, 'single');
A = gpuArray(a);
fprintf('%-8s %12s %12s %10s   (4096 x 4096)\n', 'function', 'cpu', 'gpu', 'speedup');
for f = 1:numel(names)
  fun = str2func(names{f});
  R = fun(A); wait(d);
  t_cpu = inf;
  t_gpu = inf;
  for r = 1:runs
    tic; c = fun(a); t_cpu = min(t_cpu, toc());
    tic; R = fun(A); wait(d); t_gpu = min(t_gpu, toc());
  end
  fprintf('%-8s %10.6fs %10.6fs %9.2fx\n', names{f}, t_cpu, t_gpu, t_cpu / t_gpu);
  clear R c
end
%=============================================================================
