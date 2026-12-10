%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Situational benchmark: indexed assignment on a device array inside a loop, the
% pattern of an iterative solver or a time-stepping code. One scalar into a
% vector, one column into a matrix, then a masked assignment of a whole array.
% Each device timing ends with wait(gpuDevice). Performance only; correctness
% is in the tests.
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
d = gpuDevice();
runs = 3;
fprintf('%-26s %10s %14s %14s %10s\n', 'assignment', 'count', 'cpu', 'gpu', 'speedup');
%=============================================================================
% one scalar into a 1e6 element vector
n = 1e6;
count = 200;
a = rand(n, 1, 'single');
A = gpuArray(a);
A(1) = 0; wait(d);
t_cpu = inf;
t_gpu = inf;
for r = 1:runs
  tic;
  for k = 1:count
    a(k) = k;
  end
  t_cpu = min(t_cpu, toc());
  tic;
  for k = 1:count
    A(k) = k;
  end
  wait(d);
  t_gpu = min(t_gpu, toc());
end
fprintf('%-26s %10d %12.6fs %12.6fs %9.2fx\n', 'A(k) = scalar', count, t_cpu, t_gpu, t_cpu / t_gpu);
clear a A
%=============================================================================
% one column into a 1024 x 1024 matrix
n = 1024;
count = 100;
a = zeros(n, n, 'single');
A = gpuArray(a);
col = rand(n, 1, 'single');
COL = gpuArray(col);
A(:, 1) = COL; wait(d);
t_cpu = inf;
t_gpu = inf;
for r = 1:runs
  tic;
  for k = 1:count
    a(:, k) = col;
  end
  t_cpu = min(t_cpu, toc());
  tic;
  for k = 1:count
    A(:, k) = COL;
  end
  wait(d);
  t_gpu = min(t_gpu, toc());
end
fprintf('%-26s %10d %12.6fs %12.6fs %9.2fx\n', 'A(:, k) = column', count, t_cpu, t_gpu, t_cpu / t_gpu);
clear a A col COL
%=============================================================================
% masked assignment of a 1e7 element vector
n = 1e7;
a = rand(n, 1, 'single');
A = gpuArray(a);
B = A; B(B > 0.5) = 0; wait(d);
t_cpu = inf;
t_gpu = inf;
for r = 1:runs
  b = a;
  tic; b(b > 0.5) = 0; t_cpu = min(t_cpu, toc());
  B = A;
  tic; B(B > 0.5) = 0; wait(d); t_gpu = min(t_gpu, toc());
end
fprintf('%-26s %10d %12.6fs %12.6fs %9.2fx\n', 'A(A > 0.5) = 0', 1, t_cpu, t_gpu, t_cpu / t_gpu);
clear a A b B
%=============================================================================
