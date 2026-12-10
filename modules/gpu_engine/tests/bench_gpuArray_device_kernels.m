%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Situational benchmark: device-resident kernels against the host in single
% precision, without the transfers: a memory bound addition, two reductions,
% the matrix product and a chain of element-wise operations (separate
% operators, then one fused arrayfun kernel). Each device timing ends with a
% one element read back, which waits for the queued device work.
% Performance only; correctness is in the tests.
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
runs = 3;
fprintf('%-18s %10s %14s %14s %10s\n', 'kernel', 'N', 'cpu', 'gpu', 'speedup');
% memory bound: one addition
for n = [1e6, 1e7]
  a = rand(n, 1, 'single');
  b = rand(n, 1, 'single');
  A = gpuArray(a);
  B = gpuArray(b);
  % warm-up (kernel compilation is cached on first use)
  C = A + B; w = gather(C(1));
  t_cpu = inf;
  t_gpu = inf;
  for r = 1:runs
    tic; c = a + b; t_cpu = min(t_cpu, toc());
    tic; C = A + B; w = gather(C(1)); t_gpu = min(t_gpu, toc());
  end
  fprintf('%-18s %10d %12.6fs %12.6fs %9.2fx\n', 'plus', n, t_cpu, t_gpu, t_cpu / t_gpu);
  clear A B C a b c
end
%=============================================================================
% reductions of a vector to a scalar
n = 1e7;
a = rand(n, 1, 'single');
A = gpuArray(a);
w = gather(sum(A));
w = gather(max(A));
t_cpu = inf;
t_gpu = inf;
for r = 1:runs
  tic; s = sum(a); t_cpu = min(t_cpu, toc());
  tic; w = gather(sum(A)); t_gpu = min(t_gpu, toc());
end
fprintf('%-18s %10d %12.6fs %12.6fs %9.2fx\n', 'sum', n, t_cpu, t_gpu, t_cpu / t_gpu);
t_cpu = inf;
t_gpu = inf;
for r = 1:runs
  tic; s = max(a); t_cpu = min(t_cpu, toc());
  tic; w = gather(max(A)); t_gpu = min(t_gpu, toc());
end
fprintf('%-18s %10d %12.6fs %12.6fs %9.2fx\n', 'max', n, t_cpu, t_gpu, t_cpu / t_gpu);
clear A a
%=============================================================================
% compute bound: matrix product
for n = [512, 1024, 2048]
  a = rand(n, n, 'single');
  b = rand(n, n, 'single');
  A = gpuArray(a);
  B = gpuArray(b);
  C = A * B; w = gather(C(1));
  t_cpu = inf;
  t_gpu = inf;
  for r = 1:runs
    tic; c = a * b; t_cpu = min(t_cpu, toc());
    tic; C = A * B; w = gather(C(1)); t_gpu = min(t_gpu, toc());
  end
  fprintf('%-18s %10d %12.6fs %12.6fs %9.2fx\n', 'mtimes', n, t_cpu, t_gpu, t_cpu / t_gpu);
  clear A B C a b c
end
%=============================================================================
% chain of 8 element-wise operations: one kernel per operator, then one fused kernel
n = 2048;
a = rand(n, n, 'single');
b = rand(n, n, 'single');
A = gpuArray(a);
B = gpuArray(b);
f = @(x, y) sqrt(x .^ 2 + y .^ 2) .* exp(-x) + sin(y);
C = sqrt(A .^ 2 + B .^ 2) .* exp(-A) + sin(B); w = gather(C(1));
C = arrayfun(f, A, B); w = gather(C(1));
t_cpu = inf;
t_ops = inf;
t_fused = inf;
for r = 1:runs
  tic; c = sqrt(a .^ 2 + b .^ 2) .* exp(-a) + sin(b); t_cpu = min(t_cpu, toc());
  tic; C = sqrt(A .^ 2 + B .^ 2) .* exp(-A) + sin(B); w = gather(C(1)); t_ops = min(t_ops, toc());
  tic; C = arrayfun(f, A, B); w = gather(C(1)); t_fused = min(t_fused, toc());
end
fprintf('%-18s %10d %12.6fs %12.6fs %9.2fx\n', 'chain operators', n * n, t_cpu, t_ops, t_cpu / t_ops);
fprintf('%-18s %10d %12.6fs %12.6fs %9.2fx\n', 'chain arrayfun', n * n, t_cpu, t_fused, t_cpu / t_fused);
%=============================================================================
