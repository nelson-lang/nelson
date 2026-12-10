%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Situational benchmark: operations applied to many small matrices stored as the
% pages of a 3-D array: the product, the inverse and the solution of a small
% linear system for each page. Each device timing ends with wait(gpuDevice).
% Performance only; correctness is in the tests.
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
d = gpuDevice();
fprintf('%-14s %8s %14s %14s %10s\n', 'function', 'pages', 'cpu', 'gpu', 'speedup');
%=============================================================================
pages = 10000;
a = rand(4, 4, pages, 'single') + 4 * repmat(eye(4, 'single'), [1 1 pages]);
A = gpuArray(a);
R = pagemtimes(A, A); wait(d);
t_cpu = inf;
t_gpu = inf;
for r = 1:3
  tic; c = pagemtimes(a, a); t_cpu = min(t_cpu, toc());
  tic; R = pagemtimes(A, A); wait(d); t_gpu = min(t_gpu, toc());
end
fprintf('%-14s %8d %12.6fs %12.6fs %9.2fx\n', 'pagemtimes', pages, t_cpu, t_gpu, t_cpu / t_gpu);
clear R c a A
%=============================================================================
% the inverse and the solution of a small system: one device thread per page
pages = 10000;
a = rand(4, 4, pages, 'single') + 4 * repmat(eye(4, 'single'), [1 1 pages]);
b = rand(4, 2, pages, 'single');
A = gpuArray(a);
Bm = gpuArray(b);
R = pageinv(A(:, :, 1:4)); wait(d);
R = pagemldivide(A(:, :, 1:4), Bm(:, :, 1:4)); wait(d);
t_cpu = inf;
t_gpu = inf;
for r = 1:3
  tic; c = pageinv(a); t_cpu = min(t_cpu, toc());
  tic; R = pageinv(A); wait(d); t_gpu = min(t_gpu, toc());
end
fprintf('%-14s %8d %12.6fs %12.6fs %9.2fx\n', 'pageinv', pages, t_cpu, t_gpu, t_cpu / t_gpu);
t_cpu = inf;
t_gpu = inf;
for r = 1:3
  tic; c = pagemldivide(a, b); t_cpu = min(t_cpu, toc());
  tic; R = pagemldivide(A, Bm); wait(d); t_gpu = min(t_gpu, toc());
end
fprintf('%-14s %8d %12.6fs %12.6fs %9.2fx\n', 'pagemldivide', pages, t_cpu, t_gpu, t_cpu / t_gpu);
clear R c a b A Bm
%=============================================================================
