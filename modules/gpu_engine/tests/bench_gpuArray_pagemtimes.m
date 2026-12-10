%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Situational benchmark: many small matrix problems, with the page-wise
% product of stacks of 4x4 matrices in single precision, on the device against
% the host. The stacks stay on the device; a one element read back ends each
% device timing and waits for the queued work.
% Performance only; correctness is in the tests.
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
sizes = [1000, 10000];
% warm-up (kernel compilation is cached on first use)
W = gpuArray(rand(4, 4, 8, 'single'));
Z = pagemtimes(W, W); w = gather(Z(1));
fprintf('%10s %14s %14s %14s %10s\n', 'pages', 'cpu', 'gpu', 'gpu per page', 'speedup');
for n = sizes
  a = rand(4, 4, n, 'single');
  b = rand(4, 4, n, 'single');
  A = gpuArray(a);
  B = gpuArray(b);
  tic; z = pagemtimes(a, b); t_cpu = toc;
  tic; Z = pagemtimes(A, B); w = gather(Z(1)); t_gpu = toc;
  fprintf('%10d %12.6fs %12.6fs %12.3fus %9.4fx\n', n, t_cpu, t_gpu, t_gpu / n * 1e6, t_cpu / t_gpu);
  clear A B Z a b z
end
%=============================================================================
