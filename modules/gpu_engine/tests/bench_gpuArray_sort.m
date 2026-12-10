%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Situational benchmark: sort of a vector on the device against the host in
% single precision. The vector stays on the device; each device timing ends
% with a one element read back, which waits for the queued device work.
% Performance only; correctness is in the tests.
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
sizes = [2 ^ 16, 2 ^ 18, 2 ^ 20];
runs = 3;
fprintf('%10s %14s %14s %10s\n', 'N', 'cpu', 'gpu', 'speedup');
for n = sizes
  a = rand(n, 1, 'single');
  A = gpuArray(a);
  % warm-up (kernel compilation is cached on first use)
  S = sort(A); w = gather(S(1));
  t_cpu = inf;
  t_gpu = inf;
  for r = 1:runs
    tic; s = sort(a); t_cpu = min(t_cpu, toc());
    tic; S = sort(A); w = gather(S(1)); t_gpu = min(t_gpu, toc());
  end
  fprintf('%10d %12.6fs %12.6fs %9.2fx\n', n, t_cpu, t_gpu, t_cpu / t_gpu);
  clear A S a s
end
%=============================================================================
