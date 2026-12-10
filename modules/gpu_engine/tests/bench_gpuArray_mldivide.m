%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Situational benchmark: dense linear solve A \ b on the device against the
% host, in single precision, on diagonally dominant systems. The operands stay
% on the device; each device timing ends with a one element read back, which
% waits for the queued device work. Performance only; correctness is in the tests.
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
sizes = [512, 1024, 2048];
runs = 3;
fprintf('%8s %14s %14s %10s\n', 'N', 'cpu', 'gpu', 'speedup');
for n = sizes
  a = rand(n, n, 'single') + n * eye(n, 'single');
  b = rand(n, 1, 'single');
  A = gpuArray(a);
  B = gpuArray(b);
  % warm-up (kernel compilation is cached on first use)
  X = A \ B; w = gather(X(1));
  t_cpu = inf;
  t_gpu = inf;
  for r = 1:runs
    tic; x = a \ b; t_cpu = min(t_cpu, toc());
    tic; X = A \ B; w = gather(X(1)); t_gpu = min(t_gpu, toc());
  end
  fprintf('%8d %12.6fs %12.6fs %9.2fx\n', n, t_cpu, t_gpu, t_cpu / t_gpu);
  clear A B X a b x
end
%=============================================================================
