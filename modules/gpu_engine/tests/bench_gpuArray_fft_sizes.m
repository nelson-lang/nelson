%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Situational benchmark: FFT lengths that are not a power of two (1e6 = 2^6 5^6,
% a prime, 1920 x 1080), a batch of short transforms along the columns, and a
% real signal against the same signal as complex data. Single precision, data
% resident on the device. Each device timing ends with wait(gpuDevice).
% Performance only; correctness is in the tests.
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
d = gpuDevice();
runs = 3;
fprintf('%-34s %14s %14s %10s\n', 'transform', 'cpu', 'gpu', 'speedup');
%=============================================================================
cases = { ...
  'fft, length 2^20', @(x) fft(x), rand(2^20, 1, 'single'); ...
  'fft, length 1e6', @(x) fft(x), rand(1e6, 1, 'single'); ...
  'fft, length 1048573 (prime)', @(x) fft(x), rand(1048573, 1, 'single'); ...
  'fft, 1000 columns of 10007', @(x) fft(x), rand(10007, 1000, 'single'); ...
  'fft2, 1920 x 1080', @(x) fft2(x), rand(1920, 1080, 'single'); ...
  'fft2, 2048 x 2048', @(x) fft2(x), rand(2048, 2048, 'single'); ...
  'fft, 2^22 real input', @(x) fft(x), rand(2^22, 1, 'single'); ...
  'fft, 2^22 complex input', @(x) fft(x), complex(rand(2^22, 1, 'single'), rand(2^22, 1, 'single'))};
for k = 1:size(cases, 1)
  f = cases{k, 2};
  a = cases{k, 3};
  A = gpuArray(a);
  R = f(A); wait(d);
  t_cpu = inf;
  t_gpu = inf;
  for r = 1:runs
    tic; c = f(a); t_cpu = min(t_cpu, toc());
    tic; R = f(A); wait(d); t_gpu = min(t_gpu, toc());
  end
  fprintf('%-34s %12.6fs %12.6fs %9.2fx\n', cases{k, 1}, t_cpu, t_gpu, t_cpu / t_gpu);
  clear R c a A
end
%=============================================================================
