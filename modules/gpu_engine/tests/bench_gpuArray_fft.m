%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Situational benchmark: FFT on the device against the host in single
% precision: 1-D transforms of long vectors, then the far field diffraction
% pattern of a double slit (2-D transform, fftshift, squared magnitude). The
% operands stay on the device; each device timing ends with a one element read
% back, which waits for the queued device work.
% Performance only; correctness is in the tests.
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
runs = 3;
fprintf('%-12s %10s %14s %14s %10s\n', 'transform', 'N', 'cpu', 'gpu', 'speedup');
for n = [2 ^ 20, 2 ^ 22]
  a = rand(n, 1, 'single');
  A = gpuArray(a);
  % warm-up (kernel compilation is cached on first use)
  Y = fft(A); w = gather(Y(1));
  t_cpu = inf;
  t_gpu = inf;
  for r = 1:runs
    tic; y = fft(a); t_cpu = min(t_cpu, toc());
    tic; Y = fft(A); w = gather(Y(1)); t_gpu = min(t_gpu, toc());
  end
  fprintf('%-12s %10d %12.6fs %12.6fs %9.2fx\n', 'fft', n, t_cpu, t_gpu, t_cpu / t_gpu);
  clear A Y a y
end
%=============================================================================
for n = [1024, 2048]
  [xg, yg] = meshgrid(single(linspace(-1, 1, n)));
  aperture = single((abs(abs(xg) - 0.05) < 0.01) & (abs(yg) < 0.3));
  APERTURE = gpuArray(aperture);
  P = abs(fftshift(fft2(APERTURE))) .^ 2; w = gather(P(1));
  t_cpu = inf;
  t_gpu = inf;
  for r = 1:runs
    tic; p = abs(fftshift(fft2(aperture))) .^ 2; t_cpu = min(t_cpu, toc());
    tic; P = abs(fftshift(fft2(APERTURE))) .^ 2; w = gather(P(1)); t_gpu = min(t_gpu, toc());
  end
  fprintf('%-12s %10d %12.6fs %12.6fs %9.2fx\n', 'diffraction', n, t_cpu, t_gpu, t_cpu / t_gpu);
  clear APERTURE P aperture p xg yg
end
%=============================================================================
