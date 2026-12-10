%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Situational benchmark: image sharpening (unsharp mask with a 5x5 gaussian
% blur, one conv2 and three element-wise operations) on the device against the
% host, in single precision. The image stays on the device; each device timing
% ends with a one element read back, which waits for the queued device work.
% Performance only; correctness is in the tests.
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
sizes = [1024, 2048];
runs = 3;
[kx, ky] = meshgrid(single(-2:2));
kernel = exp(-(kx .^ 2 + ky .^ 2) / 2);
kernel = kernel / sum(kernel(:));
KERNEL = gpuArray(kernel);
fprintf('%8s %14s %14s %10s\n', 'N', 'cpu', 'gpu', 'speedup');
for n = sizes
  im = rand(n, n, 'single');
  IM = gpuArray(im);
  % warm-up (kernel compilation is cached on first use)
  S = IM + 1.5 * (IM - conv2(IM, KERNEL, 'same')); w = gather(S(1));
  t_cpu = inf;
  t_gpu = inf;
  for r = 1:runs
    tic; s = im + 1.5 * (im - conv2(im, kernel, 'same')); t_cpu = min(t_cpu, toc());
    tic; S = IM + 1.5 * (IM - conv2(IM, KERNEL, 'same')); w = gather(S(1)); t_gpu = min(t_gpu, toc());
  end
  fprintf('%8d %12.6fs %12.6fs %9.2fx\n', n, t_cpu, t_gpu, t_cpu / t_gpu);
  clear IM S im s
end
%=============================================================================
