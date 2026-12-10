%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Situational benchmark: Monte-Carlo pricing of an arithmetic average (Asian)
% call option, 1e6 paths and 50 time steps in single precision: normal random
% numbers drawn on the device, then element-wise updates and a final mean. The
% device variant runs twice: the first pass compiles its kernels. A one element
% read back ends each device timing and waits for the queued work.
% Performance only; correctness is in the tests.
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
n = 1e6;
steps = 50;
spot = single(100);
strike = single(95);
rate = single(0.05);
sigma = single(0.2);
dt = single(1 / steps);
drift = (rate - 0.5 * sigma ^ 2) * dt;
diffusion = sigma * sqrt(dt);
%=============================================================================
tic;
s = spot * ones(n, 1, 'single');
acc = zeros(n, 1, 'single');
for k = 1:steps
  s = s .* exp(drift + diffusion * randn(n, 1, 'single'));
  acc = acc + s;
end
price_cpu = exp(-rate) * mean(max(acc / steps - strike, 0));
t_cpu = toc;
%=============================================================================
t_gpu = zeros(1, 2);
for pass = 1:2
  tic;
  S = spot * ones(n, 1, 'gpuArray');
  ACC = zeros(n, 1, 'gpuArray');
  for k = 1:steps
    S = S .* exp(drift + diffusion * randn(n, 1, 'gpuArray'));
    ACC = ACC + S;
  end
  price_gpu = gather(exp(-rate) * mean(max(ACC / steps - strike, 0)));
  t_gpu(pass) = toc;
end
%=============================================================================
fprintf('%10s %14s %14s %14s %10s\n', 'paths', 'cpu', 'gpu first', 'gpu next', 'speedup');
fprintf('%10d %12.6fs %12.6fs %12.6fs %9.2fx\n', n, t_cpu, t_gpu(1), t_gpu(2), t_cpu / t_gpu(2));
fprintf('price: cpu %0.4f, gpu %0.4f\n', price_cpu, price_gpu);
%=============================================================================
