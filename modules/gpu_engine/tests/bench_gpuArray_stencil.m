%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Situational benchmark: stencil operations, with Conway's game of life on a
% 1024 x 1024 grid, 50 generations, on the device against the host:
%   - indexing : the 8 neighbours read with shifted index vectors (torus)
%   - conv2    : the neighbours counted with a 3x3 convolution
% The grid stays on the device; a one element read back ends each device
% timing and waits for the queued work. Each device variant runs twice: the
% first pass compiles its kernels. Performance only; correctness is in the tests.
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
n = 1024;
generations = 50;
grid0 = rand(n, n) > 0.75;
up = [n, 1:n - 1];
down = [2:n, 1];
fprintf('%-10s %14s %14s %14s %10s\n', 'variant', 'cpu', 'gpu first', 'gpu next', 'speedup');
%=============================================================================
g = grid0;
tic;
for k = 1:generations
  nb = g(up, :) + g(down, :) + g(:, up) + g(:, down) ...
    + g(up, up) + g(up, down) + g(down, up) + g(down, down);
  g = (g & (nb == 2)) | (nb == 3);
end
t_cpu = toc;
t_gpu = zeros(1, 2);
for pass = 1:2
  G = gpuArray(grid0);
  tic;
  for k = 1:generations
    NB = G(up, :) + G(down, :) + G(:, up) + G(:, down) ...
      + G(up, up) + G(up, down) + G(down, up) + G(down, down);
    G = (G & (NB == 2)) | (NB == 3);
  end
  w = gather(G(1));
  t_gpu(pass) = toc;
end
fprintf('%-10s %12.6fs %12.6fs %12.6fs %9.2fx\n', 'indexing', t_cpu, t_gpu(1), t_gpu(2), t_cpu / t_gpu(2));
%=============================================================================
stencil = ones(3, 3, 'single');
g = single(grid0);
tic;
for k = 1:generations
  nb = conv2(g, stencil, 'same') - g;
  g = single(((g > 0) & (nb == 2)) | (nb == 3));
end
t_cpu = toc;
STENCIL = gpuArray(stencil);
t_gpu = zeros(1, 2);
for pass = 1:2
  G = gpuArray(single(grid0));
  tic;
  for k = 1:generations
    NB = conv2(G, STENCIL, 'same') - G;
    G = single(((G > 0) & (NB == 2)) | (NB == 3));
  end
  w = gather(G(1));
  t_gpu(pass) = toc;
end
fprintf('%-10s %12.6fs %12.6fs %12.6fs %9.2fx\n', 'conv2', t_cpu, t_gpu(1), t_gpu(2), t_cpu / t_gpu(2));
%=============================================================================
