%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Situational benchmark: the Mandelbrot set on a 1000 x 1000 grid, 100
% iterations, in single precision, vectorized over the whole grid:
%   - cpu          : complex arithmetic on the host
%   - gpu complex  : the same code on a complex gpuArray (5 kernels per iteration)
%   - gpu real     : real and imaginary parts as two gpuArray (11 kernels per iteration)
%   - gpu arrayfun : real arithmetic, 3 fused kernels per iteration
% Each device variant runs twice: the first pass compiles its kernels. A one
% element read back ends each device timing and waits for the queued work.
% Performance only; correctness is in the tests.
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
n = 1000;
maxIterations = 100;
[x0, y0] = meshgrid(single(linspace(-2, 0.5, n)), single(linspace(-1.25, 1.25, n)));
X0 = gpuArray(x0);
Y0 = gpuArray(y0);
%=============================================================================
tic;
z0 = complex(x0, y0);
z = z0;
count = ones(n, n, 'single');
for k = 1:maxIterations
  z = z .* z + z0;
  count = count + (abs(z) <= 2);
end
count = log(count);
t_cpu = toc;
%=============================================================================
t_complex = zeros(1, 2);
for pass = 1:2
  tic;
  Z0 = complex(X0, Y0);
  Z = Z0;
  COUNT = ones(n, n, 'gpuArray');
  for k = 1:maxIterations
    Z = Z .* Z + Z0;
    COUNT = COUNT + (abs(Z) <= 2);
  end
  COUNT = log(COUNT);
  w = gather(COUNT(1));
  t_complex(pass) = toc;
end
clear Z Z0
%=============================================================================
t_real = zeros(1, 2);
for pass = 1:2
  tic;
  ZR = X0;
  ZI = Y0;
  COUNT = ones(n, n, 'gpuArray');
  for k = 1:maxIterations
    T = ZR .* ZR - ZI .* ZI + X0;
    ZI = 2 * ZR .* ZI + Y0;
    ZR = T;
    COUNT = COUNT + ((ZR .* ZR + ZI .* ZI) <= 4);
  end
  COUNT = log(COUNT);
  w = gather(COUNT(1));
  t_real(pass) = toc;
end
%=============================================================================
stepReal = @(zr, zi, cr) zr .* zr - zi .* zi + cr;
stepImag = @(zr, zi, ci) 2 .* zr .* zi + ci;
stepCount = @(c, zr, zi) c + ((zr .* zr + zi .* zi) <= 4);
t_fused = zeros(1, 2);
for pass = 1:2
  tic;
  ZR = X0;
  ZI = Y0;
  COUNT = ones(n, n, 'gpuArray');
  for k = 1:maxIterations
    T = arrayfun(stepReal, ZR, ZI, X0);
    ZI = arrayfun(stepImag, ZR, ZI, Y0);
    ZR = T;
    COUNT = arrayfun(stepCount, COUNT, ZR, ZI);
  end
  COUNT = log(COUNT);
  w = gather(COUNT(1));
  t_fused(pass) = toc;
end
%=============================================================================
fprintf('%-14s %14s %14s %10s\n', 'variant', 'first pass', 'next pass', 'speedup');
fprintf('%-14s %14s %12.6fs %10s\n', 'cpu', '', t_cpu, '');
fprintf('%-14s %12.6fs %12.6fs %9.2fx\n', 'gpu complex', t_complex(1), t_complex(2), t_cpu / t_complex(2));
fprintf('%-14s %12.6fs %12.6fs %9.2fx\n', 'gpu real', t_real(1), t_real(2), t_cpu / t_real(2));
fprintf('%-14s %12.6fs %12.6fs %9.2fx\n', 'gpu arrayfun', t_fused(1), t_fused(2), t_cpu / t_fused(2));
%=============================================================================
