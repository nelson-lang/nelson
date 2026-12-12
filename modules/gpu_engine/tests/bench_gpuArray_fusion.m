%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Situational benchmark: element-by-element operations that wait for a consumer
% and run as one kernel ("fused") against the same operations run one by one,
% on the device. Each case is timed with the setting off, then on, and every
% device timing ends with wait(gpuDevice). Performance only; correctness is in
% the tests.
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
d = gpuDevice();
before = nelson.gpu.internal.debug('fusion', false);
runs = 5;
fprintf('%-34s %12s %12s %10s\n', 'case', 'one by one', 'fused', 'speedup');
%=============================================================================
% a chain of operations on a large array: memory traffic of every operation
for n = [1024, 2048, 4096]
  A = gpuArray(rand(n, n, 'single'));
  B = gpuArray(rand(n, n, 'single'));
  times = [inf, inf];
  for fusion = [false, true]
    nelson.gpu.internal.debug('fusion', fusion);
    R = sqrt(A .^ 2 + B .^ 2) .* exp(-A) + sin(B); wait(d);
    for r = 1:runs
      tic; R = sqrt(A .^ 2 + B .^ 2) .* exp(-A) + sin(B); wait(d);
      times(fusion + 1) = min(times(fusion + 1), toc());
    end
  end
  fprintf('%-34s %10.3f ms %10.3f ms %9.2fx\n', sprintf('8 operations, %d x %d', n, n), ...
    times(1) * 1e3, times(2) * 1e3, times(1) / times(2));
  clear A B R
end
%=============================================================================
% many small operations awaited once: the fixed cost of each operation
A = gpuArray(rand(256, 256, 'single'));
count = 200;
times = [inf, inf];
for fusion = [false, true]
  nelson.gpu.internal.debug('fusion', fusion);
  R = A; for k = 1:count, R = R * 0.999 + 0.001; end; wait(d);
  for r = 1:runs
    tic;
    R = A;
    for k = 1:count
      R = R * 0.999 + 0.001;
    end
    wait(d);
    times(fusion + 1) = min(times(fusion + 1), toc());
  end
end
fprintf('%-34s %10.3f ms %10.3f ms %9.2fx\n', '400 operations, 256 x 256', ...
  times(1) * 1e3, times(2) * 1e3, times(1) / times(2));
clear A R
%=============================================================================
% a short chain and its read back, on a small array: a call and its answer
A = gpuArray(single(linspace(0.1, 0.9, 64)));
count = 300;
times = [inf, inf];
for fusion = [false, true]
  nelson.gpu.internal.debug('fusion', fusion);
  w = gather(sqrt(A) .* A + 1);
  for r = 1:runs
    tic;
    for k = 1:count
      w = gather(sqrt(A) .* A + 1);
    end
    times(fusion + 1) = min(times(fusion + 1), toc() / count);
  end
end
fprintf('%-34s %10.3f us %10.3f us %9.2fx\n', '3 operations + read back, 64', ...
  times(1) * 1e6, times(2) * 1e6, times(1) / times(2));
clear A
%=============================================================================
% a threshold test on two arrays, then a count: a mask used once
for n = [1e6, 1e7]
  A = gpuArray(rand(n, 1, 'single'));
  B = gpuArray(rand(n, 1, 'single'));
  times = [inf, inf];
  for fusion = [false, true]
    nelson.gpu.internal.debug('fusion', fusion);
    s = gather(sum((A > 0.25) & (B < 0.75) & (A + B > 0.5)));
    for r = 1:runs
      tic; s = gather(sum((A > 0.25) & (B < 0.75) & (A + B > 0.5)));
      times(fusion + 1) = min(times(fusion + 1), toc());
    end
  end
  fprintf('%-34s %10.3f ms %10.3f ms %9.2fx\n', sprintf('mask of 3 tests, sum, %g', n), ...
    times(1) * 1e3, times(2) * 1e3, times(1) / times(2));
  clear A B
end
%=============================================================================
nelson.gpu.internal.debug('fusion', before);
%=============================================================================
