%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Situational benchmark: second level of fusion, each case run without fusion, at level 1 and at
% level 2 (switched with nelson.gpu.internal.debug). Each case is timed on
% the device: reductions that read a waiting expression, transposes and ranges read where they
% are used, random numbers drawn where they are used, and A(mask) = scalar. Every timing ends
% with a one element read back, which waits for the queued work; the best of 5 runs is kept.
% Performance only; correctness is in the tests.
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
runs = 5;
n = 4096;
A = rand(n, n, 'gpuArray');
B = rand(n, n, 'gpuArray');
v = rand(1e7, 1, 'gpuArray');
w = rand(1e7, 1, 'gpuArray');
previousFusion = nelson.gpu.internal.debug('fusion', false);
previousFusion2 = nelson.gpu.internal.debug('fusion2', false);
for level = 0:2
  nelson.gpu.internal.debug('fusion', level >= 1);
  nelson.gpu.internal.debug('fusion2', level >= 2);
  fprintf('\nfusion level %d\n', level);
  fprintf('%-34s %12s\n', 'case', 'time');
  t = inf;
  for r = 1:runs
    tic;
    s = gather(sum(v .* w));
    t = min(t, toc());
  end
  fprintf('%-34s %10.3f ms\n', 'sum(v .* w), 1e7', 1e3 * t);
%=============================================================================
  t = inf;
  for r = 1:runs
    tic;
    s = gather(max(sqrt(v) .* w + 1));
    t = min(t, toc());
  end
  fprintf('%-34s %10.3f ms\n', 'max(sqrt(v) .* w + 1), 1e7', 1e3 * t);
%=============================================================================
  t = inf;
  for r = 1:runs
    tic;
    s = gather(any(abs(v - w) > 0.99999));
    t = min(t, toc());
  end
  fprintf('%-34s %10.3f ms\n', 'any(abs(v - w) > x), 1e7', 1e3 * t);
%=============================================================================
  t = inf;
  for r = 1:runs
    tic;
    C = A.' + B;
    s = gather(C(1));
    t = min(t, toc());
  end
  fprintf('%-34s %10.3f ms\n', 'A.'' + B, 4096^2', 1e3 * t);
%=============================================================================
  t = inf;
  for r = 1:runs
    tic;
    C = A(2:end - 1, 2:end - 1) + A(1:end - 2, 3:end) - 4 * B(2:end - 1, 2:end - 1);
    s = gather(C(1));
    t = min(t, toc());
  end
  fprintf('%-34s %10.3f ms\n', 'stencil with ranges, 4096^2', 1e3 * t);
%=============================================================================
  t = inf;
  for r = 1:runs
    tic;
    C = flipud(A) .* fliplr(B) + circshift(A, [1 1]);
    s = gather(C(1));
    t = min(t, toc());
  end
  fprintf('%-34s %10.3f ms\n', 'flips and shift, 4096^2', 1e3 * t);
%=============================================================================
  t = inf;
  for r = 1:runs
    tic;
    x = ones(1e6, 1, 'gpuArray');
    for k = 1:10
      x = x .* exp(0.01 * randn(1e6, 1, 'gpuArray'));
    end
    s = gather(x(1));
    t = min(t, toc());
  end
  fprintf('%-34s %10.3f ms\n', '10 steps of randn, 1e6', 1e3 * t);
%=============================================================================
  t = inf;
  for r = 1:runs
    tic;
    C = A;
    C(C > 0.5) = 0;
    s = gather(C(1));
    t = min(t, toc());
  end
  fprintf('%-34s %10.3f ms\n', 'C(C > 0.5) = 0, 4096^2', 1e3 * t);
end
nelson.gpu.internal.debug('fusion', previousFusion);
nelson.gpu.internal.debug('fusion2', previousFusion2);
%=============================================================================
