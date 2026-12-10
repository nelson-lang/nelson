%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Situational benchmark: arrayfun with a function that has a loop and branches (an escape-time
% iteration) runs as one kernel on the device; the host runs it element by element.
% Each device timing ends with wait(gpuDevice). Performance only; correctness is in the tests.
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
d = gpuDevice();
folder = tempname();
mkdir(folder);
addpath(folder);
fid = fopen([folder filesep 'bench_escape_count.m'], 'wt');
fprintf(fid, '%s\n', 'function count = bench_escape_count(x, y, limit)', '  zr = 0; zi = 0; count = 0;', ...
  '  for k = 1:limit', '    t = zr * zr - zi * zi + x;', '    zi = 2 * zr * zi + y;', '    zr = t;', ...
  '    if zr * zr + zi * zi > 4', '      break;', '    end', '    count = count + 1;', '  end', 'end');
fclose(fid);
rehash();
%=============================================================================
fprintf('%-14s %10s %14s %14s %10s\n', 'size', 'limit', 'cpu', 'gpu', 'speedup');
for n = [64 1024]
  [x, y] = meshgrid(single(linspace(-2, 0.6, n)), single(linspace(-1.2, 1.2, n)));
  X = gpuArray(x);
  Y = gpuArray(y);
  limit = 100;
  R = arrayfun(@bench_escape_count, X, Y, limit); wait(d);
  t_cpu = inf;
  t_gpu = inf;
  if n <= 64
    tic; c = arrayfun(@bench_escape_count, x, y, limit * ones(size(x), 'single')); t_cpu = toc();
  end
  for r = 1:3
    tic; R = arrayfun(@bench_escape_count, X, Y, limit); wait(d); t_gpu = min(t_gpu, toc());
  end
  fprintf('%-14s %10d %12.6fs %12.6fs %9.2fx\n', sprintf('%dx%d', n, n), limit, t_cpu, t_gpu, t_cpu / t_gpu);
end
clear R X Y x y c
rmpath(folder);
rmdir(folder, 's');
%=============================================================================
