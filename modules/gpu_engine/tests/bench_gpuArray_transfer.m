%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Situational benchmark: host <-> device transfer bandwidth in single precision
% (gpuArray upload, gather read back), then the upload of a double array, which
% is converted to single first. Performance only; correctness is in the tests.
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
sizes = [1e5, 1e6, 1e7, 4e7];
runs = 3;
% warm-up: device start and the kernel behind the one element read back
G = gpuArray(single(1:4));
w = gather(G(1));
fprintf('%10s %14s %12s %14s %12s\n', 'N', 'upload', 'MB/s', 'gather', 'MB/s');
for n = sizes
  x = rand(n, 1, 'single');
  megabytes = 4 * n / 1e6;
  t_upload = inf;
  t_gather = inf;
  for r = 1:runs
    % the one element read back waits for the queued device work
    tic; G = gpuArray(x); w = gather(G(1)); t_upload = min(t_upload, toc());
    tic; y = gather(G); t_gather = min(t_gather, toc());
  end
  fprintf('%10d %12.6fs %12.0f %12.6fs %12.0f\n', ...
    n, t_upload, megabytes / t_upload, t_gather, megabytes / t_gather);
  clear G x y
end
% double input: 80 MB on the host, 40 MB on the device
n = 1e7;
x = rand(n, 1);
t_upload = inf;
for r = 1:runs
  tic; G = gpuArray(x); w = gather(G(1)); t_upload = min(t_upload, toc());
end
fprintf('%10d %12.6fs %12.0f   (double input)\n', n, t_upload, 8 * n / 1e6 / t_upload);
%=============================================================================
