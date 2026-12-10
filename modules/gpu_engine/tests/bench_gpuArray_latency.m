%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Situational benchmark: fixed costs of the device path, which dominate small
% problems: the first GPU call of the session (adapter, device, first kernel),
% the one element read back that waits for the device, one operation on a tiny
% array, and the first call of a kernel (compilation) against its next call.
% Performance only; correctness is in the tests.
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
tic;
G = gpuArray(single(1:16));
w = gather(G + G);
t_start = toc;
fprintf('%-36s %10.3f ms\n', 'first GPU call of the session', t_start * 1e3);
%=============================================================================
% one element read back
count = 200;
w = gather(G(1));
tic;
for k = 1:count
  w = gather(G(1));
end
t = toc;
fprintf('%-36s %10.3f us\n', 'one element read back', t / count * 1e6);
%=============================================================================
% one operation on 16 elements: queued on the device, awaited once at the end
count = 500;
h = single(1:16);
tic;
for k = 1:count
  h = h + 1;
end
t_cpu = toc;
tic;
for k = 1:count
  G = G + 1;
end
w = gather(G(1));
t_gpu = toc;
fprintf('%-36s %10.3f us   (cpu %0.3f us)\n', 'one operation, 16 elements', ...
  t_gpu / count * 1e6, t_cpu / count * 1e6);
%=============================================================================
% the same operation awaited every time
tic;
for k = 1:count
  G = G + 1;
  w = gather(G(1));
end
t_gpu = toc;
fprintf('%-36s %10.3f us\n', 'one operation + read back', t_gpu / count * 1e6);
%=============================================================================
% first call of a kernel (compilation) and its next call
X = gpuArray(rand(256, 256, 'single'));
tic; R = erfcx(X); w = gather(R(1)); t_first = toc;
tic; R = erfcx(X); w = gather(R(1)); t_next = toc;
fprintf('%-36s %10.3f ms   (next call %0.3f ms)\n', 'first call of a kernel (erfcx)', ...
  t_first * 1e3, t_next * 1e3);
%=============================================================================
