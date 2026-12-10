%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Situational benchmark: a sparse matrix, the 2-D Laplacian of a 1000 x 1000 grid (10^6
% unknowns, 5 x 10^6 entries): its product by a vector and the conjugate gradients, on the host
% and on the device. Each device timing ends with wait(gpuDevice).
% Performance only; correctness is in the tests.
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
d = gpuDevice();
n = 1000;
N = n * n;
e = ones(N, 1);
K = spdiags([-e -e 4 * e -e -e], [-n -1 0 1 n], N, N);
v = rand(N, 1);
tic;
G = gpuArray(K);
wait(d);
fprintf('upload of %d entries: %.3f s\n', nnz(K), toc());
gv = gpuArray(single(v));
fprintf('%-24s %12s %12s %10s\n', 'operation', 'cpu', 'gpu', 'speedup');
%=============================================================================
r = G * gv;
wait(d);
count = 20;
tic;
for k = 1:count
  c = K * v;
end
t_cpu = toc() / count;
tic;
for k = 1:count
  r = G * gv;
end
wait(d);
t_gpu = toc() / count;
fprintf('%-24s %11.6fs %11.6fs %9.2fx\n', 'S * x', t_cpu, t_gpu, t_cpu / t_gpu);
%=============================================================================
tic;
T = G';
wait(d);
fprintf('%-24s %12s %11.6fs\n', 'first transpose', '', toc());
%=============================================================================
b = K * ones(N, 1);
gb = gpuArray(single(b));
tic;
[x, flag, relres, iter] = pcg(K, b, 1e-5, 100);
t_cpu = toc();
tic;
[y, flag, relres, iter] = pcg(G, gb, 1e-5, 100);
wait(d);
t_gpu = toc();
fprintf('%-24s %11.6fs %11.6fs %9.2fx\n', 'pcg, 100 iterations', t_cpu, t_gpu, t_cpu / t_gpu);
tic;
for k = 1:5
  c = K + K';
end
t_cpu = toc() / 5;
H = G + T;
wait(d);
tic;
for k = 1:5
  H = G + T;
end
wait(d);
t_gpu = toc() / 5;
fprintf('%-24s %11.6fs %11.6fs %9.2fx\n', 'S + S.''', t_cpu, t_gpu, t_cpu / t_gpu);
%=============================================================================
tic;
c = K * K;
t_cpu = toc();
tic;
H = G * G;
wait(d);
t_gpu = toc();
fprintf('%-24s %11.6fs %11.6fs %9.2fx\n', 'S * S', t_cpu, t_gpu, t_cpu / t_gpu);
%=============================================================================
tic;
c = K(1:N / 2, 1:N / 2);
t_cpu = toc();
tic;
H = G(1:N / 2, 1:N / 2);
wait(d);
t_gpu = toc();
fprintf('%-24s %11.6fs %11.6fs %9.2fx\n', 'S(1:N/2, 1:N/2)', t_cpu, t_gpu, t_cpu / t_gpu);
%=============================================================================
tic;
[x, flag, relres, iter] = gmres(K, b, 20, 1e-5, 2);
t_cpu = toc();
tic;
[y, flag, relres, iter] = gmres(G, gb, 20, 1e-5, 2);
wait(d);
t_gpu = toc();
fprintf('%-24s %11.6fs %11.6fs %9.2fx\n', 'gmres(20), 2 cycles', t_cpu, t_gpu, t_cpu / t_gpu);
clear G T H r gv gb x y c
%=============================================================================
