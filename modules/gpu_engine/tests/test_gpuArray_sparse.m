%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
previous = nelson.gpu.internal.doublePolicy('silent');
rng(3);
S = sprand(60, 40, 0.1);
x = rand(40, 3);
%=============================================================================
% stored by rows on the device, back as the host sparse matrix
G = gpuArray(S);
assert_istrue(isgpuarray(G));
assert_istrue(issparse(G));
assert_isequal(class(G), 'gpuArray');
assert_isequal(underlyingType(G), 'single');
assert_isequal(size(G), [60 40]);
assert_isequal(numel(G), 2400);
assert_isequal(nnz(G), nnz(S));
H = gather(G);
assert_istrue(issparse(H));
assert_isapprox(full(H), full(S), 1e-6);
assert_isfalse(issparse(gpuArray(rand(3))));
%=============================================================================
% conversions
F = full(G);
assert_istrue(isgpuarray(F));
assert_isfalse(issparse(F));
assert_isapprox(gather(F), full(S), 1e-6);
Q = sparse(gpuArray(full(S)));
assert_istrue(issparse(Q));
assert_isequal(nnz(Q), nnz(S));
assert_isapprox(full(gather(Q)), full(S), 1e-6);
assert_isapprox(gather(nonzeros(G)), nonzeros(S), 1e-6);
[i, j, v] = find(G);
[i2, j2, v2] = find(S);
assert_isequal(double(gather(i)), i2);
assert_isequal(double(gather(j)), j2);
assert_isapprox(double(gather(v)), v2, 1e-6);
assert_isequal(double(gather(find(G))), find(S));
r = sparse([0 3 0 4]);
assert_isequal(size(find(gpuArray(r))), [1 2]);
%=============================================================================
% products with dense matrices, transposes
assert_isapprox(gather(G * x), S * x, 1e-5);
w = rand(2, 60);
assert_isapprox(gather(w * G), w * S, 1e-5);
assert_isapprox(full(gather(G')), full(S'), 1e-6);
assert_isapprox(gather(x' * G'), x' * S', 1e-5);
assert_isapprox(gather(gpuArray(w) * S), w * S, 1e-5);
%=============================================================================
% functions that keep the pattern work on the stored values; zeros are dropped
assert_isapprox(full(gather(abs(-G))), full(abs(S)), 1e-6);
assert_isapprox(full(gather(2 * G)), full(2 * S), 1e-6);
assert_isapprox(full(gather(G / 4)), full(S / 4), 1e-6);
assert_isapprox(full(gather(G .^ 2)), full(S .^ 2), 1e-6);
assert_isequal(nnz(G * 0), 0);
assert_isequal(nnz(round(G * 3)), nnz(round(S * 3)));
E = spfun(@(t) exp(t), G);
assert_istrue(issparse(E));
assert_isapprox(full(gather(E)), full(spfun(@exp, S)), 1e-5);
%=============================================================================
% sums, norms, diagonal
s1 = sum(G);
assert_istrue(issparse(s1));
assert_isapprox(full(gather(s1)), full(sum(S)), 1e-5);
assert_isapprox(full(gather(sum(G, 2))), full(sum(S, 2)), 1e-5);
assert_isapprox(double(gather(norm(G, 1))), norm(S, 1), 1e-5);
assert_isapprox(double(gather(norm(G, inf))), norm(S, inf), 1e-5);
assert_isapprox(double(gather(norm(G, 'fro'))), norm(S, 'fro'), 1e-5);
D = diag(gpuArray(S(1:40, :)));
assert_istrue(issparse(D));
assert_isapprox(full(gather(D)), full(diag(S(1:40, :))), 1e-6);
assert_isapprox(full(gather(diag(gpuArray(S(1:40, :)), 2))), full(diag(S(1:40, :), 2)), 1e-6);
%=============================================================================
% complex and logical
c = S + 2i * S;
Gc = gpuArray(c);
assert_isfalse(isreal(Gc));
assert_isapprox(full(gather(Gc')), full(c'), 1e-6);
assert_isapprox(full(gather(Gc.')), full(c.'), 1e-6);
assert_isapprox(gather(Gc * x), c * x, 1e-5);
L = gpuArray(S > 0.5);
assert_isequal(underlyingType(L), 'logical');
assert_isequal(gather(L), S > 0.5);
%=============================================================================
% empty matrices
e = gpuArray(sparse(3, 4));
assert_isequal(nnz(e), 0);
assert_isequal(gather(full(e)), zeros(3, 4, 'single'));
assert_isequal(size(gather(gpuArray(sparse(zeros(0, 5))))), [0 5]);
%=============================================================================
% what changes the pattern is done on the host, signalled once, and comes back to the device
warning('off', 'Nelson:gpuArray:sparseOnHost');
P = G + G;
assert_istrue(isgpuarray(P));
assert_istrue(issparse(P));
assert_isapprox(full(gather(P)), full(2 * S), 1e-6);
G2 = G;
G2(1, 1) = 5;
assert_istrue(issparse(G2));
assert_isequal(full(gather(G2(1, 1))), 5);
assert_istrue(issparse(G(2:5, 3)));
warning('on', 'Nelson:gpuArray:sparseOnHost');
%=============================================================================
% iterative solvers: the iterations of the host
n = 30;
e1 = ones(n, 1);
T = spdiags([-e1 2 * e1 -e1], -1:1, n, n);
b = T * ones(n, 1);
[xg, flag, relres, iter] = pcg(gpuArray(T), gpuArray(single(b)), 1e-5, 100);
[xh, flagh, relresh, iterh] = pcg(T, b, 1e-5, 100);
assert_istrue(isgpuarray(xg));
assert_isequal(flag, 0);
assert_istrue(abs(iter - iterh) <= 1);
assert_isapprox(double(gather(xg)), xh, 1e-3);
[yg, flag] = bicgstab(gpuArray(T), gpuArray(single(b)), 1e-5, 100);
assert_isequal(flag, 0);
assert_isapprox(double(gather(yg)), ones(n, 1), 1e-3);
M = spdiags(2 * e1, 0, n, n);
[zg, flag, relres, iter] = pcg(gpuArray(T), gpuArray(single(b)), 1e-5, 100, M);
[zh, flagh, relresh, iterh] = pcg(T, b, 1e-5, 100, M);
assert_isequal(flag, 0);
assert_istrue(abs(iter - iterh) <= 1);
[ug, flag] = pcg(@(v) gpuArray(T) * v, gpuArray(single(b)), 1e-5, 100);
assert_isequal(flag, 0);
%=============================================================================
nelson.gpu.internal.doublePolicy(previous);
%=============================================================================
