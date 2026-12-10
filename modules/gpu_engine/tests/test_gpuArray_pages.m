%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Page functions: products with options and complex pages, inverses and solves per thread, pagefun.
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
rng(3);
X = rand(3, 4, 5);
Y = rand(4, 2, 5);
Z = pagemtimes(gpuArray(single(X)), gpuArray(single(Y)));
assert_istrue(isgpuarray(Z));
assert_isapprox(gather(Z), single(pagemtimes(X, Y)), 1e-5);
% options
Xt = rand(4, 3, 5);
Z = pagemtimes(gpuArray(single(Xt)), 'transpose', gpuArray(single(Y)), 'none');
assert_isapprox(gather(Z), single(pagemtimes(Xt, 'transpose', Y, 'none')), 1e-5);
Z = pagemtimes(gpuArray(single(X)), 'none', gpuArray(single(rand(2, 4, 5) * 0 + 1)), 'transpose');
assert_isequal(size(Z), [3 2 5]);
% page dimensions expansion
A1 = rand(3, 4);
Z = pagemtimes(gpuArray(single(A1)), gpuArray(single(Y)));
assert_isapprox(gather(Z), single(pagemtimes(A1, Y)), 1e-5);
Ae = rand(3, 4, 1, 3);
Be = rand(4, 2, 2, 1);
Z = pagemtimes(gpuArray(single(Ae)), gpuArray(single(Be)));
assert_isequal(size(Z), [3 2 2 3]);
expected = zeros(3, 2, 2, 3);
for i = 1:2
  for j = 1:3
    expected(:, :, i, j) = Ae(:, :, 1, j) * Be(:, :, i, 1);
  end
end
assert_isapprox(gather(Z), single(expected), 1e-5);
% complex pages
Xc = X + 1i * rand(3, 4, 5);
Yc = Y + 1i * rand(4, 2, 5);
Z = pagemtimes(gpuArray(single(Xc)), gpuArray(single(Yc)));
assert_istrue(isgpuarray(Z));
assert_isapprox(gather(Z), single(pagemtimes(Xc, Yc)), 1e-5);
Z = pagemtimes(gpuArray(single(Xc)), gpuArray(single(Y)));
assert_isapprox(gather(Z), single(pagemtimes(Xc, Y)), 1e-5);
W = rand(3, 2, 5);
Z = pagemtimes(gpuArray(single(Xc)), 'ctranspose', gpuArray(single(W)), 'none');
assert_isapprox(gather(Z), single(pagemtimes(Xc, 'ctranspose', W, 'none')), 1e-5);
%=============================================================================
% pageinv: one thread per page
n = 4;
A = rand(n, n, 200) + 2 * eye(n);
G = pageinv(gpuArray(single(A)));
assert_istrue(isgpuarray(G));
assert_isequal(size(G), size(A));
assert_isapprox(gather(G), single(pageinv(A)), 1e-4);
A1 = rand(1, 1, 7) + 1;
assert_isapprox(gather(pageinv(gpuArray(single(A1)))), single(1 ./ A1), 1e-5);
A16 = rand(16, 16, 3) + 16 * eye(16);
assert_isapprox(gather(pageinv(gpuArray(single(A16)))), single(pageinv(A16)), 1e-4);
A20 = rand(20, 20, 2) + 20 * eye(20);
assert_isapprox(gather(pageinv(gpuArray(single(A20)))), single(pageinv(A20)), 1e-4);
% a singular page gives Inf, the others are not changed
S = cat(3, [1 2; 2 4], [2 0; 0 4]);
R = gather(pageinv(gpuArray(single(S))));
assert_istrue(all(isinf(R(:, :, 1)(:))));
assert_isapprox(R(:, :, 2), single([0.5 0; 0 0.25]), 1e-6);
% pivoting
P = [0 1; 1 0];
assert_isapprox(gather(pageinv(gpuArray(single(P)))), single(P), 1e-6);
%=============================================================================
% pagemldivide and pagemrdivide
A = rand(5, 5, 50) + 5 * eye(5);
B = rand(5, 3, 50);
Xs = pagemldivide(gpuArray(single(A)), gpuArray(single(B)));
assert_istrue(isgpuarray(Xs));
assert_isapprox(gather(Xs), single(pagemldivide(A, B)), 1e-4);
B1 = rand(5, 2);
Xs = pagemldivide(gpuArray(single(A)), gpuArray(single(B1)));
assert_isapprox(gather(Xs), single(pagemldivide(A, B1)), 1e-4);
C = rand(3, 5, 50);
Xs = pagemrdivide(gpuArray(single(C)), gpuArray(single(A)));
assert_isapprox(gather(Xs), single(pagemrdivide(C, A)), 1e-4);
%=============================================================================
% pagetranspose and pagectranspose
Xc = rand(3, 2, 4) + 1i * rand(3, 2, 4);
assert_isequal(gather(pagetranspose(gpuArray(single(Xc)))), single(pagetranspose(Xc)));
assert_isequal(gather(pagectranspose(gpuArray(single(Xc)))), single(pagectranspose(Xc)));
%=============================================================================
% pagefun: whole-array path and page by page
A = gpuArray(single(rand(3, 3, 6)));
B = gpuArray(single(rand(3, 2, 6)));
assert_isapprox(gather(pagefun(@mtimes, A, B)), gather(pagemtimes(A, B)), 1e-6);
assert_isapprox(gather(pagefun(@inv, A + 3 * eye(3, 'single'))), gather(pageinv(A + 3 * eye(3, 'single'))), 1e-6);
assert_isapprox(gather(pagefun(@plus, A, 1)), gather(A + 1), 1e-6);
assert_isequal(gather(pagefun(@transpose, B)), gather(pagetranspose(B)));
r = pagefun(@(x) sum(x(:)), A);
assert_isequal(size(r), [1 1 6]);
h = gather(A);
expected = zeros(1, 1, 6);
for k = 1:6
  expected(1, 1, k) = sum(sum(h(:, :, k)));
end
assert_isapprox(gather(r), single(expected), 1e-5);
[q, w] = pagefun(@(x) deal(max(x(:)), min(x(:))), A);
assert_isapprox(gather(q(:)), single(squeeze(max(max(h, [], 1), [], 2))), 1e-6);
assert_isapprox(gather(w(:)), single(squeeze(min(min(h, [], 1), [], 2))), 1e-6);
% expansion in the page dimensions
M = gpuArray(single(rand(2, 2)));
r = pagefun(@(x, y) x * y, M, A(1:2, 1:2, :));
assert_isapprox(gather(r), single(pagemtimes(gather(M), gather(A(1:2, 1:2, :)))), 1e-5);
assert_checkerror('pagefun(1, A)', 'pagefun: a function handle expected.', 'Nelson:gpuArray:pagefunHandle');
%=============================================================================
