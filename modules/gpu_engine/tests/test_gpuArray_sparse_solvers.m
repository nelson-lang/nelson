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
n = 400;
e = ones(n, 1);
B = spdiags([-e, 4 * e, -2 * e], -1:1, n, n);
b = B * (1:n)' / n;
GB = gpuArray(B);
gb = gpuArray(single(b));
%=============================================================================
% the device solvers follow the iterations of the host ones
names = {'cgs', 'bicg', 'qmr', 'minres'};
for k = 1:numel(names)
  f = str2func(names{k});
  [x1, flag1, relres1, iter1] = f(B, b, 1e-5, 50);
  [x2, flag2, relres2, iter2, resvec2] = f(GB, gb, 1e-5, 50);
  assert_istrue(isgpuarray(x2));
  assert_isequal(flag2, flag1);
  assert_istrue(abs(iter2 - iter1) <= 1);
  assert_istrue(relres2 <= 1e-5);
  assert_isequal(numel(resvec2), iter2 + 1);
  assert_isapprox(double(gather(x2)), x1, 1e-4);
end
%=============================================================================
[x1, flag1, relres1, iter1] = gmres(B, b, 10, 1e-5, 20);
[x2, flag2, relres2, iter2] = gmres(GB, gb, 10, 1e-5, 20);
assert_isequal(flag2, flag1);
assert_isequal(iter2, iter1);
assert_isapprox(double(gather(x2)), x1, 1e-4);
%=============================================================================
% rectangular least squares
rng(5);
R = sprand(300, 120, 0.05) + [speye(120); sparse(180, 120)];
c = R * ones(120, 1);
[x1, flag1] = lsqr(R, c, 1e-6, 60);
[x2, flag2, relres2, iter2, resvec2, lsvec2] = lsqr(gpuArray(R), gpuArray(single(c)), 1e-6, 60);
assert_isequal(size(x2), [120 1]);
assert_isequal(flag2, flag1);
assert_isapprox(double(gather(x2)), x1, 1e-3);
assert_isequal(numel(resvec2), iter2 + 1);
%=============================================================================
% function handles called with 'notransp' and 'transp', preconditioners
[x2, flag2] = bicg(@(x, t) transposeOrNot(GB, x, t), gb, 1e-5, 50);
assert_isequal(flag2, 0);
[x2, flag2] = lsqr(@(x, t) transposeOrNot(gpuArray(R), x, t), gpuArray(single(c)), 1e-6, 60);
assert_isequal(flag2, 0);
assert_isequal(size(x2), [120 1]);
M = spdiags(4 * e, 0, n, n);
[x1, flag1, relres1, iter1] = qmr(B, b, 1e-5, 50, M, M);
[x2, flag2, relres2, iter2] = qmr(GB, gb, 1e-5, 50, M, M);
assert_isequal([flag2, iter2], [flag1, iter1]);
[x1, flag1, relres1, iter1] = gmres(B, b, [], 1e-5, 5, M);
[x2, flag2, relres2, iter2] = gmres(GB, gb, [], 1e-5, 5, M);
assert_isequal([flag2, iter2], [flag1, iter1]);
%=============================================================================
assert_checkerror('gmres(GB, gb, 0)', _('Restart must be a positive integer scalar.'));
assert_checkerror('cgs(GB, gb, 1e-5, -1)', _('Expected a nonnegative integer scalar.'));
%=============================================================================
nelson.gpu.internal.doublePolicy(previous);
%=============================================================================
function y = transposeOrNot(A, x, flag)
  if strcmp(flag, 'transp')
    y = A' * x;
  else
    y = A * x;
  end
end
%=============================================================================
% lsmr on the device, the same iterations as on the host
rng(4);
A = sprand(80, 60, 0.1) + [speye(60); sparse(20, 60)];
b = A * ones(60, 1) + 0.01;
[x, flag, relres, iter] = lsmr(gpuArray(A), gpuArray(single(b)), 1e-5, 100);
[xh, flagh, relresh, iterh] = lsmr(A, b, 1e-5, 100);
assert_istrue(isgpuarray(x));
assert_isequal(flag, flagh);
% single precision may take a few more iterations
assert_istrue(abs(iter - iterh) <= 5);
assert_isapprox(double(gather(x)), xh, 1e-3);
% normest runs on the device
assert_isapprox(double(gather(normest(gpuArray(A)))), normest(A), 1e-4);
%=============================================================================
