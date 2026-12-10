%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Reductions and scans keep their digits in single precision when the mean is large against the
% spread of the values: var, std, cumsum.
%=============================================================================
skip_testsuite(~canUseGPU(), 'No compatible GPU device found.');
%=============================================================================
rng(3);
n = 2e6;
h = single(1000 + rand(n, 1));
hd = double(h);
g = gpuArray(h);
%=============================================================================
v = double(gather(var(g)));
assert_istrue(abs(v - var(hd)) / var(hd) < 1e-4);
s = double(gather(std(g)));
assert_istrue(abs(s - std(hd)) / std(hd) < 1e-4);
assert_istrue(abs(double(gather(var(g, 1))) - var(hd, 1)) / var(hd, 1) < 1e-4);
%=============================================================================
c = double(gather(cumsum(g)));
expected = cumsum(hd);
assert_istrue(max(abs(c - expected) ./ expected) < 1e-5);
%=============================================================================
% lanes of a matrix, along either dimension
m = single(500 + rand(3000, 40));
M = gpuArray(m);
md = double(m);
assert_istrue(max(abs(double(gather(var(M))) - var(md)) ./ var(md)) < 1e-4);
assert_istrue(max(abs(double(gather(var(M, 0, 2))) - var(md, 0, 2)) ./ var(md, 0, 2)) < 1e-4);
cc = double(gather(cumsum(M, 2)));
ce = cumsum(md, 2);
assert_istrue(max(abs(cc(:) - ce(:)) ./ ce(:)) < 1e-6);
cc = double(gather(cumsum(M, 1)));
ce = cumsum(md, 1);
assert_istrue(max(abs(cc(:) - ce(:)) ./ ce(:)) < 1e-6);
%=============================================================================
% special values go through the compensated sum
x = gpuArray(single([1 2 Inf 4 5]));
assert_isequal(gather(cumsum(x)), single([1 3 Inf Inf Inf]));
x = gpuArray(single([1 NaN 3]));
assert_istrue(isequaln(gather(cumsum(x)), single([1 NaN NaN])));
x = gpuArray(single([1 2 -Inf 4]));
assert_isequal(gather(cumsum(x)), single([1 3 -Inf -Inf]));
x = gpuArray(single([3e38 3e38 -3e38]));
r = gather(cumsum(x));
assert_istrue(isinf(r(2)));
%=============================================================================
% small and trivial cases are unchanged
assert_isequal(gather(cumsum(gpuArray(single([1 2 3 4])))), single([1 3 6 10]));
assert_isapprox(gather(var(gpuArray(single([1 2 3 4])))), single(5 / 3), 1e-6);
assert_isequal(gather(var(gpuArray(single(5)))), single(0));
assert_isequal(gather(std(gpuArray(single([2 2 2 2])))), single(0));
assert_isequal(size(gather(var(gpuArray(zeros(0, 3, 'single'))))), size(var(zeros(0, 3, 'single'))));
%=============================================================================
% A \ b is refined: the error stays at the precision of single storage up to a condition number of
% 1e5 (a plain single precision solve loses one digit per factor of 10 of the condition number)
n = 300;
[U, ~] = qr(randn(n));
[V, ~] = qr(randn(n));
for cnd = [1e2 1e4 1e5]
  s = logspace(0, -log10(cnd), n)';
  A = single(U * diag(s) * V');
  xt = randn(n, 3);
  b = single(double(A) * xt);
  expected = double(A) \ double(b);
  x = double(gather(gpuArray(A) \ gpuArray(b)));
  assert_istrue(norm(x - expected) / norm(expected) < 1e-6);
end
% a matrix that is already well conditioned and a right-hand side of zeros
A = gpuArray(single(eye(5) * 3));
assert_isequal(gather(A \ gpuArray(zeros(5, 1, 'single'))), zeros(5, 1, 'single'));
assert_isapprox(gather(A \ gpuArray(single([3; 6; 9; 12; 15]))), single([1; 2; 3; 4; 5]), 1e-6);
%=============================================================================
