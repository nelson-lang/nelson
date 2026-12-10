%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% mad, corr, corrcoef, pdist, pdist2 and squareform return single for single data: they were
% returning double. The computation stays in double and is rounded once.
%=============================================================================
rng(5);
tolerance = 1e-6;
relativeError = @(a, b) max(abs(double(a(:)) - double(b(:))) ./ max(abs(double(b(:))), eps));
x = single([1 2 3 4 10]');
%=============================================================================
% mad
R = mad(x);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, mad(double(x))) < tolerance);
R = mad(x, 1);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, mad(double(x), 1)) < tolerance);
M = single(rand(6, 3));
R = mad(M, 0, 2);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, mad(double(M), 0, 2)) < tolerance);
asserts.isequal(class(mad(single([]))), 'single');
asserts.isequal(class(mad([1 2 4])), 'double');
asserts.isequal(mad(single([1 2 3 4])), single(1));
%=============================================================================
% corr
a = single([1 2 3 4 5 6]');
b = single([2 4 5 9 11 12]');
[R, P] = corr(a, b);
asserts.isequal(class(R), 'single');
asserts.isequal(class(P), 'single');
[Rd, Pd] = corr(double(a), double(b));
asserts.istrue(relativeError(R, Rd) < tolerance);
asserts.istrue(relativeError(P, Pd) < tolerance);
R = corr(a, double(b));
asserts.isequal(class(R), 'single');
asserts.isequal(class(corr([1 2 3 4]', [2 4 5 9]')), 'double');
%=============================================================================
% corrcoef
R = corrcoef(a, b);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, corrcoef(double(a), double(b))) < tolerance);
R = corrcoef(a, double(b));
asserts.isequal(class(R), 'single');
R = corrcoef([a b]);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, corrcoef(double([a b]))) < tolerance);
asserts.isequal(class(corrcoef([1 2 3 4]', [2 4 5 9]')), 'double');
%=============================================================================
% corrcoef accumulates single data in double
x1 = single(1000 + rand(1e6, 1));
x2 = x1 + single(0.5 * rand(1e6, 1));
R = corrcoef([x1 x2]);
asserts.isequal(class(R), 'single');
asserts.istrue(max(abs(double(R(:)) - reshape(corrcoef(double([x1 x2])), [], 1))) < 1e-6);
%=============================================================================
% corrcoef does not modify its input
A = [1 2; 3 5; 4 7];
B = A;
corrcoef(A);
asserts.isequal(A, B);
As = single(A);
Bs = As;
corrcoef(As);
asserts.isequal(As, Bs);
%=============================================================================
% pdist, pdist2, squareform
P = single(rand(6, 3));
Q = single(rand(4, 3));
D = pdist(P);
asserts.isequal(class(D), 'single');
asserts.istrue(relativeError(D, pdist(double(P))) < tolerance);
asserts.isequal(class(pdist(double(P))), 'double');
S = squareform(D);
asserts.isequal(class(S), 'single');
asserts.isequal(squareform(S), D);
asserts.isequal(class(squareform(pdist(double(P)))), 'double');
D2 = pdist2(P, Q);
asserts.isequal(class(D2), 'single');
asserts.istrue(relativeError(D2, pdist2(double(P), double(Q))) < tolerance);
asserts.isequal(class(pdist2(P, double(Q))), 'single');
asserts.isequal(class(pdist2(double(P), double(Q))), 'double');
[Dk, Ik] = pdist2(P, Q, 'euclidean', 'Smallest', 1);
asserts.isequal(class(Dk), 'single');
asserts.isequal(class(Ik), 'double');
%=============================================================================
