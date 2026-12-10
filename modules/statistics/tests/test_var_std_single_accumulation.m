%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% var and std of single data keep the single class but accumulate in double:
% the single accumulation gave 8447.76 for a variance close to 0.0833 (1e7 values
% uniformly distributed in [1000, 1001]).
%=============================================================================
rng(3);
x = single(1000 + rand(1e7, 1));
xd = double(x);
tolerance = 1e-6;
relativeError = @(a, b) max(abs(double(a(:)) - double(b(:))) ./ abs(double(b(:))));
%=============================================================================
R = var(x);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, var(xd)) < tolerance);
%=============================================================================
R = var(x, 1);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, var(xd, 1)) < tolerance);
%=============================================================================
R = std(x);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, std(xd)) < tolerance);
%=============================================================================
R = std(x, 1);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, std(xd, 1)) < tolerance);
%=============================================================================
[s, m] = std(x);
asserts.isequal(class(s), 'single');
asserts.isequal(class(m), 'single');
asserts.istrue(relativeError(s, std(xd)) < tolerance);
asserts.istrue(relativeError(m, mean(xd)) < tolerance);
%=============================================================================
% each column of a tall matrix, and the row direction
X = reshape(x(1:4e6), 1e6, 4);
Xd = double(X);
R = var(X);
asserts.isequal(class(R), 'single');
asserts.isequal(size(R), [1 4]);
asserts.istrue(relativeError(R, var(Xd)) < tolerance);
asserts.istrue(relativeError(std(X), std(Xd)) < tolerance);
%=============================================================================
X = reshape(x(1:4e6), 4, 1e6);
Xd = double(X);
R = var(X, 0, 2);
asserts.isequal(class(R), 'single');
asserts.isequal(size(R), [4 1]);
asserts.istrue(relativeError(R, var(Xd, 0, 2)) < tolerance);
%=============================================================================
% the variance is shift invariant: data near 1e4 have the variance of data near 0
z = single(1e4 + (1:1001)');
asserts.isequal(var(z), single(var(1:1001)));
asserts.isequal(var(single([1 2 3 4])), single(5 / 3));
asserts.istrue(relativeError(std(single([1 2 3 4])), sqrt(5 / 3)) < tolerance);
asserts.isequal(var(single(7)), single(0));
%=============================================================================
% omitnan keeps its own path
y = x;
y(3) = NaN;
yd = double(y);
asserts.istrue(isnan(var(y)));
R = var(y, 'omitnan');
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, var(yd, 'omitnan')) < tolerance);
%=============================================================================
% double is unchanged
asserts.isequal(var([1 2 3 4]), 5 / 3);
%=============================================================================
% cov of single data is computed in double (and by deviations from the mean for every class)
y = single(1000 + rand(1e7, 1));
yd = double(y);
R = cov(x);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, var(xd)) < tolerance);
%=============================================================================
R = cov(x, y);
asserts.isequal(class(R), 'single');
asserts.isequal(size(R), [2 2]);
asserts.istrue(relativeError(R, cov(xd, yd)) < tolerance);
asserts.istrue(relativeError(diag(R), [var(xd); var(yd)]) < tolerance);
%=============================================================================
X = reshape(x(1:4e6), 1e6, 4);
R = cov(X);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, cov(double(X))) < tolerance);
%=============================================================================
% the covariance of double data near 1e8 does not cancel
d = 1e8 + [1 2 3 4 5];
asserts.isequal(cov(d), 2.5);
asserts.isequal(cov(d, d), [2.5 2.5; 2.5 2.5]);
asserts.isequal(cov(single([1 2 3 4])), single(5 / 3));
%=============================================================================
