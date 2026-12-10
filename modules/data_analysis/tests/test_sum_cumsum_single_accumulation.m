%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% single sums and cumulative sums keep the single class but must not accumulate
% in single: a serial single accumulation of 1e7 values near 1000 was off by 2%.
%=============================================================================
rng(3);
x = single(1000 + rand(1e7, 1));
xd = double(x);
tolerance = 1e-6;
relativeError = @(a, b) max(abs(double(a(:)) - double(b(:))) ./ abs(double(b(:))));
%=============================================================================
% sum
R = sum(x);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, sum(xd)) < tolerance);
%=============================================================================
R = sum(x.');
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, sum(xd.')) < tolerance);
%=============================================================================
R = sum(x, 1);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, sum(xd, 1)) < tolerance);
%=============================================================================
R = sum(x, 'all');
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, sum(xd, 'all')) < tolerance);
%=============================================================================
% NaN handling is unchanged
y = x;
y(5) = NaN;
yd = double(y);
asserts.istrue(isnan(sum(y)));
R = sum(y, 'omitnan');
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, sum(yd, 'omitnan')) < tolerance);
%=============================================================================
% long lines along the first and the second dimension of a matrix
X = reshape(x(1:4e6), 1e6, 4);
Xd = double(X);
R = sum(X, 1);
asserts.isequal(class(R), 'single');
asserts.isequal(size(R), [1 4]);
asserts.istrue(relativeError(R, sum(Xd, 1)) < tolerance);
%=============================================================================
X = reshape(x(1:4e6), 4, 1e6);
Xd = double(X);
R = sum(X, 2);
asserts.isequal(class(R), 'single');
asserts.isequal(size(R), [4 1]);
asserts.istrue(relativeError(R, sum(Xd, 2)) < tolerance);
%=============================================================================
% values that single represents exactly are summed exactly
asserts.isequal(sum(single([1 2 3 4])), single(10));
asserts.isequal(sum(single([0.5; 0.25; 0.125])), single(0.875));
asserts.isequal(sum(single([])), single(0));
%=============================================================================
% cumsum
C = cumsum(x);
asserts.isequal(class(C), 'single');
asserts.isequal(size(C), size(x));
Cd = cumsum(xd);
asserts.istrue(relativeError(C(end), Cd(end)) < tolerance);
asserts.istrue(relativeError(C, Cd) < tolerance);
%=============================================================================
C = cumsum(x, 'reverse');
asserts.isequal(class(C), 'single');
Cd = cumsum(xd, 'reverse');
asserts.istrue(relativeError(C, Cd) < tolerance);
%=============================================================================
C = cumsum(y, 'omitnan');
asserts.isequal(class(C), 'single');
Cd = cumsum(yd, 'omitnan');
asserts.istrue(relativeError(C, Cd) < tolerance);
%=============================================================================
X = reshape(x(1:4e6), 1e6, 4);
Xd = double(X);
C = cumsum(X, 1);
asserts.isequal(class(C), 'single');
asserts.istrue(relativeError(C(end, :), sum(Xd, 1)) < tolerance);
%=============================================================================
asserts.isequal(cumsum(single([1 2 3 4])), single([1 3 6 10]));
%=============================================================================
% single complex
z = complex(x, flipud(x));
zd = double(z);
R = sum(z);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, sum(zd)) < tolerance);
%=============================================================================
R = sum(z, 'omitnan');
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, sum(zd, 'omitnan')) < tolerance);
%=============================================================================
Z = reshape(z(1:4e6), 1e6, 4);
R = sum(Z, 1);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, sum(double(Z), 1)) < tolerance);
%=============================================================================
Z = reshape(z(1:4e6), 4, 1e6);
R = sum(Z, 2);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, sum(double(Z), 2)) < tolerance);
%=============================================================================
C = cumsum(z);
asserts.isequal(class(C), 'single');
asserts.istrue(relativeError(C, cumsum(zd)) < tolerance);
%=============================================================================
asserts.isequal(sum(single([1 + 2i, 3 - 1i])), single(4 + 1i));
asserts.isequal(cumsum(single([1 + 2i, 3 - 1i])), single([1 + 2i, 4 + 1i]));
%=============================================================================
% single sparse
S = sparse(x(1:2e6));
R = sum(S);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(full(R), sum(double(x(1:2e6)))) < tolerance);
%=============================================================================
S = sparse(z(1:2e6));
R = sum(S);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(full(R), sum(double(z(1:2e6)))) < tolerance);
%=============================================================================
% single sparse cumsum
S = sparse(x(1:2e6));
C = cumsum(S);
asserts.isequal(class(C), 'single');
asserts.istrue(relativeError(full(C), cumsum(double(x(1:2e6)))) < tolerance);
%=============================================================================
S = sparse(single([1 NaN 3; 0 5 -6]));
asserts.isequal(full(cumsum(S)), single([1 NaN 3; 1 NaN -3]));
asserts.isequal(full(cumsum(S, 2, 'reverse', 'omitnan')), single([4 3 3; -1 -1 -6]));
asserts.isequal(class(cumsum(S)), 'single');
asserts.isequal(full(cumsum(sparse(single([1 + 2i, 0, 3 - 1i])))), single([1 + 2i, 1 + 2i, 4 + 1i]));
%=============================================================================
