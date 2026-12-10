%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% the norm of a single vector keeps the single class but accumulates in double:
% a serial single accumulation of 1e7 squares near 1e6 was off by 2%.
%=============================================================================
rng(3);
x = single(1000 + rand(1e7, 1));
xd = double(x);
tolerance = 1e-6;
relativeError = @(a, b) max(abs(double(a(:)) - double(b(:))) ./ abs(double(b(:))));
%=============================================================================
R = norm(x);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, norm(xd)) < tolerance);
%=============================================================================
R = norm(x, 2);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, norm(xd, 2)) < tolerance);
%=============================================================================
R = norm(x.');
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, norm(xd.')) < tolerance);
%=============================================================================
R = norm(x, 1);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, norm(xd, 1)) < tolerance);
%=============================================================================
R = norm(x, 3);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, norm(xd, 3)) < tolerance);
%=============================================================================
R = norm(x, Inf);
asserts.isequal(class(R), 'single');
asserts.isequal(double(R), max(xd));
%=============================================================================
R = norm(reshape(x(1:4e6), 2000, 2000), 'fro');
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, norm(double(reshape(x(1:4e6), 2000, 2000)), 'fro')) < tolerance);
%=============================================================================
% squares that are not representable in single: the norm is still correct
small = x * single(1e-30);
smallDouble = double(small);
R = norm(small);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, norm(smallDouble)) < tolerance);
%=============================================================================
large = x * single(1e20);
largeDouble = double(large);
R = norm(large);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, norm(largeDouble)) < tolerance);
%=============================================================================
% special values
asserts.isequal(norm(single([3 4])), single(5));
asserts.isequal(norm(single([0 0 0])), single(0));
asserts.isequal(norm(single([1 Inf 3])), single(Inf));
asserts.istrue(isnan(norm(single([1 NaN 3]))));
asserts.isequal(norm(single([3 -4]), 1), single(7));
asserts.isequal(norm(single([])), single(0));
%=============================================================================
% single complex vector
z = complex(x(1:1e6), flipud(x(1:1e6)));
zd = double(z);
R = norm(z);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, norm(zd)) < tolerance);
%=============================================================================
% double is unchanged
asserts.isequal(norm([3 4]), 5);
%=============================================================================
% single matrices: 1-norm (largest column sum) and infinity-norm (largest row sum)
X = reshape(x(1:4e6), 1e6, 4);
Xd = double(X);
R = norm(X, 1);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, norm(Xd, 1)) < tolerance);
%=============================================================================
R = norm(X.', Inf);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, norm(Xd.', Inf)) < tolerance);
%=============================================================================
Z = reshape(complex(x(1:4e6), flipud(x(1:4e6))), 1e6, 4);
R = norm(Z, 1);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, norm(double(Z), 1)) < tolerance);
%=============================================================================
R = norm(Z.', Inf);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, norm(double(Z.'), Inf)) < tolerance);
%=============================================================================
asserts.isequal(norm(single([1 -2; 3 4]), 1), single(6));
asserts.isequal(norm(single([1 -2; 3 4]), Inf), single(7));
%=============================================================================
% 2-norm of single matrices (largest singular value) is computed in double
rng(5);
A = single(1000 + rand(300, 300));
R = norm(A);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, norm(double(A))) < tolerance);
%=============================================================================
B = complex(A, A.');
R = norm(B);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, norm(double(B))) < tolerance);
%=============================================================================
asserts.isequal(norm(single([3 0; 0 4])), single(4));
asserts.istrue(isnan(norm(single([1 NaN; 3 4]))));
asserts.isequal(norm(single([1 Inf; 3 4])), single(Inf));
%=============================================================================
