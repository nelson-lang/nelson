%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% prod, cumprod, conv, detrend, movsum and accumarray of single data keep the single class but
% do not accumulate in single: each accumulation was off by 1e-3 to 2e-2 on long inputs.
%=============================================================================
rng(3);
tolerance = 1e-6;
relativeError = @(a, b) max(abs(double(a(:)) - double(b(:))) ./ abs(double(b(:))));
x = single(1000 + rand(1e7, 1));
xd = double(x);
%=============================================================================
% prod and cumprod: 1e7 factors close to 1
u = single(1 + 1e-6 * rand(1e7, 1));
ud = double(u);
R = prod(u);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, prod(ud)) < tolerance);
%=============================================================================
C = cumprod(u);
asserts.isequal(class(C), 'single');
asserts.istrue(relativeError(C, cumprod(ud)) < tolerance);
%=============================================================================
U = reshape(u(1:4e6), 1e6, 4);
R = prod(U, 1);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, prod(double(U), 1)) < tolerance);
%=============================================================================
z = complex(u(1:1e6), flipud(u(1:1e6)) - 1);
R = prod(z);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, prod(double(z))) < tolerance);
C = cumprod(z);
asserts.isequal(class(C), 'single');
asserts.istrue(relativeError(C, cumprod(double(z))) < tolerance);
%=============================================================================
asserts.isequal(prod(single([1 2 3 4])), single(24));
asserts.isequal(cumprod(single([1 2 3 4])), single([1 2 6 24]));
%=============================================================================
% conv, conv2
a = x(1:1e5);
R = conv(a, a);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, conv(double(a), double(a))) < tolerance);
%=============================================================================
asserts.isequal(conv(single([1 2 3]), single([0 1 0.5])), single([0 1 2.5 4 1.5]));
%=============================================================================
% detrend: the line fitted to 1e6 values near 1000 is solved in double
a = x(1:1e6);
R = detrend(a);
asserts.isequal(class(R), 'single');
asserts.istrue(max(abs(double(R) - detrend(double(a)))) < 1e-3);
%=============================================================================
% movsum / movmean: running total over 1e7 values
R = movsum(x, 5);
asserts.istrue(relativeError(R, movsum(xd, 5)) < tolerance);
R = movmean(x, 5);
asserts.istrue(relativeError(R, movmean(xd, 5)) < tolerance);
%=============================================================================
% accumarray: a single cell receives 1e7 values
R = accumarray(ones(1e7, 1), x);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, sum(xd)) < tolerance);
%=============================================================================
R = accumarray(mod((1:1e7)', 10) + 1, x);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, accumarray(mod((1:1e7)', 10) + 1, xd)) < tolerance);
%=============================================================================
asserts.isequal(accumarray([1; 2; 1], single([1; 2; 3])), single([4; 2]));
%=============================================================================
