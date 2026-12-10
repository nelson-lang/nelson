%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% the dot product of single data keeps the single class but accumulates in
% double: a serial single accumulation of 1e7 products was off by several percent.
%=============================================================================
rng(3);
x = single(1000 + rand(1e7, 1));
y = single(1000 + rand(1e7, 1));
xd = double(x);
yd = double(y);
tolerance = 1e-6;
relativeError = @(a, b) max(abs(double(a(:)) - double(b(:))) ./ abs(double(b(:))));
%=============================================================================
R = dot(x, x);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, dot(xd, xd)) < tolerance);
%=============================================================================
R = dot(x, y);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, dot(xd, yd)) < tolerance);
%=============================================================================
R = dot(x.', y.');
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, dot(xd.', yd.')) < tolerance);
%=============================================================================
% single with double gives single
R = dot(x, yd);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, dot(xd, yd)) < tolerance);
%=============================================================================
R = dot(xd, y);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, dot(xd, yd)) < tolerance);
%=============================================================================
% dimension argument and matrices
X = reshape(x(1:4e6), 1e6, 4);
Y = reshape(y(1:4e6), 1e6, 4);
R = dot(X, Y);
asserts.isequal(class(R), 'single');
asserts.isequal(size(R), [1 4]);
asserts.istrue(relativeError(R, dot(double(X), double(Y))) < tolerance);
%=============================================================================
R = dot(X, Y, 1);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, dot(double(X), double(Y), 1)) < tolerance);
%=============================================================================
R = dot(x, y, 1);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, dot(xd, yd, 1)) < tolerance);
%=============================================================================
R = dot(x.', y.', 2);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, dot(xd.', yd.', 2)) < tolerance);
%=============================================================================
X = reshape(x(1:4e6), 4, 1e6);
Y = reshape(y(1:4e6), 4, 1e6);
R = dot(X, Y, 2);
asserts.isequal(class(R), 'single');
asserts.isequal(size(R), [4 1]);
asserts.istrue(relativeError(R, dot(double(X), double(Y), 2)) < tolerance);
%=============================================================================
% exact values and complex data
asserts.isequal(dot(single([4 -1 2]), single([2 -2 -1])), single(8));
R = dot(single([1 + 2i, 3]), single([2, 1i]));
asserts.isequal(class(R), 'single');
asserts.isequal(R, single(2 - 1i));
%=============================================================================
% double is unchanged
asserts.isequal(dot([4 -1 2], [2 -2 -1]), 8);
asserts.isequal(class(dot([4 -1 2], [2 -2 -1])), 'double');
%=============================================================================
