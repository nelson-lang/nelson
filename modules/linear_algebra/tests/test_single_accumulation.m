%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% trace, trapz and cumtrapz of single data keep the single class but accumulate in double.
%=============================================================================
rng(3);
tolerance = 1e-6;
relativeError = @(a, b) max(abs(double(a(:)) - double(b(:))) ./ abs(double(b(:))));
x = single(1000 + rand(1e7, 1));
xd = double(x);
%=============================================================================
R = trapz(x);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, trapz(xd)) < tolerance);
%=============================================================================
R = trapz(x(1:1e5), x(1:1e5));
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, trapz(xd(1:1e5), xd(1:1e5))) < tolerance);
%=============================================================================
R = cumtrapz(x);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, cumtrapz(xd)) < tolerance);
%=============================================================================
X = reshape(x(1:4e6), 1e6, 4);
R = trapz(X);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, trapz(double(X))) < tolerance);
%=============================================================================
asserts.isequal(trapz(single([1 2 3])), single(4));
asserts.isequal(cumtrapz(single([1 2 3])), single([0 1.5 4]));
%=============================================================================
A = single(1000 + rand(2000, 2000));
R = trace(A);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, trace(double(A))) < tolerance);
%=============================================================================
R = trace(sparse(A));
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(full(R), trace(double(A))) < tolerance);
%=============================================================================
R = trace(complex(A, A.'));
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, trace(double(complex(A, A.')))) < tolerance);
%=============================================================================
asserts.isequal(trace(single([1 2; 3 4])), single(5));
%=============================================================================
% tensorprod contracts a long dimension through a matrix product
R = tensorprod(x(1:1e6), x(1:1e6), 1, 1);
asserts.isequal(class(R), 'single');
asserts.istrue(relativeError(R, tensorprod(xd(1:1e6), xd(1:1e6), 1, 1)) < tolerance);
%=============================================================================
