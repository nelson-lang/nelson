%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--REUSE PROCESS-->
A = [1 -1 1; 1 1 -1; 1 1 1];
B = magic(4);
C = ones(3, 4);
X = sylvester(A, B, C);
asserts.isequal(size(X), [3 4]);
asserts.isapprox(A * X + X * B, C, 1e-12);
%=============================================================================
Xc = sylvester(A + 1i, B, C);
asserts.istrue(norm((A + 1i) * Xc + Xc * B - C, 1) <= 1e-12 * norm(C, 1));
%=============================================================================
X = sylvester(2, 3, 10);
asserts.isapprox(X, 2, 1e-15);
%=============================================================================
Xs = sylvester(single(A), single(B), single(C));
asserts.isequal(class(Xs), 'single');
asserts.isapprox(single(A) * Xs + Xs * single(B), single(C), 1e-5);
%=============================================================================
asserts.isequal(sylvester(zeros(0), zeros(0), zeros(0)), zeros(0));
%=============================================================================
% a shared eigenvalue between A and -B gives no unique solution: the result is
% non-finite rather than an error
X = sylvester([1 0; 0 2], [-1 0; 0 5], ones(2));
asserts.istrue(all(~isfinite(X(:))));
asserts.checkerror('sylvester(sparse(A), B, C)', _('Sparse inputs are not supported.'));
asserts.checkerror('sylvester(A, B, ones(2))', _('The third input argument must have as many rows as the first one and as many columns as the second one.'));
asserts.checkerror('sylvester(ones(2, 3), B, C)', sprintf(_('%s expected.'), 'Square matrix'));
%=============================================================================
