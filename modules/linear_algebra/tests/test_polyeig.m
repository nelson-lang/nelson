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
M = diag([3 1 3 1]);
C = [0.4 0 -0.3 0; 0 0 0 0; -0.3 0 0.5 -0.2; 0 0 -0.2 0.2];
K = [-7 2 4 0; 2 -4 2 0; 4 2 -9 3; 0 0 3 -3];
%=============================================================================
[X, e, s] = polyeig(K, C, M);
asserts.isequal(size(X), [4 8]);
asserts.isequal(size(e), [8 1]);
asserts.isequal(size(s), [8 1]);
for j = 1:8
  asserts.istrue(norm((K + e(j) * C + e(j) ^ 2 * M) * X(:, j)) < 1e-12);
end
asserts.isapprox(vecnorm(X), ones(1, 8), 1e-12);
sref = [0.581251; 0.701238; 0.785521; 0.860935; 1.223237; 1.292198; 10.051892; 10.109730];
asserts.isapprox(sort(s), sref, 1e-4);
asserts.isapprox(polyeig(K, C, M), e, 0);
%=============================================================================
A = magic(4);
asserts.isapprox(sort(polyeig(A)), sort(eig(A)), 1e-12);
B = eye(4) + 0.1 * A';
asserts.isapprox(sort(polyeig(A, B)), sort(eig(A, -B)), 1e-12);
asserts.isapprox(sort(polyeig(6, -5, 1)), [2; 3], 1e-12);
%=============================================================================
% singular leading coefficient: infinite eigenvalue
e = polyeig([1 2; 3 4], eye(2), [1 0; 0 0]);
asserts.isequal(sum(isinf(e)), 1);
%=============================================================================
[X, e] = polyeig(K + 1i * C, C, M);
for j = 1:8
  asserts.istrue(norm((K + 1i * C + e(j) * C + e(j) ^ 2 * M) * X(:, j)) < 1e-12);
end
%=============================================================================
asserts.checkerror('polyeig(ones(2), ones(3))', _('Coefficient matrices must have the same size.'));
asserts.checkerror('polyeig(ones(2, 3))', _('Square floating-point matrices expected.'));
%=============================================================================
