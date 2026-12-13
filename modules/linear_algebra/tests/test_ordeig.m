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
M = [1 2 3 4; 0 -2 1 1; 0 0 3 -5; 0 0 5 3] + 0.01 * magic(4);
[U, T] = schur(M);
E = ordeig(T);
asserts.isequal(size(E), [4 1]);
asserts.isapprox(sort(E), sort(eig(M)), 1e-12);
% the conjugate pair of a 2-by-2 block keeps its position
asserts.isapprox(E, [T(1, 1) + sqrt(T(1, 2) * T(2, 1)); T(1, 1) - sqrt(T(1, 2) * T(2, 1)); T(3, 3); T(4, 4)], 1e-12);
%=============================================================================
[Uc, Tc] = schur(M, 'complex');
asserts.isapprox(ordeig(Tc), diag(Tc), 0);
%=============================================================================
A = [1 2 3; 4 5 6; 7 8 10];
B = [2 0 1; 1 3 0; 0 1 4];
[AA, BB] = qz(A, B);
asserts.isapprox(ordeig(AA, BB), diag(AA) ./ diag(BB), 1e-14);
C = [0 1 0 0; -1 0 0 0; 0 0 2 1; 0 0 0 3];
D = eye(4) + 0.1 * magic(4);
[AA, BB] = qz(C, D, 'real');
asserts.isapprox(sort(ordeig(AA, BB)), sort(eig(C, D)), 1e-12);
%=============================================================================
% infinite eigenvalue
[AA, BB] = qz([1 0; 0 1], [1 0; 0 0]);
E = ordeig(AA, BB);
asserts.isequal(sum(isinf(E)), 1);
%=============================================================================
asserts.isequal(ordeig([]), zeros(0, 1));
asserts.checkerror('ordeig([1 2 3])', _('Square matrix expected.'));
%=============================================================================
