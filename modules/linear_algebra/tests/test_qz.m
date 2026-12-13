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
A = [1 2 3; 4 5 6; 7 8 10];
B = [2 0 1; 1 3 0; 0 1 4];
%=============================================================================
[AA, BB, Q, Z] = qz(A, B);
asserts.isapprox(Q * A * Z, AA, 1e-12);
asserts.isapprox(Q * B * Z, BB, 1e-12);
asserts.isapprox(Q * Q', eye(3), 1e-12);
asserts.isapprox(Z * Z', eye(3), 1e-12);
asserts.isequal(tril(AA, -1), zeros(3));
asserts.isequal(tril(BB, -1), zeros(3));
asserts.isapprox(sort(diag(AA) ./ diag(BB)), sort(eig(A, B)), 1e-12);
%=============================================================================
[AA, BB, Q, Z, V, W] = qz(A, B);
D = diag(diag(AA) ./ diag(BB));
asserts.isapprox(A * V, B * V * D, 1e-12);
asserts.isapprox(W' * A, D * W' * B, 1e-12);
%=============================================================================
% complex eigenvalues: complex form by default, quasi-triangular real form on request
A = [0 1 0 0; -1 0 0 0; 0 0 2 1; 0 0 0 3];
B = eye(4) + 0.1 * magic(4);
[AA, BB, Q, Z] = qz(A, B);
asserts.isfalse(isreal(AA));
asserts.isapprox(Q * A * Z, AA, 1e-12);
asserts.isapprox(Q * B * Z, BB, 1e-12);
[AA, BB, Q, Z, V, W] = qz(A, B, 'real');
asserts.istrue(isreal(AA) && isreal(BB) && isreal(Q) && isreal(Z));
asserts.istrue(isreal(V) && isreal(W));
asserts.isapprox(Q * A * Z, AA, 1e-12);
asserts.isapprox(Q * B * Z, BB, 1e-12);
asserts.isequal(tril(AA, -2), zeros(4));
asserts.isequal(tril(BB, -1), zeros(4));
[AA, BB] = qz(A, B, 'complex');
asserts.isfalse(isreal(AA));
%=============================================================================
% complex input
A = [1 2i; 3 4];
B = [1 0; 1i 2];
[AA, BB, Q, Z, V, W] = qz(A, B);
D = diag(diag(AA) ./ diag(BB));
asserts.isapprox(Q * A * Z, AA, 1e-12);
asserts.isapprox(A * V, B * V * D, 1e-12);
asserts.isapprox(W' * A, D * W' * B, 1e-12);
%=============================================================================
% single precision
A = single([4 1; 2 3]);
B = single([1 0; 0 2]);
[AA, BB, Q, Z] = qz(A, B);
asserts.isequal(class(AA), 'single');
asserts.isapprox(Q * A * Z, AA, 1e-5);
%=============================================================================
[AA, BB, Q, Z] = qz([], []);
asserts.isequal(AA, []);
asserts.isequal(Q, []);
AA = qz(2, 4);
asserts.isapprox(AA, 2, 0);
%=============================================================================
asserts.checkerror('qz([1 2; 3 4], [1 2; 3 4], ''foo'')', _('Third input argument must be ''real'' or ''complex''.'));
asserts.checkerror('qz([1 2; 3 4], 1)', _('Square matrices of the same size expected.'));
asserts.checkerror('qz([1 2])', _('Not enough input arguments.'));
%=============================================================================
