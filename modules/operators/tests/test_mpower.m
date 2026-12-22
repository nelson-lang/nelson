%=============================================================================
% Copyright (c) 2017 Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
A = [1 2; 3 4];
R = A ^ 2;
REF = [7 10; 15 22];
asserts.isequal(R, REF);
%=============================================================================
B = [0 1; 1 0];
R = 2 ^ B;
REF = [1.2500 0.7500; 0.7500 1.2500];
asserts.isapprox(R, REF, 1e-4);
%=============================================================================
B = [0 1; 1 0];
[V, D] = eig(B);
R = V * 2 ^ (D / V);
REF = [-0.475060937282411 1.561877475526996;
  1.561877475526996 0.475060937282411];
asserts.isapprox(R, REF, 1e-4);
%=============================================================================
A = [1 1; 0 1];
R = A ^ (0.5);
REF = [1 0.5; 0 1];
asserts.isequal(R, REF);
%=============================================================================
R = 4 ^ eye(3, 3);
REF = eye(3, 3) * 4;
asserts.isequal(R, REF)
%=============================================================================
% sparse scalar exponent
R = 2 ^ sparse(3);
asserts.isequal(R, 8);
asserts.isfalse(issparse(R));
R = [1 2; 3 4] ^ sparse(2);
asserts.isequal(R, [7 10; 15 22]);
asserts.isfalse(issparse(R));
R = single(2) ^ sparse(3);
asserts.isequal(R, single(8));
asserts.isequal((1 + 2i) ^ sparse(2), -3 + 4i);
R = sparse(3) ^ sparse(2);
asserts.isequal(R, sparse(9));
asserts.istrue(issparse(R));
R = sparse(-4) ^ 0.5;
asserts.istrue(issparse(R));
asserts.isapprox(full(R), 2i, 1e-15);
%=============================================================================
