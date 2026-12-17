%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% controller canonical form of (2 s + 3) / (s^2 + 0.4 s + 1)
A = [-0.4 -1; 1 0];
B = [1; 0];
C = [2 3];
D = 0;
[z, p, k] = ss2zp(A, B, C, D);
asserts.isapprox(z, -1.5, 1e-13, 1e-13);
asserts.isequal(size(p), [2 1]);
asserts.isapprox(sort(imag(p)), [-1; 1] * sqrt(1 - 0.04), 1e-13, 1e-13);
asserts.isapprox(real(p), [-0.2; -0.2], 1e-13, 1e-13);
asserts.isapprox(k, 2, 1e-13, 1e-13);
%=============================================================================
% direct term: as many zeros as poles
[z, p, k] = ss2zp(A, B, C, 1);
asserts.isequal(size(z), [2 1]);
asserts.isapprox(cplxpair(z, 1e-8), cplxpair(roots([1 2.4 4]), 1e-8), 1e-12, 1e-12);
asserts.isapprox(k, 1, 1e-15, 1e-15);
%=============================================================================
% no finite zero
[z, p, k] = ss2zp(A, B, [0 1], 0);
asserts.istrue(isempty(z));
asserts.isapprox(k, 1, 1e-15, 1e-15);
%=============================================================================
% round trip
z0 = [-1; -2 + 1i; -2 - 1i];
p0 = [-0.5; -3; -1 + 2i; -1 - 2i; -4];
k0 = 2.5;
[A, B, C, D] = zp2ss(z0, p0, k0);
[z, p, k] = ss2zp(A, B, C, D);
asserts.isapprox(cplxpair(z, 1e-8), cplxpair(z0), 1e-9, 1e-9);
asserts.isapprox(cplxpair(p, 1e-8), cplxpair(p0), 1e-9, 1e-9);
asserts.isapprox(k, k0, 1e-10, 1e-10);
%=============================================================================
% several outputs: one column of zeros per output, completed with Inf
A = [-6 -11 -6; 1 0 0; 0 1 0];
B = [1; 0; 0];
C = [2 -6 4; 0 5 -15];
D = [0; 0];
[z, p, k] = ss2zp(A, B, C, D);
asserts.isequal(size(z), [2 2]);
asserts.isapprox(sort(z(:, 1)), [1; 2], 1e-11, 1e-11);
asserts.isapprox(z(1, 2), 3, 1e-11, 1e-11);
asserts.isequal(z(2, 2), Inf);
asserts.isapprox(sort(p), [-3; -2; -1], 1e-12, 1e-12);
asserts.isapprox(k, [2; 5], 1e-12, 1e-12);
%=============================================================================
% several inputs: the input is selected by its index
A = [-1 0; 0 -2];
B = [1 0; 1 1];
C = [1 1];
D = [0 0];
[z, p, k] = ss2zp(A, B, C, D, 1);
asserts.isapprox(z, -1.5, 1e-13, 1e-13);
asserts.isapprox(k, 2, 1e-13, 1e-13);
[z, p, k] = ss2zp(A, B, C, D, 2);
asserts.isapprox(z, -1, 1e-13, 1e-13);
asserts.isapprox(k, 1, 1e-13, 1e-13);
[z1, p1, k1] = ss2zp(A, B, C, D);
asserts.isapprox(z1, -1.5, 1e-13, 1e-13);
%=============================================================================
% output not connected to the input
[z, p, k] = ss2zp([-1 0; 0 -2], [1; 0], [0 1], 0);
asserts.istrue(isempty(z));
asserts.isequal(k, 0);
%=============================================================================
% static gain
[z, p, k] = ss2zp([], [], [], 5);
asserts.istrue(isempty(z));
asserts.istrue(isempty(p));
asserts.isequal(k, 5);
%=============================================================================
asserts.checkerror('ss2zp([1 2; 3 4], [1; 2], [1 2], 0, 3)', _('Input index must be an integer between 1 and the number of inputs.'));
asserts.checkerror('ss2zp([1 2 3; 3 4 5], [1; 2], [1 2], 0)', _('State matrix must be square.'));
asserts.checkerror('ss2zp([1 2; 3 4], [1; 2; 3], [1 2], 0)', _('State-space matrices have incompatible sizes.'));
asserts.checkerror('ss2zp(''a'', 1, 1, 0)', _('State-space matrices must be numeric.'));
%=============================================================================
