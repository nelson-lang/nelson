%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% two complex conjugate poles: one second order section
[A, B, C, D] = zp2ss([], [-0.005 + 1i; -0.005 - 1i], 1);
asserts.isapprox(A, [-0.01 -1; 1 0], 1e-4, 1e-4);
asserts.isequal(B, [1; 0]);
asserts.isapprox(C, [0 1], 1e-4, 1e-4);
asserts.isequal(D, 0);
% second state scaled by the natural frequency of the poles
wn = sqrt(0.005 ^ 2 + 1);
asserts.isapprox(A, [-0.01, -wn; wn, 0], 1e-14, 1e-14);
asserts.isapprox(C, [0, 1 / wn], 1e-14, 1e-14);
%=============================================================================
% the state-space form and the zero-pole-gain form have the same transfer function
z = [-1; -2 + 1i; -2 - 1i];
p = [-0.5; -3; -1 + 2i; -1 - 2i; -4];
k = 2.5;
[A, B, C, D] = zp2ss(z, p, k);
asserts.isequal(size(A), [5 5]);
asserts.isequal(size(B), [5 1]);
asserts.isequal(size(C), [1 5]);
asserts.isequal(size(D), [1 1]);
asserts.istrue(isreal(A) && isreal(B) && isreal(C) && isreal(D));
s = [0.3, 1i, -0.7 + 2.5i, 4];
for index = 1:numel(s)
  REF = k * prod(s(index) - z) / prod(s(index) - p);
  H = C * ((s(index) * eye(5) - A) \ B) + D;
  asserts.isapprox(H, REF, 1e-12, 1e-12);
end
asserts.isapprox(sort(real(eig(A))), sort(real(p)), 1e-12, 1e-12);
%=============================================================================
% cascade of sections: block lower triangular state matrix
asserts.isequal(A(1, 2:5), zeros(1, 4));
asserts.isequal(A(2:3, 4:5), zeros(2, 2));
% the first section holds the last real pole
asserts.isapprox(A(1, 1), -0.5, 1e-14, 1e-14);
%=============================================================================
% as many zeros as poles
z = [0.5; -0.25 + 0.5i; -0.25 - 0.5i; 2];
p = [0.9; -0.9; 0.3i; -0.3i];
k = -3;
[A, B, C, D] = zp2ss(z, p, k);
asserts.isequal(D, k);
s = [0.3, 1i, -0.7 + 2.5i, 4];
for index = 1:numel(s)
  REF = k * prod(s(index) - z) / prod(s(index) - p);
  H = C * ((s(index) * eye(4) - A) \ B) + D;
  asserts.isapprox(H, REF, 1e-12, 1e-12);
end
%=============================================================================
% odd number of zeros, even number of poles; row vectors; infinite zeros are ignored
[A, B, C, D] = zp2ss([-1, Inf], [-2, -3], 4);
s = 0.7 + 0.2i;
asserts.isapprox(C * ((s * eye(2) - A) \ B) + D, 4 * (s + 1) / ((s + 2) * (s + 3)), 1e-13, 1e-13);
[A2, B2, C2, D2] = zp2ss(-1, [-2; -3], 4);
asserts.isequal(A2, A);
asserts.isequal(C2, C);
%=============================================================================
% single real pole
[A, B, C, D] = zp2ss([], -2, 3);
asserts.isequal({A, B, C, D}, {-2, 1, 3, 0});
[A, B, C, D] = zp2ss(1, -2, 3);
asserts.isequal({A, B, C, D}, {-2, 1, -9, 3});
%=============================================================================
% no pole: static gain
[A, B, C, D] = zp2ss([], [], 5);
asserts.isequal(size(A), [0 0]);
asserts.isequal(size(B), [0 1]);
asserts.isequal(size(C), [1 0]);
asserts.isequal(D, 5);
%=============================================================================
% several outputs: controller canonical form of the transfer functions
[A, B, C, D] = zp2ss([1 Inf; 2 3], [-1; -2; -3], [2; 5]);
asserts.isapprox(A, [-6 -11 -6; 1 0 0; 0 1 0], 1e-13, 1e-13);
asserts.isequal(B, [1; 0; 0]);
asserts.isapprox(C, [2 -6 4; 0 5 -15], 1e-13, 1e-13);
asserts.isequal(D, [0; 0]);
%=============================================================================
asserts.checkerror('zp2ss([1; 2; 3], [1; 2], 1)', _('Number of zeros must not exceed the number of poles.'));
asserts.checkerror('zp2ss(1 + 1i, [1; 2], 1)', _('Complex numbers can''t be paired.'));
asserts.checkerror('zp2ss([1 2; 3 4], [1; 2], 1)', _('Zeros must have one column per output and gains one element per output.'));
asserts.checkerror('zp2ss(1, [1 2; 3 4], 1)', _('Poles must be a vector.'));
%=============================================================================
