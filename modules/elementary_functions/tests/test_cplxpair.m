%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% pairs by increasing real part, negative imaginary part first, then real values
A = [1 + 2i, 3, 1 - 2i, -1, 0.5 - 0.1i, 0.5 + 0.1i];
B = cplxpair(A);
REF = [0.5 - 0.1i, 0.5 + 0.1i, 1 - 2i, 1 + 2i, -1, 3];
asserts.isequal(B, REF);
asserts.isequal(size(B), size(A));
asserts.isequal(cplxpair(A.'), REF.');
%=============================================================================
% fifth roots of unity
B = cplxpair(exp(2i * pi * (0:4) / 5));
REF = exp(2i * pi * [3 2 4 1 0] / 5);
asserts.isapprox(B, REF, 1e-14, 1e-14);
asserts.isequal(B(2), conj(B(1)));
asserts.isequal(B(4), conj(B(3)));
asserts.isequal(imag(B(5)), 0);
%=============================================================================
% equal real parts: pairs ordered by decreasing imaginary magnitude
B = cplxpair([1 + 2i, 1 - 1i, 1 - 2i, 1 + 1i]);
asserts.isequal(B, [1 - 2i, 1 + 2i, 1 - 1i, 1 + 1i]);
%=============================================================================
% real values are sorted
asserts.isequal(cplxpair([3 1 2]), [1 2 3]);
asserts.istrue(isreal(cplxpair(complex([3 1 2], 0))));
asserts.isequal(cplxpair([]), []);
asserts.isequal(cplxpair(5), 5);
%=============================================================================
% tolerance, relative to the magnitude of the values
A = [1 + 1i, 1 - 1i + 1e-10];
asserts.checkerror('cplxpair([1 + 1i, 1 - 1i + 1e-10])', _('Complex numbers can''t be paired.'));
B = cplxpair(A, 1e-8);
asserts.isequal(B, [A(2), conj(A(2))]);
% values with a negligible imaginary part are real
B = cplxpair([2 + 1e-18i, 1]);
asserts.isequal(B, [1 2]);
B = cplxpair([2 + 1e-5i, 1], 1e-4);
asserts.isequal(B, [1 2]);
%=============================================================================
% roots of a polynomial with real coefficients
r = roots([1 2 3 4 5 6]);
B = cplxpair(r);
asserts.isequal(size(B), size(r));
asserts.isapprox(B(1:2:3), conj(B(2:2:4)), 1e-15, 1e-15);
asserts.istrue(all(imag(B(1:2:3)) < 0));
asserts.istrue(real(B(1)) <= real(B(3)));
asserts.isequal(imag(B(5)), 0);
asserts.isapprox(poly(B), [1 2 3 4 5 6], 1e-12, 1e-12);
%=============================================================================
% matrices: first dimension whose length is not 1, or the given dimension
M = [1 + 1i, 2; 1 - 1i, 5; 3, 2 - 1i; 0, 2 + 1i];
B = cplxpair(M);
REF = [1 - 1i, 2 - 1i; 1 + 1i, 2 + 1i; 0, 2; 3, 5];
asserts.isequal(B, REF);
asserts.isequal(cplxpair(M, [], 1), REF);
asserts.isequal(cplxpair(M.', [], 2), REF.');
asserts.isequal(cplxpair(M.', 1e-10, 2), REF.');
%=============================================================================
% N-dimensional arrays
N = cat(3, M, 2 * M);
B = cplxpair(N);
asserts.isequal(size(B), [4 2 2]);
asserts.isequal(B(:, :, 1), REF);
asserts.isequal(B(:, :, 2), 2 * REF);
P = permute(N, [3 2 1]);
B = cplxpair(P, [], 3);
asserts.isequal(B, permute(cat(3, REF, 2 * REF), [3 2 1]));
% dimension beyond the dimensions of the array: nothing to pair
asserts.isequal(cplxpair([3 1 2], [], 3), [3 1 2]);
%=============================================================================
% classes
B = cplxpair(single([1 + 2i, 1 - 2i, 0]));
asserts.isequal(class(B), 'single');
asserts.isequal(B, single([1 - 2i, 1 + 2i, 0]));
asserts.isequal(cplxpair(int8([3 1 2])), [1 2 3]);
%=============================================================================
asserts.checkerror('cplxpair([1 + 2i, 3])', _('Complex numbers can''t be paired.'));
asserts.checkerror('cplxpair([1 + 1i, 1 - 1i, 2 + 3i])', _('Complex numbers can''t be paired.'));
asserts.checkerror('cplxpair([1 + 1i, 1 + 1i])', _('Complex numbers can''t be paired.'));
asserts.checkerror('cplxpair([1 + 1i, 1 - 1i], [], 3)', _('Complex numbers can''t be paired.'));
asserts.checkerror('cplxpair(''a'')', _('Input must be numeric.'));
asserts.checkerror('cplxpair([1 + 1i, 1 - 1i], 2)', _('Tolerance must be a real scalar greater than or equal to 0 and less than 1.'));
asserts.checkerror('cplxpair([1 + 1i, 1 - 1i], [], 0)', _('Dimension must be a positive integer scalar.'));
%=============================================================================
