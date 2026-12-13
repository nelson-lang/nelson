%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% distinct real poles, with direct terms
b = [1 -1.5 0.7 0.2];
a = [1 -0.9 0.2];
[r, p, k] = residuez(b, a);
asserts.isequal(size(r), [2 1]);
asserts.isequal(size(p), [2 1]);
asserts.isequal(size(k), [1 2]);
asserts.isapprox(r, [12; -19], 1e-12, 1e-12);
asserts.isapprox(p, [0.5; 0.4], 1e-13, 1e-13);
asserts.isapprox(k, [8 1], 1e-12, 1e-12);
%=============================================================================
% the expansion and the transfer function have the same values
x = [0.3, -0.7 + 0.2i, 1.9];
H = polyval(fliplr(b), x) ./ polyval(fliplr(a), x);
E = k(1) + k(2) * x;
for j = 1:2
  E = E + r(j) ./ (1 - p(j) * x);
end
asserts.isapprox(E, H, 1e-12, 1e-12);
%=============================================================================
% and back
[b2, a2] = residuez(r, p, k);
asserts.isequal(size(b2), [1 4]);
asserts.isequal(size(a2), [1 3]);
asserts.isapprox(b2, b, 1e-12, 1e-12);
asserts.isapprox(a2, a, 1e-13, 1e-13);
%=============================================================================
% strictly proper function: no direct term
[r, p, k] = residuez(1, [1 -1.5 0.5]);
asserts.isapprox(r, [2; -1], 1e-13, 1e-13);
asserts.isapprox(p, [1; 0.5], 1e-13, 1e-13);
asserts.istrue(isempty(k));
%=============================================================================
% the denominator is normalized by its first coefficient
[r, p, k] = residuez(2, [2 -3 1]);
asserts.isapprox(r, [2; -1], 1e-13, 1e-13);
asserts.isapprox(p, [1; 0.5], 1e-13, 1e-13);
%=============================================================================
% complex conjugate poles
b = [1 0.5];
a = [1 -1 0.5];
[r, p, k] = residuez(b, a);
asserts.isapprox(sort(imag(p)), [-0.5; 0.5], 1e-13, 1e-13);
asserts.isapprox(real(p), [0.5; 0.5], 1e-13, 1e-13);
asserts.isapprox(r(1), conj(r(2)), 1e-13, 1e-13);
asserts.isapprox(sum(r), 1, 1e-13, 1e-13);
[b2, a2] = residuez(r, p, k);
asserts.istrue(isreal(b2));
asserts.istrue(isreal(a2));
asserts.isapprox(b2, b, 1e-13, 1e-13);
asserts.isapprox(a2, a, 1e-13, 1e-13);
%=============================================================================
% multiple pole: residues of 1 / (1 - p / z) ^ j, j = 1, 2, 3
[r, p, k] = residuez([2 3 4], [1 3 3 1]);
asserts.isapprox(p, [-1; -1; -1], 1e-4, 1e-4);
asserts.isapprox(r, [4; -5; 3], 1e-6, 1e-6);
asserts.istrue(isempty(k));
[b2, a2] = residuez([4; -5; 3], [-1; -1; -1], []);
asserts.isapprox(b2, [2 3 4], 1e-13, 1e-13);
asserts.isapprox(a2, [1 3 3 1], 1e-13, 1e-13);
%=============================================================================
% multiple pole and simple pole, by decreasing magnitude
a = conv(conv([1 -0.5], [1 -0.5]), [1 0.3]);
[r, p, k] = residuez([1 1], a);
asserts.isapprox(p, [0.5; 0.5; -0.3], 1e-6, 1e-6);
x = [0.3, -0.7 + 0.2i, 1.9];
H = polyval([1 1], x) ./ polyval(fliplr(a), x);
E = r(1) ./ (1 - p(1) * x) + r(2) ./ (1 - p(2) * x) .^ 2 + r(3) ./ (1 - p(3) * x);
asserts.isapprox(E, H, 1e-6, 1e-6);
%=============================================================================
% polynomial: only direct terms
[r, p, k] = residuez([1 2 3], 2);
asserts.istrue(isempty(r));
asserts.istrue(isempty(p));
asserts.isapprox(k, [0.5 1 1.5], 1e-15, 1e-15);
[b2, a2] = residuez([], [], [0.5 1 1.5]);
asserts.isapprox(b2, [0.5 1 1.5], 1e-15, 1e-15);
asserts.isequal(a2, 1);
%=============================================================================
asserts.checkerror('residuez([1 2], [0 1 2])', _('First denominator coefficient must be nonzero.'));
asserts.checkerror('residuez([1 2], ''a'')', _('Denominator coefficients must be a numeric vector.'));
asserts.checkerror('residuez([1 2; 3 4], [1 2])', _('Numerator coefficients must be a numeric vector.'));
asserts.checkerror('residuez([1 2 3], [1 2], 1)', _('Residues and poles must have the same length.'));
%=============================================================================
