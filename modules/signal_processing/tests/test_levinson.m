%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% first order autoregressive process: r(k) = rho ^ k
rho = 0.5;
r = rho .^ (0:3);
[a, e, k] = levinson(r);
asserts.isapprox(a, [1, -rho, 0, 0], 1e-15, 1e-15);
asserts.isapprox(e, 1 - rho ^ 2, 1e-15, 1e-15);
asserts.isapprox(k, [-rho; 0; 0], 1e-15, 1e-15);
asserts.isequal(size(a), [1 4]);
asserts.isequal(size(k), [3 1]);
%=============================================================================
% the coefficients solve the normal equations
r = [1 0.5 0.2 0.05];
[a, e, k] = levinson(r, 3);
R = toeplitz(r(1:3));
REF = [1, (-R \ r(2:4).').'];
asserts.isapprox(a, REF, 1e-14, 1e-14);
asserts.isapprox(e, r * a.', 1e-14, 1e-14);
asserts.isapprox(k(end), a(end), 1e-15, 1e-15);
asserts.istrue(all(abs(k) < 1));
%=============================================================================
% a column vector gives the same result as a row vector
[a2, e2, k2] = levinson(r.', 3);
asserts.isequal(a2, a);
asserts.isequal(e2, e);
asserts.isequal(k2, k);
%=============================================================================
% lower order: prefix of the autocorrelation sequence
[a, e, k] = levinson(r, 2);
[aref, eref, kref] = levinson(r(1:3));
asserts.isequal(a, aref);
asserts.isequal(e, eref);
asserts.isequal(k, kref);
asserts.isequal(levinson(r, []), levinson(r));
%=============================================================================
% order zero
[a, e, k] = levinson(5, 0);
asserts.isequal(a, 1);
asserts.isequal(e, 5);
asserts.isequal(size(k), [0 1]);
%=============================================================================
% complex (Hermitian) autocorrelation sequence
r = [2, 0.5 + 0.3i, 0.1 - 0.2i, 0.05 + 0.01i];
[a, e, k] = levinson(r);
R = zeros(3, 3);
for i = 1:3
  for j = 1:3
    if i >= j
      R(i, j) = r(i - j + 1);
    else
      R(i, j) = conj(r(j - i + 1));
    end
  end
end
REF = [1, (-R \ r(2:4).').'];
asserts.isapprox(a, REF, 1e-14, 1e-14);
asserts.istrue(isreal(e));
asserts.isapprox(e, real(r(1) + sum(a(2:4) .* conj(r(2:4)))), 1e-14, 1e-14);
asserts.isapprox(e, r(1) * prod(1 - abs(k) .^ 2), 1e-14, 1e-14);
%=============================================================================
% matrix: one sequence per column, one row of coefficients per column
r1 = [1; 0.5; 0.2; 0.05];
r2 = [3; -1; 0.4; 0.1];
[a, e, k] = levinson([r1, r2], 2);
asserts.isequal(size(a), [2 3]);
asserts.isequal(size(e), [2 1]);
asserts.isequal(size(k), [2 2]);
[a1, e1, k1] = levinson(r1, 2);
[a2, e2, k2] = levinson(r2, 2);
asserts.isequal(a, [a1; a2]);
asserts.isequal(e, [e1; e2]);
asserts.isequal(k, [k1, k2]);
%=============================================================================
% classes
[a, e, k] = levinson(single([1 0.5 0.25]));
asserts.isequal(class(a), 'single');
asserts.isequal(class(e), 'single');
asserts.isequal(class(k), 'single');
asserts.isapprox(a, single([1 -0.5 0]), 1e-6, 1e-6);
a = levinson(int8([4 2 1]));
asserts.isequal(class(a), 'double');
asserts.isapprox(a, [1 -0.5 0], 1e-15, 1e-15);
%=============================================================================
% a sequence that is not a valid autocorrelation gives NaN
a = levinson([1 1 1]);
asserts.istrue(any(isnan(a)));
%=============================================================================
asserts.checkerror('levinson([])', _('Autocorrelation input must be nonempty.'));
asserts.checkerror('levinson(''abc'')', _('Input arguments must be numeric.'));
asserts.checkerror('levinson(1:3, 5)', _('Model order must be less than the length of the autocorrelation sequence.'));
asserts.checkerror('levinson(1:3, 1.5)', _('Model order must be a nonnegative integer scalar.'));
asserts.checkerror('levinson(1:3, -1)', _('Model order must be a nonnegative integer scalar.'));
asserts.checkerror('levinson(ones(2, 2, 2))', _('Autocorrelation input must be a vector or a matrix.'));
asserts.checkerror('levinson(sparse([1 2 3]))', _('Sparse inputs are not supported.'));
%=============================================================================
