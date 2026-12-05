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
%=============================================================================
% easy problem: every eigenvalue converges, flag is 0 and no warning
A = sparse([4 1 0; 1 3 0; 0 0 2]);
try
  d = eigs(A, 2);
catch ex
  skip_testsuite(strcmp(ex.message, _('ARPACK support is not available.')), ex.message);
  rethrow(ex);
end
lastwarn('');
[V, D, flag] = eigs(A, 2);
asserts.isequal(flag, 0);
asserts.isequal(lastwarn(), '');
asserts.isapprox(diag(D), [4.618033988749895; 2.381966011250105], 1e-12);
[U, S, W, flag] = svds(A, 2);
asserts.isequal(flag, 0);
asserts.isapprox(A * W, U * S, 1e-12);
%=============================================================================
% the largest eigenvalue is isolated, the next ones are relatively close:
% with a very small iteration limit only the isolated one converges.
n = 500;
S = sparse(1:n, 1:n, 1:n);
S(7, 7) = 10 * n;
%=============================================================================
% without flag: converged values first, NaN for the others, and a warning
lastwarn('');
d = eigs(S, 3, 'MaxIterations', 2);
[msg, id] = lastwarn();
asserts.isequal(id, 'Nelson:eigs:notAllConverged');
asserts.isequal(msg, sprintf(_('Only %d of the %d requested eigenvalues converged. Eigenvalues that did not converge are NaN.'), 1, 3));
asserts.isequal(size(d), [3 1]);
asserts.isapprox(d(1), 10 * n, 1e-8);
asserts.istrue(all(isnan(d(2:3))));
%=============================================================================
% with flag: same values, flag is 1 and no warning
lastwarn('');
[V, D, flag] = eigs(S, 3, 'MaxIterations', 2);
asserts.isequal(flag, 1);
asserts.isequal(lastwarn(), '');
asserts.isequal(size(V), [n 3]);
asserts.isequal(size(D), [3 3]);
dv = diag(D);
asserts.isequal(isnan(dv), isnan(d));
asserts.istrue(all(all(isnan(V(:, 2:3)))));
asserts.istrue(norm(S * V(:, 1) - V(:, 1) * D(1, 1)) < 1e-8 * n);
%=============================================================================
% the default iteration limit is enough for the same problem
[V, D, flag] = eigs(S, 3);
asserts.isequal(flag, 0);
asserts.isapprox(diag(D), [10 * n; n; n - 1], 1e-10);
%=============================================================================
% real nonsymmetric solver
B = S + sparse(1, n, 1, n, n);
[V, D, flag] = eigs(B, 3, 'MaxIterations', 2);
asserts.isequal(flag, 1);
dv = diag(D);
asserts.isapprox(dv(1), 10 * n, 1e-8);
asserts.istrue(all(isnan(dv(2:3))));
asserts.istrue(norm(B * V(:, 1) - V(:, 1) * D(1, 1)) < 1e-8 * n);
%=============================================================================
% complex solver
C = sparse(1:n, 1:n, (1:n) * (1 + 1i));
C(7, 7) = 10 * n;
[V, D, flag] = eigs(C, 3, 'MaxIterations', 2);
asserts.isequal(flag, 1);
dv = diag(D);
asserts.isapprox(real(dv(1)), 10 * n, 1e-8);
asserts.istrue(abs(imag(dv(1))) < 1e-8 * n);
asserts.istrue(all(isnan(dv(2:3))));
asserts.istrue(norm(C * V(:, 1) - V(:, 1) * D(1, 1)) < 1e-8 * n);
%=============================================================================
% complex Hermitian solver
H = sparse(1:n, 1:n, 1:n) + 1i * sparse(1, 2, 1, n, n);
H = H + H';
H(7, 7) = 10 * n;
[V, D, flag] = eigs(H, 3, 'MaxIterations', 2);
asserts.isequal(flag, 1);
dv = diag(D);
asserts.isapprox(real(dv(1)), 10 * n, 1e-8);
asserts.istrue(abs(imag(dv(1))) < 1e-8 * n);
asserts.istrue(all(isnan(dv(2:3))));
asserts.istrue(norm(H * V(:, 1) - V(:, 1) * D(1, 1)) < 1e-8 * n);
%=============================================================================
