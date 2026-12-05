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
n = 500;
S = sparse(1:n, 1:n, 1:n);
S(7, 7) = 10 * n;
try
  s = eigs(S(1:10, 1:10), 2);
catch ex
  skip_testsuite(strcmp(ex.message, _('ARPACK support is not available.')), ex.message);
  rethrow(ex);
end
%=============================================================================
% options after A, after k and after which; names are case-insensitive
s = svds(S, 'MaxIterations', 500);
asserts.isapprox(s, [10 * n; (n:-1:n - 4)'], 1e-10);
s = svds(S, 3, 'maxiterations', 500, 'SUBSPACEDIMENSION', 30);
asserts.isapprox(s, [10 * n; n; n - 1], 1e-10);
s = svds(S, 3, 'largest', "SubspaceDimension", 30);
asserts.isapprox(s, [10 * n; n; n - 1], 1e-10);
%=============================================================================
% a very small iteration limit: only the isolated singular value converges
lastwarn('');
s = svds(S, 3, 'MaxIterations', 2);
[msg, id] = lastwarn();
asserts.isequal(id, 'Nelson:svds:notAllConverged');
asserts.isapprox(s(1), 10 * n, 1e-8);
asserts.istrue(all(isnan(s(2:3))));
[U, D, V, flag] = svds(S, 3, 'MaxIterations', 2);
asserts.isequal(flag, 1);
asserts.istrue(norm(S * V(:, 1) - U(:, 1) * D(1, 1)) < 1e-8 * n);
asserts.istrue(all(all(isnan(U(:, 2:3)))));
asserts.istrue(all(all(isnan(V(:, 2:3)))));
%=============================================================================
% a larger subspace makes it converge within the same iteration limit
[U, D, V, flag] = svds(S, 3, 'MaxIterations', 5);
asserts.isequal(flag, 1);
[U, D, V, flag] = svds(S, 3, 'MaxIterations', 5, 'SubspaceDimension', 100);
asserts.isequal(flag, 0);
asserts.isapprox(diag(D), [10 * n; n; n - 1], 1e-10);
asserts.istrue(norm(S * V - U * D) < 1e-8 * n);
%=============================================================================
% wide and tall matrices: SubspaceDimension is bounded by min(size(A))
R = S(:, 1:300);
[U, D, V, flag] = svds(R, 3, 'MaxIterations', 2);
asserts.isequal(flag, 1);
[U, D, V, flag] = svds(R', 3, 'SubspaceDimension', 300);
asserts.isequal(flag, 0);
asserts.isapprox(diag(D), [10 * n; 300; 299], 1e-10);
%=============================================================================
% complex matrices
C = sparse(1:n, 1:n, (1:n) * (1 + 1i));
C(7, 7) = 10 * n;
[U, D, V, flag] = svds(C, 3, 'MaxIterations', 2);
asserts.isequal(flag, 1);
dv = diag(D);
asserts.isapprox(dv(1), 10 * n, 1e-8);
asserts.istrue(all(isnan(dv(2:3))));
[U, D, V, flag] = svds(C, 3, 'MaxIterations', 5, 'SubspaceDimension', 100);
asserts.isequal(flag, 0);
asserts.isapprox(diag(D), [10 * n; n * sqrt(2); (n - 1) * sqrt(2)], 1e-10);
asserts.istrue(norm(C * V - U * D) < 1e-8 * n);
%=============================================================================
% a loose tolerance converges within few iterations, with less accurate values;
% Tolerance 0 selects the machine precision
[U, D, V, flag] = svds(S, 3, 'MaxIterations', 5, 'Tolerance', 1e-3);
asserts.isequal(flag, 0);
asserts.isapprox(diag(D), [10 * n; n; n - 1], 1e-2);
[U, D, V, flag] = svds(C, 3, 'MaxIterations', 5, 'Tolerance', 1e-3);
asserts.isequal(flag, 0);
asserts.isapprox(diag(D), [10 * n; n * sqrt(2); (n - 1) * sqrt(2)], 1e-2);
s = svds(S, 3, 'Tolerance', 0);
asserts.isapprox(s, [10 * n; n; n - 1], 1e-10);
%=============================================================================
% start vectors close to the wanted singular vectors converge within few iterations;
% the vector of the other side is mapped through A
e = zeros(n, 1);
e([7, n, n - 1]) = [1, 2, 3];
w = e + 1e-12;
[U, D, V, flag] = svds(S, 3, 'MaxIterations', 2, 'RightStartVector', w);
asserts.isequal(flag, 0);
asserts.isapprox(diag(D), [10 * n; n; n - 1], 1e-10);
[U, D, V, flag] = svds(S, 3, 'MaxIterations', 2, 'leftstartvector', w);
asserts.isequal(flag, 0);
wr = zeros(300, 1);
wr([7, 300, 299]) = 1;
wr = wr + 1e-12;
[U, D, V, flag] = svds(R', 3, 'MaxIterations', 2);
asserts.isequal(flag, 1);
[U, D, V, flag] = svds(R', 3, 'MaxIterations', 2, 'LeftStartVector', wr);
asserts.isequal(flag, 0);
asserts.isapprox(diag(D), [10 * n; 300; 299], 1e-10);
[U, D, V, flag] = svds(R', 3, 'MaxIterations', 2, 'RightStartVector', R * wr);
asserts.isequal(flag, 0);
[U, D, V, flag] = svds(C, 3, 'MaxIterations', 2, 'RightStartVector', w * (1 + 2i));
asserts.isequal(flag, 0);
asserts.isapprox(diag(D), [10 * n; n * sqrt(2); (n - 1) * sqrt(2)], 1e-10);
% fixed start vectors give reproducible results
[U1, D1, V1] = svds(S, 3, 'RightStartVector', ones(n, 1));
[U2, D2, V2] = svds(S, 3, 'RightStartVector', ones(n, 1));
asserts.isequal(U1, U2);
asserts.isequal(V1, V2);
%=============================================================================
% single precision input
s = svds(single(S), 2, 'SubspaceDimension', 30);
asserts.isequal(class(s), 'single');
asserts.isapprox(s, single([10 * n; n]), 1e-5);
%=============================================================================
% full matrices: the options are checked, then ignored by the dense decomposition
F = full(S(1:20, 1:20));
s = svds(F, 2, 'MaxIterations', 1, 'SubspaceDimension', 3);
asserts.isapprox(s, [10 * n; 20], 1e-10);
%=============================================================================
% invalid option values
msg = sprintf(_('%s must be a nonzero finite numeric vector.'), 'LeftStartVector');
assert_checkerror('svds(S, 3, ''LeftStartVector'', zeros(n, 1))', msg, 'Nelson:svds:invalidStartVector');
assert_checkerror('svds(F, 3, ''LeftStartVector'', [])', msg, 'Nelson:svds:invalidStartVector');
msg = sprintf(_('%s must have %d elements.'), 'LeftStartVector', n);
assert_checkerror('svds(R, 3, ''LeftStartVector'', ones(300, 1))', msg, 'Nelson:svds:startVectorSize');
msg = sprintf(_('%s must have %d elements.'), 'RightStartVector', 300);
assert_checkerror('svds(R, 3, ''RightStartVector'', ones(n, 1))', msg, 'Nelson:svds:startVectorSize');
msg = sprintf(_('%s must be real when the matrix is real.'), 'RightStartVector');
assert_checkerror('svds(S, 3, ''RightStartVector'', 1i * ones(n, 1))', msg, 'Nelson:svds:complexStartVector');
msg = _('Tolerance must be a nonnegative real scalar.');
assert_checkerror('svds(S, 3, ''Tolerance'', -1)', msg, 'Nelson:svds:invalidTolerance');
assert_checkerror('svds(S, 3, ''Tolerance'', NaN)', msg, 'Nelson:svds:invalidTolerance');
assert_checkerror('svds(F, 3, ''Tolerance'', ''a'')', msg, 'Nelson:svds:invalidTolerance');
msg = sprintf(_('%s must be a positive integer scalar.'), 'MaxIterations');
assert_checkerror('svds(S, 3, ''MaxIterations'', 0)', msg, 'Nelson:svds:invalidPositiveIntegerOption');
assert_checkerror('svds(F, 3, ''MaxIterations'', 1.5)', msg, 'Nelson:svds:invalidPositiveIntegerOption');
msg = sprintf(_('%s must be a positive integer scalar.'), 'SubspaceDimension');
assert_checkerror('svds(S, 3, ''SubspaceDimension'', ''a'')', msg, 'Nelson:svds:invalidPositiveIntegerOption');
msg = sprintf(_('SubspaceDimension must be an integer between %d and %d.'), 5, n);
assert_checkerror('svds(S, 3, ''SubspaceDimension'', 4)', msg, 'Nelson:svds:invalidSubspaceDimension');
assert_checkerror('svds(S, 3, ''SubspaceDimension'', n + 1)', msg, 'Nelson:svds:invalidSubspaceDimension');
assert_checkerror('svds(C, 3, ''SubspaceDimension'', 4)', msg, 'Nelson:svds:invalidSubspaceDimension');
msg = sprintf(_('SubspaceDimension must be an integer between %d and %d.'), 5, 300);
assert_checkerror('svds(R, 3, ''SubspaceDimension'', 301)', msg, 'Nelson:svds:invalidSubspaceDimension');
%=============================================================================
% malformed name-value lists
msg = _('Name-value arguments must be paired.');
assert_checkerror('svds(S, 3, ''MaxIterations'')', msg, 'Nelson:svds:nameValueNotPaired');
assert_checkerror('svds(S, 3, ''largest'', ''MaxIterations'')', msg, 'Nelson:svds:nameValueNotPaired');
msg = _('Unknown option: valid options are ''LeftStartVector'', ''MaxIterations'', ''RightStartVector'', ''SubspaceDimension'' and ''Tolerance''.');
assert_checkerror('svds(S, 3, ''StartVector'', ones(n, 1))', msg, 'Nelson:svds:unknownOption');
assert_checkerror('svds(S, 3, ''Foo'', 1)', msg, 'Nelson:svds:unknownOption');
assert_checkerror('svds(F, 3, ''MaxIterations'', 10, ''Foo'', 1)', msg, 'Nelson:svds:unknownOption');
%=============================================================================
