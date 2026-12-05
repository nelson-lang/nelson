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
A = sparse(1:200, 1:200, 1:200);
try
  d = eigs(A, 2);
catch ex
  skip_testsuite(strcmp(ex.message, _('ARPACK support is not available.')), ex.message);
  rethrow(ex);
end
%=============================================================================
% options after A, after k and after sigma; names are case-insensitive
d = eigs(A, 'MaxIterations', 500);
asserts.isapprox(d, (200:-1:195)', 1e-10);
d = eigs(A, 3, 'maxiterations', 500, 'SUBSPACEDIMENSION', 30);
asserts.isapprox(d, [200; 199; 198], 1e-10);
d = eigs(A, 2, 'sm', 'SubspaceDimension', 10);
asserts.isapprox(sort(d), [1; 2], 1e-10);
d = eigs(A, 2, 1.4, 'MaxIterations', 50);
asserts.isapprox(sort(d), [1; 2], 1e-10);
d = eigs(A, 3, "MaxIterations", 500);
asserts.isapprox(d, [200; 199; 198], 1e-10);
%=============================================================================
% the smallest allowed subspace: k + 1 for real symmetric, k + 2 otherwise
B = A + sparse(1, 200, 1, 200, 200);
[V, D, flag] = eigs(A, 3, 'SubspaceDimension', 4, 'MaxIterations', 5000);
asserts.isequal(flag, 0);
asserts.isapprox(diag(D), [200; 199; 198], 1e-8);
[V, D, flag] = eigs(B, 3, 'SubspaceDimension', 5, 'MaxIterations', 5000);
asserts.isequal(flag, 0);
asserts.isapprox(diag(D), [200; 199; 198], 1e-8);
d = eigs(A, 3, 'SubspaceDimension', 200);
asserts.isapprox(d, [200; 199; 198], 1e-10);
%=============================================================================
% a larger subspace makes a hard problem converge within few iterations
n = 2000;
S = sparse(1:n, 1:n, 1:n);
S(7, 7) = 10 * n;
[V, D, flag] = eigs(S, 3, 'MaxIterations', 5);
asserts.isequal(flag, 1);
[V, D, flag] = eigs(S, 3, 'MaxIterations', 5, 'SubspaceDimension', 200);
asserts.isequal(flag, 0);
asserts.isapprox(diag(D), [10 * n; n; n - 1], 1e-10);
%=============================================================================
% a loose tolerance converges within few iterations, with less accurate values
n = 500;
S = sparse(1:n, 1:n, 1:n);
S(7, 7) = 10 * n;
[V, D, flag] = eigs(S, 3, 'MaxIterations', 5);
asserts.isequal(flag, 1);
[V, D, flag] = eigs(S, 3, 'MaxIterations', 5, 'Tolerance', 1e-3);
asserts.isequal(flag, 0);
asserts.isapprox(diag(D), [10 * n; n; n - 1], 1e-2);
B2 = S + sparse(1, n, 1, n, n);
[V, D, flag] = eigs(B2, 3, 'MaxIterations', 5, 'tolerance', 1e-3);
asserts.isequal(flag, 0);
asserts.isapprox(real(diag(D)), [10 * n; n; n - 1], 1e-2);
d = eigs(A, 3, 'Tolerance', 1e-14, 'MaxIterations', 500);
asserts.isapprox(d, [200; 199; 198], 1e-12);
%=============================================================================
% StartVector: a vector close to the wanted eigenvectors converges within few iterations
e = zeros(n, 1);
e([7, n, n - 1]) = [1, 2, 3];
w = e + 1e-12;
[V, D, flag] = eigs(S, 3, 'MaxIterations', 2);
asserts.isequal(flag, 1);
[V, D, flag] = eigs(S, 3, 'MaxIterations', 2, 'StartVector', w);
asserts.isequal(flag, 0);
asserts.isapprox(diag(D), [10 * n; n; n - 1], 1e-10);
[V, D, flag] = eigs(S, 3, 'MaxIterations', 2, 'startvector', single(w'));
asserts.isequal(flag, 0);
[V, D, flag] = eigs(B2, 3, 'MaxIterations', 2, 'StartVector', w);
asserts.isequal(flag, 0);
asserts.isapprox(real(diag(D)), [10 * n; n; n - 1], 1e-10);
C = sparse(1:n, 1:n, (1:n) * (1 + 1i));
C(7, 7) = 10 * n;
[V, D, flag] = eigs(C, 3, 'MaxIterations', 2);
asserts.isequal(flag, 1);
[V, D, flag] = eigs(C, 3, 'MaxIterations', 2, 'StartVector', w * (1 + 2i));
asserts.isequal(flag, 0);
asserts.isapprox(diag(D), [10 * n; n * (1 + 1i); (n - 1) * (1 + 1i)], 1e-10);
% a fixed start vector gives reproducible results
[V1, D1] = eigs(S, 3, 'StartVector', ones(n, 1));
[V2, D2] = eigs(S, 3, 'StartVector', ones(n, 1));
asserts.isequal(V1, V2);
asserts.isequal(D1, D2);
%=============================================================================
% invalid option values
msg = sprintf(_('%s must be a nonzero finite numeric vector.'), 'StartVector');
assert_checkerror('eigs(S, 3, ''StartVector'', zeros(n, 1))', msg, 'Nelson:eigs:invalidStartVector');
assert_checkerror('eigs(S, 3, ''StartVector'', [ones(n - 1, 1); NaN])', msg, 'Nelson:eigs:invalidStartVector');
assert_checkerror('eigs(S, 3, ''StartVector'', ones(n, 2))', msg, 'Nelson:eigs:invalidStartVector');
assert_checkerror('eigs(S, 3, ''StartVector'', ''a'')', msg, 'Nelson:eigs:invalidStartVector');
assert_checkerror('eigs(S, 3, ''StartVector'', sparse(ones(n, 1)))', msg, 'Nelson:eigs:invalidStartVector');
msg = sprintf(_('%s must have %d elements.'), 'StartVector', n);
assert_checkerror('eigs(S, 3, ''StartVector'', ones(n - 1, 1))', msg, 'Nelson:eigs:startVectorSize');
msg = sprintf(_('%s must be real when the matrix is real.'), 'StartVector');
assert_checkerror('eigs(S, 3, ''StartVector'', 1i * ones(n, 1))', msg, 'Nelson:eigs:complexStartVector');
msg = _('Tolerance must be a positive real scalar.');
assert_checkerror('eigs(A, 3, ''Tolerance'', 0)', msg, 'Nelson:eigs:invalidTolerance');
assert_checkerror('eigs(A, 3, ''Tolerance'', -1e-6)', msg, 'Nelson:eigs:invalidTolerance');
assert_checkerror('eigs(A, 3, ''Tolerance'', Inf)', msg, 'Nelson:eigs:invalidTolerance');
assert_checkerror('eigs(A, 3, ''Tolerance'', [1e-6 1e-6])', msg, 'Nelson:eigs:invalidTolerance');
assert_checkerror('eigs(A, 3, ''Tolerance'', 1i)', msg, 'Nelson:eigs:invalidTolerance');
assert_checkerror('eigs(A, 3, ''Tolerance'', ''a'')', msg, 'Nelson:eigs:invalidTolerance');
msg = sprintf(_('%s must be a positive integer scalar.'), 'MaxIterations');
assert_checkerror('eigs(A, 3, ''MaxIterations'', 0)', msg, 'Nelson:eigs:invalidPositiveIntegerOption');
assert_checkerror('eigs(A, 3, ''MaxIterations'', 1.5)', msg, 'Nelson:eigs:invalidPositiveIntegerOption');
assert_checkerror('eigs(A, 3, ''MaxIterations'', [1 2])', msg, 'Nelson:eigs:invalidPositiveIntegerOption');
assert_checkerror('eigs(A, 3, ''MaxIterations'', NaN)', msg, 'Nelson:eigs:invalidPositiveIntegerOption');
msg = sprintf(_('%s must be a positive integer scalar.'), 'SubspaceDimension');
assert_checkerror('eigs(A, 3, ''SubspaceDimension'', ''a'')', msg, 'Nelson:eigs:invalidPositiveIntegerOption');
assert_checkerror('eigs(A, 3, ''SubspaceDimension'', -4)', msg, 'Nelson:eigs:invalidPositiveIntegerOption');
msg = sprintf(_('SubspaceDimension must be an integer between %d and %d.'), 4, 200);
assert_checkerror('eigs(A, 3, ''SubspaceDimension'', 3)', msg, 'Nelson:eigs:invalidSubspaceDimension');
assert_checkerror('eigs(A, 3, ''SubspaceDimension'', 201)', msg, 'Nelson:eigs:invalidSubspaceDimension');
msg = sprintf(_('SubspaceDimension must be an integer between %d and %d.'), 5, 200);
assert_checkerror('eigs(B, 3, ''SubspaceDimension'', 4)', msg, 'Nelson:eigs:invalidSubspaceDimension');
%=============================================================================
% malformed name-value lists
msg = _('Name-value arguments must be paired.');
assert_checkerror('eigs(A, 3, ''MaxIterations'')', msg, 'Nelson:eigs:nameValueNotPaired');
assert_checkerror('eigs(A, 3, ''lm'', ''MaxIterations'')', msg, 'Nelson:eigs:nameValueNotPaired');
assert_checkerror('eigs(A, 3, ''MaxIterations'', 10, ''SubspaceDimension'')', msg, 'Nelson:eigs:nameValueNotPaired');
msg = _('Unknown option: valid options are ''MaxIterations'', ''StartVector'', ''SubspaceDimension'' and ''Tolerance''.');
assert_checkerror('eigs(A, 3, ''LeftStartVector'', ones(200, 1))', msg, 'Nelson:eigs:unknownOption');
assert_checkerror('eigs(A, 3, ''Foo'', 1)', msg, 'Nelson:eigs:unknownOption');
assert_checkerror('eigs(A, 3, ''MaxIterations'', 10, ''Foo'', 1)', msg, 'Nelson:eigs:unknownOption');
assert_checkerror('eigs(A, 3, ''lm'', ''MaxIterations'', 10, 1, 2)', msg, 'Nelson:eigs:unknownOption');
%=============================================================================
