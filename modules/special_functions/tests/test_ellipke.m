%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
asserts.isequal(nargin('ellipke'), 2)
asserts.isequal(nargout('ellipke'), 2)
%=============================================================================
% closed-form and tabulated values
[K, E] = ellipke(0);
asserts.isapprox(K, pi / 2, 1e-15);
asserts.isapprox(E, pi / 2, 1e-15);
%=============================================================================
[K, E] = ellipke(0.5);
asserts.isapprox(K, 1.8540746773013719, 1e-14);
asserts.isapprox(E, 1.3506438810476755, 1e-14);
% K(1/2) = gamma(1/4)^2 / (4 * sqrt(pi))
asserts.isapprox(K, gamma(0.25) ^ 2 / (4 * sqrt(pi)), 1e-14);
%=============================================================================
[K, E] = ellipke([0.1 0.9]);
asserts.isapprox(K, [1.6124413487202192, 2.5780921133481732], 1e-14);
asserts.isapprox(E, [1.5307576368977633, 1.1047747327040733], 1e-14);
%=============================================================================
K = ellipke(0.25);
asserts.isapprox(K, 1.6857503548125961, 1e-14);
%=============================================================================
% limits
[K, E] = ellipke(1);
asserts.isequal(K, Inf);
asserts.isequal(E, 1);
[K, E] = ellipke(NaN);
asserts.istrue(isnan(K));
asserts.istrue(isnan(E));
%=============================================================================
% Legendre relation: E(m) K(1-m) + E(1-m) K(m) - K(m) K(1-m) = pi / 2
m = linspace(0.01, 0.99, 197);
[K1, E1] = ellipke(m);
[K2, E2] = ellipke(1 - m);
asserts.istrue(max(abs(E1 .* K2 + E2 .* K1 - K1 .* K2 - pi / 2)) < 1e-13);
%=============================================================================
% definition, by quadrature
m = 0.7;
[K, E] = ellipke(m);
asserts.isapprox(K, integral(@(t) 1 ./ sqrt(1 - m * sin(t) .^ 2), 0, pi / 2), 1e-9);
asserts.isapprox(E, integral(@(t) sqrt(1 - m * sin(t) .^ 2), 0, pi / 2), 1e-9);
%=============================================================================
% K increases and E decreases with the parameter
m = linspace(0, 0.999, 500);
[K, E] = ellipke(m);
asserts.istrue(all(diff(K) > 0));
asserts.istrue(all(diff(E) < 0));
%=============================================================================
% size and class
M = reshape(linspace(0, 1, 24), 2, 3, 4);
[K, E] = ellipke(M);
asserts.isequal(size(K), [2 3 4]);
asserts.isequal(size(E), [2 3 4]);
asserts.isequal(class(K), 'double');
asserts.isequal(K(end), Inf);
asserts.isequal(E(end), 1);
%=============================================================================
[K, E] = ellipke(single([0.1 0.5]));
asserts.isequal(class(K), 'single');
asserts.isequal(class(E), 'single');
asserts.isapprox(K, single([1.6124413, 1.8540747]), 1e-6);
asserts.isapprox(E, single([1.5307576, 1.3506439]), 1e-6);
%=============================================================================
[K, E] = ellipke(zeros(0, 3));
asserts.isequal(size(K), [0 3]);
asserts.isequal(size(E), [0 3]);
%=============================================================================
% tolerance
[K, E] = ellipke(0.5, eps);
asserts.isapprox(K, 1.8540746773013719, 1e-14);
[K, E] = ellipke(0.5, 1e-3);
asserts.istrue(abs(K - 1.8540746773013719) < 1e-3);
asserts.istrue(abs(E - 1.3506438810476755) < 1e-3);
asserts.istrue(abs(K - 1.8540746773013719) > 1e-9);
% the number of steps is set by the slowest element of the array
K = ellipke([0.5 0.999], 1e-3);
asserts.isapprox(K(1), 1.8540746773013719, 1e-12);
%=============================================================================
% errors
asserts.checkerror('K = ellipke(1.5);', _('M must be in the range 0 <= M <= 1.'));
asserts.checkerror('K = ellipke(-0.1);', _('M must be in the range 0 <= M <= 1.'));
asserts.checkerror('K = ellipke(0.5 + i);', _('Input argument must be dense and real.'));
asserts.checkerror('K = ellipke(sparse(0.5));', _('Input argument must be dense and real.'));
asserts.checkerror('K = ellipke(0.5, -1);', _('TOL must be a real nonnegative scalar.'));
asserts.checkerror('K = ellipke(0.5, [1 2]);', _('TOL must be a real nonnegative scalar.'));
asserts.checkerror('K = ellipke();', _('Not enough input arguments.'));
asserts.checkerror('K = ellipke(0.5, eps, 3);', _('Too many input arguments.'));
%=============================================================================
