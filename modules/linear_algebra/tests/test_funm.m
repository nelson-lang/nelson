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
A = [1 2 3; 0.5 2 1; 0 1 3];
asserts.isapprox(funm(A, @exp), expm(A), 1e-13);
L = logm(A + 4 * eye(3));
asserts.istrue(norm(funm(A + 4 * eye(3), @log) - L, 1) <= 1e-13 * norm(L, 1));
S = funm(A, @sin);
Co = funm(A, @cos);
asserts.isapprox(S * S + Co * Co, eye(3), 1e-12);
asserts.isapprox(funm(A, @sinh) + funm(A, @cosh), expm(A), 1e-13);
asserts.istrue(isreal(funm(A, @exp)));
%=============================================================================
% close and repeated eigenvalues: one Taylor block
J = [2 1 0 0; 0 2 1 0; 0 0 2.05 1; 0 0 0 -1];
Q = [0.5 -0.5 -0.5 0.5; 0.5 0.5 0.5 0.5; 0.5 -0.5 0.5 -0.5; 0.5 0.5 -0.5 -0.5];
B = Q * J * Q';
[F, exitflag, output] = funm(B, @exp);
asserts.isapprox(F, expm(B), 1e-13);
asserts.isequal(exitflag, 0);
asserts.isequal(numel(output.ind), 2);
asserts.istrue(isfield(output, 'terms') && isfield(output, 'ord') && isfield(output, 'T'));
L = logm(B + 3 * eye(4));
asserts.istrue(norm(funm(B + 3 * eye(4), @log) - L, 1) <= 1e-12 * norm(L, 1));
%=============================================================================
% function with its derivatives, extra parameters
f = @(x, k) 2 ^ k * exp(2 * x);
asserts.isapprox(funm(B, f), expm(2 * B), 1e-13);
g = @(x, k, a) a ^ k * exp(a * x);
asserts.isapprox(funm(B, g, [], 3), expm(3 * B), 1e-13);
%=============================================================================
options.TolBlk = 10;
[F, exitflag, output] = funm(B, @exp, options);
asserts.isequal(numel(output.ind), 1);
asserts.isapprox(F, expm(B), 1e-13);
options = struct('MaxTerms', 2);
[F, exitflag] = funm(B, @exp, options);
asserts.isequal(exitflag, 1);
%=============================================================================
asserts.isapprox(funm(diag([1 2]), @exp), diag(exp([1 2])), 1e-15);
asserts.isequal(class(funm(single(A), @exp)), 'single');
asserts.isequal(funm([], @exp), []);
C = [1 2i; 0.5 -1];
asserts.isapprox(funm(C, @cos), (expm(1i * C) + expm(-1i * C)) / 2, 1e-13);
%=============================================================================
asserts.checkerror('funm(ones(2, 3), @exp)', sprintf(_('%s expected.'), 'Square matrix'));
asserts.checkerror('funm(ones(2), 3)', _('Second input argument must be a function handle.'));
%=============================================================================
