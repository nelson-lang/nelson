%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
asserts.isequal(nargin('colamd'), 2);
asserts.isequal(nargout('colamd'), 2);
%=============================================================================
% one dense column: the natural order fills the factor of S' * S completely
n = 30;
S = speye(n);
S(:, 1) = 1;
p = colamd(S);
asserts.isequal(size(p), [1 n]);
asserts.isequal(class(p), 'double');
asserts.isequal(sort(p), 1:n);
asserts.isequal(nnz(chol(S' * S)), n * (n + 1) / 2);
asserts.isequal(nnz(chol(S(:, p)' * S(:, p))), 2 * n - 1);
%=============================================================================
% 5-point Laplacian on a 20 x 20 grid
k = 20;
e = ones(k, 1);
T = spdiags([-e 2*e -e], -1:1, k, k);
I = speye(k);
L = kron(T, I) + kron(I, T);
p = colamd(L);
asserts.isequal(sort(p), 1:(k * k));
asserts.istrue(nnz(chol(L(:, p)' * L(:, p))) < nnz(chol(L' * L)));
%=============================================================================
% only the pattern matters
asserts.isequal(colamd(L ~= 0), p);
asserts.isequal(colamd(3 * L), p);
asserts.isequal(colamd(L * (1 + 2i)), p);
asserts.isequal(colamd(sparse(single(full(L)))), p);
asserts.isequal(colamd(full(L)), p);
asserts.isequal(colamd(single(full(L))), p);
asserts.isequal(colamd(full(L) ~= 0), p);
%=============================================================================
% statistics of a valid matrix
[p, stats] = colamd(L);
asserts.isequal(size(stats), [1 20]);
asserts.isequal(class(stats), 'double');
asserts.isequal(stats(1:2), [0 0]);
asserts.istrue(stats(3) >= 0);
asserts.isequal(stats(4:20), zeros(1, 17));
%=============================================================================
% rectangular matrix with a dense row and a dense column
m = 40;
n = 25;
R = double(sparse(mod((1:m)' * (1:n), 11) == 1));
R(3, :) = 1;
R(:, 7) = 1;
[p, stats] = colamd(R);
asserts.isequal(sort(p), 1:n);
asserts.isequal(stats(1:2), [0 0]);
asserts.isequal(colamd(R, []), p);
asserts.isequal(colamd(R, 10), p);
asserts.isequal(colamd(R, [10 10]), p);
asserts.isequal(colamd(R, [10 10 0]), p);
asserts.isequal(colamd(R, [10; 10; 0]), p);
asserts.isequal(colamd(R, single([10 10])), p);
asserts.isequal(colamd(R, int32([10 10])), p);
% only the completely dense column is removed and ordered last
[p, stats] = colamd(R, [-1 -1]);
asserts.isequal(sort(p), 1:n);
asserts.isequal(p(end), 7);
asserts.isequal(stats(2), 1);
% small knobs: rows and columns with more than 16 entries are dense
[p, stats] = colamd(R, [0.5 0.5]);
asserts.isequal(sort(p), 1:n);
asserts.isequal(p(end), 7);
asserts.istrue(stats(1) >= 1);
asserts.istrue(stats(2) >= 1);
asserts.isequal(stats(4:20), zeros(1, 17));
asserts.isequal(colamd(full(R), [0.5 0.5]), p);
% third knob: the knobs and the statistics are printed
txt = evalc('p = colamd(R, [10 10 1]);');
asserts.istrue(contains(txt, 'colamd: knobs(1) = 10'));
asserts.istrue(contains(txt, 'colamd: knobs(2) = 10'));
asserts.istrue(contains(txt, 'rows ignored: 0'));
txt = evalc('p = colamd(R, [10 10 0]);');
asserts.isequal(strtrim(txt), '');
%=============================================================================
% more rows than columns and more columns than rows
asserts.isequal(sort(colamd(R')), 1:m);
asserts.isequal(sort(colamd(sparse(ones(2, 5)))), 1:5);
asserts.isequal(sort(colamd(sparse(ones(5, 2)))), 1:2);
%=============================================================================
% empty columns are ordered last, in their natural order
E = sparse([1 2 3], [2 4 5], [1 1 1], 3, 6);
p = colamd(E);
asserts.isequal(sort(p), 1:6);
asserts.isequal(p(end-2:end), [1 3 6]);
%=============================================================================
% small and empty matrices
asserts.isequal(colamd(sparse(1)), 1);
asserts.isequal(colamd(5), 1);
asserts.isequal(colamd(zeros(2, 3)), [1 2 3]);
asserts.isequal(colamd(sparse(0, 3)), [1 2 3]);
asserts.isequal(size(colamd(sparse(0, 0))), [1 0]);
asserts.isequal(size(colamd(sparse(3, 0))), [1 0]);
[p, stats] = colamd(sparse(3, 0));
asserts.isequal(stats, zeros(1, 20));
%=============================================================================
% errors
asserts.checkerror('p = colamd(speye(3), ''a'');', _('KNOBS must be a real numeric vector.'));
asserts.checkerror('p = colamd(speye(3), [1 + i, 2]);', _('KNOBS must be a real numeric vector.'));
asserts.checkerror('p = colamd(speye(3), ones(2, 2));', _('KNOBS must be a real numeric vector.'));
asserts.checkerror('p = colamd(int8(eye(3)));', _('A floating-point or logical 2-D matrix expected.'));
asserts.checkerror('p = colamd(''abc'');', _('A numeric or logical 2-D matrix expected.'));
asserts.checkerror('p = colamd(ones(2, 2, 2));', sprintf(_('%s must be a 2-D matrix.'), 'Value'));
asserts.checkerror('p = colamd();', _('Not enough input arguments.'));
asserts.checkerror('p = colamd(speye(3), [10 10], 1);', _('Too many input arguments.'));
%=============================================================================
