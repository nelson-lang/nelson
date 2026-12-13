%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
asserts.isequal(nargin('amd'), 2);
asserts.isequal(nargout('amd'), 1);
%=============================================================================
% arrowhead matrix: the natural order fills the factor completely
n = 30;
A = 10 * speye(n);
A(1, :) = 1;
A(:, 1) = 1;
A(1, 1) = 10;
p = amd(A);
asserts.isequal(size(p), [1 n]);
asserts.isequal(class(p), 'double');
asserts.isequal(sort(p), 1:n);
asserts.isequal(p(end), 1);
asserts.isequal(nnz(chol(A)), n * (n + 1) / 2);
asserts.isequal(nnz(chol(A(p, p))), 2 * n - 1);
%=============================================================================
% 5-point Laplacian on a 20 x 20 grid
k = 20;
e = ones(k, 1);
T = spdiags([-e 2*e -e], -1:1, k, k);
I = speye(k);
L = kron(T, I) + kron(I, T);
p = amd(L);
asserts.isequal(sort(p), 1:(k * k));
asserts.istrue(nnz(chol(L(p, p))) < nnz(chol(L)));
%=============================================================================
% only the pattern of A + A' matters
asserts.isequal(amd(triu(L)), p);
asserts.isequal(amd(tril(L)), p);
asserts.isequal(amd(L ~= 0), p);
asserts.isequal(amd(3 * L), p);
asserts.isequal(amd(L * (1 + 2i)), p);
asserts.isequal(amd(sparse(single(full(L)))), p);
asserts.isequal(amd(full(L)), p);
asserts.isequal(amd(single(full(L))), p);
asserts.isequal(amd(full(L) ~= 0), p);
%=============================================================================
% no structural diagonal
Z = sparse([0 1 0; 1 0 1; 0 1 0]);
asserts.isequal(sort(amd(Z)), [1 2 3]);
%=============================================================================
% small and empty matrices
asserts.isequal(amd(sparse(1)), 1);
asserts.isequal(amd(5), 1);
asserts.isequal(sort(amd(sparse([1 1; 1 1]))), [1 2]);
asserts.isequal(amd(speye(4)), [1 2 3 4]);
asserts.isequal(amd(zeros(3)), [1 2 3]);
asserts.isequal(size(amd(sparse(0, 0))), [1 0]);
asserts.isequal(size(amd([])), [1 0]);
%=============================================================================
% options
n = 100;
B = spdiags(ones(n, 3), -1:1, n, n);
B(5, :) = 1;
B(:, 5) = 1;
B(77, :) = 1;
B(:, 77) = 1;
B = B + 2 * n * speye(n);
p = amd(B);
asserts.isequal(sort(p), 1:n);
asserts.isequal(sort(p(end-1:end)), [5 77]);
asserts.isequal(amd(B, struct()), p);
asserts.isequal(amd(B, struct('dense', 10, 'aggressive', 1)), p);
asserts.isequal(amd(B, struct('aggressive', true)), p);
opts = struct();
opts.dense = 1;
p = amd(B, opts);
asserts.isequal(sort(p), 1:n);
asserts.isequal(p(end-1:end), [5 77]);
asserts.istrue(nnz(chol(B(p, p))) < nnz(chol(B)));
opts.aggressive = 0;
asserts.isequal(sort(amd(B, opts)), 1:n);
opts.dense = -1;
asserts.isequal(sort(amd(B, opts)), 1:n);
opts.dense = 1000;
asserts.isequal(sort(amd(B, opts)), 1:n);
opts = struct('unused', 3);
asserts.isequal(amd(B, opts), amd(B));
%=============================================================================
% dense rows of very different degrees: the sparsest dense row comes first
n = 400;
C = speye(n);
C(10, 1:200) = 1;
C(1:200, 10) = 1;
C(20, :) = 1;
C(:, 20) = 1;
p = amd(C, struct('dense', 1));
asserts.isequal(sort(p), 1:n);
asserts.isequal(p(end-1:end), [10 20]);
%=============================================================================
% errors
asserts.checkerror('p = amd(sparse(2, 3));', _('Matrix must be square.'));
asserts.checkerror('p = amd(ones(2, 3));', _('Matrix must be square.'));
asserts.checkerror('p = amd(speye(3), 3);', _('OPTS must be a scalar struct.'));
asserts.checkerror('p = amd(speye(3), struct(''dense'', {1, 2}));', _('OPTS must be a scalar struct.'));
asserts.checkerror('p = amd(speye(3), struct(''dense'', [1 2]));', _('OPTS.dense must be a real scalar.'));
asserts.checkerror('p = amd(speye(3), struct(''dense'', ''a''));', _('OPTS.dense must be a real scalar.'));
asserts.checkerror('p = amd(speye(3), struct(''aggressive'', [1 2]));', _('OPTS.aggressive must be a real scalar.'));
asserts.checkerror('p = amd(int8(eye(3)));', _('A floating-point or logical 2-D matrix expected.'));
asserts.checkerror('p = amd(''abc'');', _('A numeric or logical 2-D matrix expected.'));
asserts.checkerror('p = amd(ones(2, 2, 2));', sprintf(_('%s must be a 2-D matrix.'), 'Value'));
asserts.checkerror('p = amd();', _('Not enough input arguments.'));
asserts.checkerror('p = amd(speye(3), struct(), 1);', _('Too many input arguments.'));
%=============================================================================
