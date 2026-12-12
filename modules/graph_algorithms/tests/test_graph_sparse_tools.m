%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% matchpairs
C = [600 670 960 560; 900 280 970 540; 310 350 950 820; 325 290 600 540];
asserts.isequal(matchpairs(C, 1000), [3 1; 2 2; 4 3; 1 4]);
C = [84 93 35 97 97 22 82 13; 92 67 59 24 54 48 97 87; 21 18 97 98 82 93 69 94];
[M, uR, uC] = matchpairs(C, 1e4);
asserts.isequal(M, [3 2; 2 4; 1 8]);
asserts.isequal(size(uR), [0 1]);
asserts.isequal(uC, [1; 3; 5; 6; 7]);
P = [5.7 6.3 3.1 4.8 3.5; 5.8 6.4 3.3 4.7 3.2; 5.7 6.3 3.2 4.9 3.4];
[M, uR, uC] = matchpairs(P, 0, 'max');
asserts.isequal(M, [1 1; 2 2; 3 4]);
asserts.isequal(uC, [3; 5]);
asserts.isapprox(sum(P(sub2ind(size(P), M(:, 1), M(:, 2)))), 17, 1e-12);
% matching a pair costs more than leaving both unmatched
[M, uR, uC] = matchpairs([10 1; 1 10], 2);
asserts.isequal(M, [2 1; 1 2]);
[M, uR, uC] = matchpairs([10 10; 10 10], 2);
asserts.isequal(size(M), [0 2]);
asserts.isequal(uR, [1; 2]);
% NaN forbids a pair
asserts.isequal(matchpairs([NaN 1; 1 NaN], 100), [2 1; 1 2]);
%=============================================================================
% etree
A = diag(ones(1, 7)) + diag(ones(1, 6), 1) + diag(ones(1, 6), -1);
asserts.isequal(etree(A), [2 3 4 5 6 7 0]);
a = ones(3);
b = zeros(3);
B = [a b; b a];
asserts.isequal(etree(B), [2 3 0 5 6 0]);
asserts.isequal(etree(sparse(B), 'lo'), [2 3 0 5 6 0]);
[p, q] = etree(B);
asserts.isequal(q, [1 2 3 4 5 6]);
% column tree is the tree of A'*A
R = [1 0 1 0; 0 1 0 0; 1 0 0 1; 0 0 0 1];
asserts.isequal(etree(R, 'col'), etree(double(R' * R ~= 0)));
asserts.isequal(etree(R, 'row'), etree(double(R * R' ~= 0)));
% postorder: children before their parent
[p, q] = etree([1 0 1 0; 0 1 1 0; 1 1 1 1; 0 0 1 1]);
asserts.isequal(p, [3 3 4 0]);
asserts.isequal(q, [1 2 3 4]);
%=============================================================================
% dmperm
A = [1 0 0; 1 1 0; 0 0 0];
p = dmperm(A);
asserts.isequal(numel(p), 3);
asserts.isequal(nnz(p), 2);
asserts.isequal(p(3), 0);
for trial = 1:30
  A = sprand(12, 12, 0.15) + speye(12) * (trial > 15);
  [p, q, r, s, cc, rr] = dmperm(A);
  asserts.isequal(sort(p), 1:12);
  asserts.isequal(sort(q), 1:12);
  asserts.isequal(r(1), 1);
  asserts.isequal(r(end), 13);
  asserts.isequal(s(end), 13);
  asserts.isequal([cc(1) cc(end) rr(1) rr(end)], [1 13 1 13]);
  % block upper triangular: no entry below the diagonal blocks
  [i, j] = find(A(p, q));
  rowBlock = zeros(1, 12);
  colBlock = zeros(1, 12);
  for k = 1:numel(r) - 1
    rowBlock(r(k):r(k + 1) - 1) = k;
    colBlock(s(k):s(k + 1) - 1) = k;
  end
  asserts.istrue(all(rowBlock(i) <= colBlock(j)));
  % matching size = structural rank
  asserts.isequal(nnz(dmperm(A)), sprank(A));
end
% a square matrix of full structural rank: zero-free diagonal
A = sparse([1 2 3 3 4 4], [2 3 1 4 4 1], 1, 4, 4);
[p, q] = dmperm(A);
asserts.istrue(all(diag(A(p, q)) ~= 0));
%=============================================================================
% gplot
A = [0 1 1; 1 0 0; 1 0 0];
xy = [0 0; 1 0; 0 1];
[X, Y] = gplot(A, xy);
asserts.isequal(size(X), [12 1]);
% segments ordered by the larger of their two node indices
asserts.isequal(X(1:6), [1; 0; NaN; 0; 1; NaN]);
asserts.isequal(isnan(X), isnan(Y));
%=============================================================================
% treelayout
[x, y, h, s] = treelayout([0 1 1 2 2]);
asserts.isequal(h, 2);
asserts.isapprox(x, [0.5 0.375 0.75 0.25 0.5], 1e-12);
asserts.isequal(y(4) < y(2), true);
asserts.isequal(y(2) < y(1), true);
asserts.isequal(y(4), y(5));
asserts.istrue(all(x > 0 & x < 1 & y > 0 & y < 1));
asserts.isequal(s, 1);
[x, y, h, s] = treelayout([2 3 0]);
asserts.isequal(h, 2);
asserts.isequal(x, [0.5 0.5 0.5]);
asserts.isequal(s, 3);
[x, y, h, s] = treelayout([0 0 1]);
asserts.isequal(s, 0);
%=============================================================================
