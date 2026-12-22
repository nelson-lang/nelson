%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
asserts.isequal(nargin('dmperm'), 1);
asserts.isequal(nargout('dmperm'), 6);
%=============================================================================
% permutation with a nonzero diagonal
asserts.isequal(dmperm([0 0 1; 1 0 0; 0 1 0]), [2 3 1]);
asserts.isequal(dmperm(sparse([0 0 1; 1 0 0; 0 1 0])), [2 3 1]);
asserts.isequal(dmperm([1 1; 1 0; 0 1]), [1 3]);
asserts.isequal(dmperm([1 0 1; 0 1 1]), [1 2 0]);
asserts.isequal(dmperm(zeros(3)), [0 0 0]);
asserts.isequal(dmperm([]), zeros(1, 0));
%=============================================================================
% block upper triangular form
A = [0 1 0 0 1 0; 1 0 0 1 0 0; 0 0 1 0 0 1; 1 0 0 1 0 1; 0 1 0 0 0 0; 0 0 1 0 0 0];
[p, q, r, s, cc, rr] = dmperm(A);
asserts.isequal(p, [2 4 1 5 3 6]);
asserts.isequal(q, [1 4 5 2 6 3]);
asserts.isequal(r, [1 3 4 5 6 7]);
asserts.isequal(s, r);
asserts.isequal(cc, [1 1 1 7 7]);
asserts.isequal(rr, [1 1 7 7 7]);
%=============================================================================
% rectangular and structurally singular matrices
[p, q, r, s, cc, rr] = dmperm([1 0 1; 0 1 1]);
asserts.isequal({p, q, r, s, cc, rr}, {[1 2], [3 1 2], [1 3], [1 4], [1 2 4 4 4], [1 3 3 3 3]});
[p, q, r, s, cc, rr] = dmperm([1 1 0; 0 0 0; 1 1 1]);
asserts.isequal({p, q, r, s, cc, rr}, {[1 3 2], [3 1 2], [1 3 4], [1 4 4], [1 2 4 4 4], [1 3 3 3 4]});
[p, q, r, s] = dmperm(zeros(3));
asserts.isequal({p, q, r, s}, {[1 2 3], [1 2 3], [1 1 4], [1 4 4]});
%=============================================================================
% properties on random matrices
rng(1);
for k = 1:20
  S = sprand(30, 30, 0.05 + k / 200) + speye(30);
  S = S(randperm(30), randperm(30));
  [p, q, r, s] = dmperm(S);
  asserts.isequal(sort(p), 1:30);
  asserts.isequal(sort(q), 1:30);
  B = full(S(p, q));
  asserts.istrue(all(diag(B) ~= 0));
  for b = 1:numel(r) - 1
    asserts.istrue(nnz(B(r(b + 1):end, s(b):s(b + 1) - 1)) == 0);
  end
end
%=============================================================================
asserts.checkerror('dmperm(int8(1))', _('A floating-point or logical 2-D matrix expected.'));
asserts.checkerror('dmperm(''a'')', _('A numeric or logical 2-D matrix expected.'));
%=============================================================================
