%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
A = [4 1; 2 3];
b = [1 2; 3 4];
D = decomposition(A);
asserts.isequal(D.Type, 'lu');
asserts.isequal(D.MatrixSize, [2 2]);
asserts.isapprox(D \ b, A \ b, 1e-14);
asserts.isapprox(b / D, b / A, 1e-14);
asserts.isapprox(D' \ b, A' \ b, 1e-14);
asserts.isapprox((2 * D) \ b, (2 * A) \ b, 1e-14);
asserts.isapprox((-D / 4) \ b, (-A / 4) \ b, 1e-14);
%=============================================================================
% every type gives the same solution
S = [4 1 2; 1 5 3; 2 3 9];
b = [1; 2; 3];
for type = {'auto', 'lu', 'qr', 'chol'}
  asserts.isapprox(decomposition(S, type{1}) \ b, S \ b, 1e-14);
  asserts.isapprox(decomposition(sparse(S), type{1}) \ b, S \ b, 1e-14);
end
asserts.isapprox(decomposition(S, 'chol', 'upper') \ b, S \ b, 1e-14);
asserts.isapprox(decomposition([1 2; 3 4], 'triangular', 'upper') \ [1; 2], [0; 0.5], 1e-14);
asserts.isapprox(decomposition(diag([2 4]), 'diagonal') \ [1; 2], [0.5; 0.5], 1e-14);
C = [1+2i, 2; 3, 4];
asserts.isapprox(decomposition(C)' \ [1; 2], C' \ [1; 2], 1e-14);
asserts.isequal(class(decomposition(single(S)) \ b), 'single');
%=============================================================================
% least squares and rank
D = decomposition([1 2; 3 4; 5 6]);
asserts.isequal(D.Type, 'qr');
asserts.isapprox(D \ [1; 2; 4], [2 / 3; 1 / 12], 1e-13);
asserts.isequal(rank(decomposition([1 2; 2 4; 3 6])), 1);
asserts.isapprox(decomposition([1 2 3; 4 5 6]) \ [1; 2], [0; 0; 1 / 3], 1e-13);
%=============================================================================
% conditioning
asserts.isfalse(isIllConditioned(decomposition(A)));
D = decomposition([1 2; 2 4], 'CheckCondition', false);
asserts.istrue(isIllConditioned(D));
lastwarn('');
x = D \ [1; 2];
asserts.istrue(isempty(lastwarn()));
%=============================================================================
asserts.checkerror('decomposition(int8(1))', _('Arguments must be matrices of type double or single.'));
asserts.checkerror('decomposition(ones(2, 3), ''lu'')', _('Square matrix expected.'));
asserts.checkerror('decomposition([1 2; 2 1], ''chol'')', _('Hermitian positive definite matrix expected.'));
asserts.checkerror('decomposition(eye(2)) \ [1; 2; 3]', _('Matrix dimensions must agree.'));
asserts.checkerror('decomposition(eye(2), ''foo'')', _('Invalid decomposition option.'));
%=============================================================================
