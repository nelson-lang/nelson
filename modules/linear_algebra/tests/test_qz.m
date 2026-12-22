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
asserts.isequal(nargin('qz'), 3);
asserts.isequal(nargout('qz'), 6);
%=============================================================================
A = [1 2 3 4; -5 6 7 1; 0 -3 1 2; 3 1 1 -2];
B = [2 0 1 1; 1 3 0 0; 0 1 4 1; 1 0 0 2];
expected = [-3.239345341723134; 0.395655376395344 + 1.728782553741600i; ...
  0.395655376395344 - 1.728782553741600i; 1.204132149908055];
for option = {'real', 'complex'}
  for cls = {'double', 'single'}
    a = cast(A, cls{1});
    b = cast(B, cls{1});
    tol = 100 * eps(cls{1});
    [AA, BB, Q, Z, V, W] = qz(a, b, option{1});
    asserts.isequal(class(AA), cls{1});
    asserts.isequal(isreal(AA), strcmp(option{1}, 'real'));
    asserts.istrue(norm(Q * a * Z - AA) < tol * norm(a));
    asserts.istrue(norm(Q * b * Z - BB) < tol * norm(b));
    asserts.istrue(norm(Q * Q' - eye(4)) < tol);
    asserts.istrue(norm(Z * Z' - eye(4)) < tol);
    asserts.isequal(BB, triu(BB));
    asserts.istrue(all(real(diag(BB)) >= 0));
    asserts.istrue(norm(sort(abs(ordeig(AA, BB))) - sort(abs(expected))) < tol * 10);
    if strcmp(option{1}, 'complex')
      asserts.isequal(AA, triu(AA));
      D = diag(ordeig(AA, BB));
      asserts.istrue(norm(a * V - b * V * D) < tol * 10 * norm(a));
      asserts.istrue(norm(W' * a - D * W' * b) < tol * 10 * norm(a));
    end
  end
end
%=============================================================================
% The default form is complex, and real when all eigenvalues are real.
asserts.isfalse(isreal(qz(A, B)));
[AA, BB, Q, Z] = qz([1 2; 3 4], [-2 0; 1 3]);
asserts.istrue(isreal(AA));
asserts.isapprox(AA, [1 -5; 0 2], 1e-12);
asserts.isapprox(BB, [2 -1; 0 3], 1e-12);
%=============================================================================
% Singular B: infinite eigenvalue.
[AA, BB] = qz([1 2; 3 4], [1 2; 2 4]);
asserts.isequal(isinf(ordeig(AA, BB)), [false; true]);
%=============================================================================
asserts.isequal(qz([], []), []);
asserts.checkerror('qz([1 2], [1 2])', _('Square matrix expected.'));
asserts.checkerror('qz(eye(2), eye(3))', _('input matrices must be the same size.'));
asserts.checkerror('qz(eye(2), eye(2), ''foo'')', _('Third input argument must be ''real'' or ''complex''.'));
asserts.checkerror('qz(sparse(eye(2)), eye(2))', _('Sparse matrices are not supported.'));
asserts.checkerror('qz([1 NaN; 1 1], eye(2))', _('Input matrices must not contain NaN or Inf.'));
asserts.checkerror('qz(int8(1), 1)', _('Input matrices must be of type double or single.'));
%=============================================================================
