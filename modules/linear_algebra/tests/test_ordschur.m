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
asserts.isequal(nargin('ordschur'), 3);
asserts.isequal(nargout('ordschur'), 2);
%=============================================================================
A = [1 2 3; 4 5 6; -7 8 10];
for option = {'real', 'complex'}
  [U, T] = schur(A, option{1});
  [US, TS] = ordschur(U, T, abs(ordeig(T)) > 5);
  asserts.istrue(norm(US * TS * US' - A) < 1e-12);
  asserts.istrue(norm(US * US' - eye(3)) < 1e-13);
  values = ordeig(TS);
  asserts.isapprox(real(values(1)), 14.064076391376208, 1e-12);
end
%=============================================================================
% Clusters end in descending order, and keep their relative order.
[US, TS] = ordschur(eye(4), diag([1 2 3 4]), [1 3 2 3]);
asserts.isequal(diag(TS)', [2 4 3 1]);
[US, TS] = ordschur(eye(4), diag([-2 .5 3 -.1]), 'rhp');
asserts.isequal(diag(TS)', [.5 3 -2 -.1]);
[US, TS] = ordschur([], [], []);
asserts.isequal(TS, []);
%=============================================================================
asserts.checkerror('ordschur(eye(2), eye(2), [1 2 3])', _('Selection must have one element for each eigenvalue.'));
asserts.checkerror('ordschur(eye(2), eye(2), [1.5 1])', _('Selection must be a logical vector or a vector of cluster indices.'));
asserts.checkerror('ordschur(eye(2), eye(2), ''xx'')', _('Eigenvalue region must be ''lhp'', ''rhp'', ''udi'' or ''udo''.'));
asserts.checkerror('ordschur(eye(3), ones(3), [1 2 3])', _('Input matrix must be in Schur form.'));
%=============================================================================
