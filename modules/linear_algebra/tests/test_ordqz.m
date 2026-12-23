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
asserts.isequal(nargin('ordqz'), 5);
asserts.isequal(nargout('ordqz'), 4);
%=============================================================================
A = [1 2 3 4; -5 6 7 1; 0 -3 1 2; 3 1 1 -2];
B = [2 0 1 1; 1 3 0 0; 0 1 4 1; 1 0 0 2];
expected = [-3.239345341723134; 0.395655376395344 + 1.728782553741600i; ...
  0.395655376395344 - 1.728782553741600i; 1.204132149908055];
for option = {'real', 'complex'}
  [AA, BB, Q, Z] = qz(A, B, option{1});
  % the order of the eigenvalues given by qz depends on the platform
  start = real(ordeig(AA, BB));
  clusters = 1 + (start > 0) + (start > 1);
  for selection = {clusters, clusters ~= 2, 'rhp', 'udo'}
    [AAS, BBS, QS, ZS] = ordqz(AA, BB, Q, Z, selection{1});
    asserts.istrue(norm(QS * A * ZS - AAS) < 1e-12);
    asserts.istrue(norm(QS * B * ZS - BBS) < 1e-12);
    asserts.istrue(norm(QS * QS' - eye(4)) < 1e-13);
    asserts.istrue(norm(ZS * ZS' - eye(4)) < 1e-13);
  end
  [AAS, BBS] = ordqz(AA, BB, Q, Z, clusters);
  values = ordeig(AAS, BBS);
  asserts.isapprox(real(values), real(expected([4 2 3 1])), 1e-12);
end
%=============================================================================
D = diag([-2 .5 3 -.1]);
I = eye(4);
regions = {'lhp', [-2 -.1 .5 3]; 'rhp', [.5 3 -2 -.1]; 'udi', [.5 -.1 -2 3]; 'UDO', [-2 3 .5 -.1]};
for k = 1:4
  AAS = ordqz(D, I, I, I, regions{k, 1});
  asserts.isequal(diag(AAS)', regions{k, 2});
end
%=============================================================================
asserts.checkerror('ordqz(eye(2), eye(2), eye(2), eye(2), ''foo'')', _('Eigenvalue region must be ''lhp'', ''rhp'', ''udi'' or ''udo''.'));
asserts.checkerror('ordqz(eye(2), eye(2), eye(2), eye(2), [1 2 3])', _('Selection must have one element for each eigenvalue.'));
asserts.checkerror('ordqz(ones(3), eye(3), eye(3), eye(3), [1 2 3])', _('Input matrices must be in generalized Schur form.'));
%=============================================================================
