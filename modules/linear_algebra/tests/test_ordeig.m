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
asserts.isequal(nargin('ordeig'), 2);
asserts.isequal(nargout('ordeig'), 1);
%=============================================================================
asserts.isequal(ordeig([]), zeros(0, 1));
asserts.isequal(ordeig([3 1; 0 -2]), [3; -2]);
asserts.isequal(ordeig([1 4; -1 1]), [1 + 2i; 1 - 2i]);
asserts.isequal(ordeig(single(2)), single(2));
asserts.isequal(ordeig(1i), 1i);
asserts.isequal(ordeig(diag([1 0 4]), diag([0 0 2])), [Inf; NaN; 2]);
asserts.isequal(ordeig([2 8 1; -2 2 1; 0 0 3], diag([2 2 1])), [1 + 2i; 1 - 2i; 3]);
%=============================================================================
asserts.checkerror('ordeig(ones(2, 3))', _('Square matrix expected.'));
asserts.checkerror('ordeig(ones(3))', _('Input matrix must be in Schur form.'));
asserts.checkerror('ordeig(eye(2), ones(2))', _('Input matrices must be in generalized Schur form.'));
asserts.checkerror('ordeig(1, eye(2))', _('input matrices must be the same size.'));
asserts.checkerror('ordeig(sparse(eye(2)))', _('Input matrices must be full, of type double or single.'));
%=============================================================================
