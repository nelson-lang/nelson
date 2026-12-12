%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function tf = eq(A, B)
  [a, b] = categorical.reconcile(A, B, false);
  tf = nelson.categorical.internal.codesCompare(a, b, 'eq');
end
%=============================================================================
