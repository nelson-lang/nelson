%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function z = applyPreconditionersAdjoint(P1H, P2H, r)
  % M1' \ (M2' \ r)
  z = r;
  if ~isempty(P2H)
    z = P2H(z);
  end
  if ~isempty(P1H)
    z = P1H(z);
  end
end
%=============================================================================
