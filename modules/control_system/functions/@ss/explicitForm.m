%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = explicitForm(sys)
  % same model with E = []
  if isempty(sys.E)
    return
  end
  [isProper, sys] = isproper(sys);
  if ~isProper
    error('Nelson:control_system:explicitForm', 'The model has no explicit form because it is not proper.');
  end
  [A, B, C, D, E, delays] = fullMatrices(sys);
  if ~isempty(E)
    sys = withMatrices(sys, E \ A, E \ B, C, D, [], delays);
  end
end
%=============================================================================
