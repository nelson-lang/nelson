%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = undelayed(sys)
  % same model without any time delay
  sys.InputDelayValue = 0;
  sys.OutputDelayValue = 0;
  if ~isa(sys, 'ss')
    sys.IODelayValue = 0;
  elseif ~isempty(sys.InternalDelayValue)
    sys = withMatrices(sys, sys.A, sys.B, sys.C, sys.D, sys.E, []);
  end
end
%=============================================================================
