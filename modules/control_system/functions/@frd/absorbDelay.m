%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function res = absorbDelay(sys)
  % the delays become a part of the phase of the response
  if lti.isModelArray(sys)
    res = lti.mapModels(@absorbDelay, sys);
    return
  end
  res = absorbResponseDelays(sys);
end
%=============================================================================
