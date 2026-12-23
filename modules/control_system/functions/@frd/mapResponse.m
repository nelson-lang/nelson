%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = mapResponse(sys, fcn)
  % applies a function to the response, delays included
  if lti.isModelArray(sys)
    sys = lti.mapModels(@(x) mapResponse(x, fcn), sys);
    return
  end
  sys = absorbResponseDelays(sys);
  sys.ResponseValue = fcn(sys.ResponseValue);
end
%=============================================================================
