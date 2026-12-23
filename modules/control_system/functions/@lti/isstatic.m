%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function res = isstatic(sys)
  % true when the model is a gain, without dynamics
  if lti.isModelArray(sys)
    res = lti.collectModels(sys, @isstatic);
    res = all(res(:));
    return
  end
  if isa(sys, 'ss')
    res = isempty(sys.A) && isempty(sys.InternalDelayValue);
  elseif isa(sys, 'zpk')
    isUsed = sys.KValue ~= 0;
    res = all(cellfun('isempty', [reshape(sys.ZValue(isUsed), [], 1); reshape(sys.PValue(isUsed), [], 1)]));
  else
    res = all(cellfun('length', sys.DenominatorValue(:)) == 1);
  end
end
%=============================================================================
