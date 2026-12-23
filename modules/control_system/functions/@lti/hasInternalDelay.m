%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function res = hasInternalDelay(sys)
  % true when a state-space model has internal delays
  if lti.isModelArray(sys)
    res = lti.collectModels(sys, @hasInternalDelay);
    res = any(res(:));
    return
  end
  res = isa(sys, 'ss') && ~isempty(sys.InternalDelayValue);
end
%=============================================================================
