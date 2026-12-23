%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function res = hasdelay(sys)
  % true when the model has a time delay, internal or not
  if ~islti(sys)
    error('Nelson:control_system:invalidType', '%s expected.', 'LTI model');
  end
  if lti.isModelArray(sys)
    res = lti.collectModels(sys, @hasdelay);
    res = any(res(:));
    return
  end
  res = hasInternalDelay(sys) || lti.hasChannelDelay(sys);
end
%=============================================================================
