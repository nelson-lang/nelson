%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function total = totaldelay(sys)
  % delay between each input and each output
  if ~islti(sys)
    error('Nelson:control_system:invalidType', '%s expected.', 'LTI model');
  end
  if lti.isModelArray(sys)
    total = lti.mapModels(@totaldelay, sys);
    return
  end
  if hasInternalDelay(sys)
    error('Nelson:control_system:internalDelayNotSupported', ...
      'This operation is not supported for models with internal delays.');
  end
  total = lti.channelDelays(sys);
end
%=============================================================================
