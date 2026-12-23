%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function total = channelDelays(sys)
  % delay between each input and each output
  total = repmat(sys.OutputDelay, 1, size(sys, 2)) + repmat(sys.InputDelay.', size(sys, 1), 1);
  if ~isa(sys, 'ss')
    total = total + sys.IODelay;
  end
end
%=============================================================================
