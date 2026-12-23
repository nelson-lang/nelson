%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function count = channelCount(sys, name)
  if startsWith(name, 'Input')
    count = size(sys, 2);
  elseif startsWith(name, 'Output')
    count = size(sys, 1);
  else
    count = size(sys.A, 1);
  end
end
%=============================================================================
