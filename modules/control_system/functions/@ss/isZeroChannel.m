%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function res = isZeroChannel(sys)
  if isempty(sys.A) && isempty(sys.InternalDelayValue)
    res = sys.D == 0;
  else
    res = false(size(sys, 1), size(sys, 2));
  end
end
%=============================================================================
