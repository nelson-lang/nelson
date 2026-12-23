%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = transposeData(sys)
  sys.ResponseValue = permute(sys.ResponseValue, [2, 1, 3]);
  sys.IODelayValue = 0;
end
%=============================================================================
