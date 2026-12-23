%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function dc = dcgain(sys)
  % response at the frequency 0, NaN when it is unknown
  if lti.isModelArray(sys)
    dc = lti.mapModels(@dcgain, sys);
    return
  end
  first = find(sys.FrequencyValue == 0, 1);
  if isempty(first)
    dc = NaN(size(sys));
  else
    dc = sys.ResponseValue(:, :, first);
  end
end
%=============================================================================
