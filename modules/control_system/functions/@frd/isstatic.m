%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function res = isstatic(sys)
  % true when the response is the same at all frequencies
  if lti.isModelArray(sys)
    res = lti.collectModels(sys, @isstatic);
    res = all(res(:));
    return
  end
  response = sys.ResponseValue;
  res = isempty(response) || all(all(all(response == response(:, :, 1))));
end
%=============================================================================
