%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = permute(sys, order)
  % exchanges the dimensions of the model array
  grid = sys.SamplingGridValue;
  sys = lti.arrayOfModels(permute(lti.modelList(sys), order));
  if isstruct(grid)
    grid = structfun(@(x) permute(x, order), grid, 'UniformOutput', false);
  end
  sys.SamplingGridValue = grid;
end
%=============================================================================
