%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = reshape(sys, varargin)
  % sys = reshape(sys, [n1, n2, ...]) changes the dimensions of the model array
  grid = sys.SamplingGridValue;
  sys = lti.arrayOfModels(reshape(lti.modelList(sys), varargin{:}));
  if isstruct(grid)
    grid = structfun(@(x) reshape(x, varargin{:}), grid, 'UniformOutput', false);
  end
  sys.SamplingGridValue = grid;
end
%=============================================================================
