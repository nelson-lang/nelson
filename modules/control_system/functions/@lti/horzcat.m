%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function sys = horzcat(varargin)
  isNoOperand = cellfun(@(x) isnumeric(x) && isequal(size(x), [0, 0]), varargin);
  models = varargin(~isNoOperand);
  sys = models{1};
  for k = 2:numel(models)
    sys = lti.joinModels(sys, models{k}, 'horizontal');
  end
end
%=============================================================================
