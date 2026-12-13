%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function method = checkExtrapolationMethod(method)
  [method, status] = matchChoice(method, {'linear', 'nearest', 'none'});
  if status == 1
    error('Nelson:scatteredInterpolant:invalidExtrapolationType', ...
      'Extrapolation method must be a character vector or a string scalar.');
  elseif status == 2
    error('Nelson:scatteredInterpolant:invalidExtrapolationMethod', ...
      'Extrapolation method must be ''linear'', ''nearest'' or ''none''.');
  end
end
%=============================================================================
