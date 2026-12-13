%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function method = checkInterpolationMethod(method)
  [method, status] = matchChoice(method, {'linear', 'nearest', 'natural'});
  if status == 1
    error('Nelson:scatteredInterpolant:invalidInterpolationType', ...
      'Interpolation method must be a character vector or a string scalar.');
  elseif status == 2
    error('Nelson:scatteredInterpolant:invalidInterpolationMethod', ...
      'Interpolation method must be ''linear'', ''nearest'' or ''natural''.');
  end
end
%=============================================================================
