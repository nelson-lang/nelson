%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function value = interactionOptionsLimits(value, name, ordered)
  % a pair of real numbers, increasing unless ordered is false ([0 0] means unset)
  if nargin < 3
    ordered = true;
  end
  if ~isnumeric(value) || ~isreal(value) || numel(value) ~= 2 || ~isvector(value)
    error('Nelson:graphics:invalidInteractionOption', ...
      sprintf(_('%s must be a vector of 2 real numbers.'), name));
  end
  value = reshape(double(value), 1, 2);
  if ordered && ~(value(2) > value(1)) && ~all(value == 0)
    error('Nelson:graphics:invalidInteractionOption', ...
      sprintf(_('%s must be increasing.'), name));
  end
end
%=============================================================================
