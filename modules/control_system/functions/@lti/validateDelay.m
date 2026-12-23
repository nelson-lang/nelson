%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function value = validateDelay(value, count, Ts)
  % count is the size of the property, [] when only Ts changes
  if isempty(value) && isnumeric(value)
    value = 0;
    return
  end
  if ~isnumeric(value) || ~isreal(value) || any(~isfinite(value(:))) || any(value(:) < 0)
    error('Nelson:control_system:invalidDelay', 'Time delays must be finite and nonnegative numbers.');
  end
  if Ts ~= 0 && any(value(:) ~= fix(value(:)))
    error('Nelson:control_system:invalidDiscreteDelay', ...
      'Time delays of a discrete-time model must be integer numbers of sample times.');
  end
  value = double(value);
  if isempty(count) || isscalar(value)
    return
  end
  isPerChannel = count(2) == 1 && isvector(value) && numel(value) == count(1);
  if ~isPerChannel && ~isequal(size(value), count)
    error('Nelson:control_system:delaySize', 'One time delay is expected for each channel.');
  end
  value = reshape(value, count);
end
%=============================================================================
