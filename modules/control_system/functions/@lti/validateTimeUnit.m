%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function value = validateTimeUnit(value)
  if ischar(value) && isempty(value)
    value = 'seconds';
    return
  end
  value = lti.validateTextScalar('TimeUnit', value);
  supported = {'nanoseconds', 'microseconds', 'milliseconds', 'seconds', ...
    'minutes', 'hours', 'days', 'weeks', 'months', 'years'};
  isMatch = strncmpi(supported, value, length(value));
  if sum(isMatch) ~= 1
    error('Nelson:control_system:invalidTimeUnit', '%s must be a valid time unit.', 'TimeUnit property');
  end
  value = supported{isMatch};
end
%=============================================================================
