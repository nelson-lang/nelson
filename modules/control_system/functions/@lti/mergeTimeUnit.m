%=============================================================================
% Copyright (c) 2023-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function timeUnit = mergeTimeUnit(left, right)
  timeUnit = left.TimeUnitValue;
  if strcmp(timeUnit, right.TimeUnitValue) || isstatic(right)
    return
  end
  if ~isstatic(left)
    error('Nelson:control_system:timeUnitMismatch', 'Time units must agree.');
  end
  timeUnit = right.TimeUnitValue;
end
%=============================================================================
