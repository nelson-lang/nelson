%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Converts between a duration and its number in the unit an axis keeps
% ('y', 'd', 'h', 'm' or 's'): years, days, hours, minutes and seconds turn a
% number into a duration and a duration into a number.
function value = durationUnitValue(value, unit)
  switch unit
    case 'y'
      value = years(value);
    case 'd'
      value = days(value);
    case 'h'
      value = hours(value);
    case 's'
      value = seconds(value);
    otherwise
      value = minutes(value);
  end
end
%=============================================================================
