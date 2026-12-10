%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function data = num2ruler(num, ruler)
  % data = num2ruler(num, ruler): the values of a ruler at numbers, as ruler2num gives
  % them: datetime from the ReferenceDate, duration in the tick unit, the nearest
  % category; numbers on a numeric ruler.
  narginchk(2, 2);
  [ax, axisName, kind] = rulerOfAxes(ruler);
  if ~isnumeric(num)
    error('Nelson:num2ruler:numericExpected', 'Data input must be numeric.');
  end
  switch kind
    case 'datetime'
      reference = ruler.ReferenceDate;
      data = reference + days(double(num));
      data.Format = reference.Format;
    case 'duration'
      data = durationRulerValues(double(num), ruler, ax, axisName);
    case 'categorical'
      names = rulerCategoryNames(ax, axisName);
      codes = min(max(round(double(num)), 1), numel(names));
      data = categorical(codes, 1:numel(names), names);
    otherwise
      data = num;
  end
end
%=============================================================================
function data = durationRulerValues(num, ruler, ax, axisName)
  data = durationUnitValue(num, ax.([axisName, 'AxisDurationUnit']));
  if ~isempty(ruler.TickLabelFormat)
    data.Format = ruler.TickLabelFormat;
  end
end
%=============================================================================
