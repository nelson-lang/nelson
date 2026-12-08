%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Value of a data or limits property as get returns it on an axis that shows
% datetime, duration or categorical values: the serial days of a datetime axis
% become datetime values, the numbers of a duration axis durations in its display
% format, the codes of a categorical axis categorical values. A width along a
% datetime axis (kind 'datetimeWidth') is a duration of that many days.
function value = rulerTypedValue(value, ax, axisName, kind, ~)
  switch kind
    case 'datetime'
      value = datetime(double(value), 'ConvertFrom', 'datenum');
    case 'datetimeWidth'
      value = days(double(value));
      value.Format = 'hh:mm:ss';
    case {'duration', 'durationWidth'}
      value = durationUnitValue(double(value), ax.([axisName, 'AxisDurationUnit']));
      displayFormat = ax.([axisName, 'TickLabelFormat']);
      if ~isempty(displayFormat)
        value.Format = displayFormat;
      end
    case 'categorical'
      names = rulerCategoryNames(ax, axisName);
      codes = double(value);
      codes(codes ~= round(codes) | codes < 1 | codes > numel(names)) = NaN;
      value = categorical(codes, 1:numel(names), names);
  end
end
%=============================================================================
