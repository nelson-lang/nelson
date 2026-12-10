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
% Data along a datetime axis read in the format they were drawn with. The limits
% and ticks of a datetime axis read in the format of the data when it
% shows a full date at the precision of the ticks; otherwise in a month, day and
% year format completed by the time of day the ticks call for. Ticks a year apart
% read in their label format.
function value = rulerTypedValue(value, ax, axisName, kind, isLimits, isTicks)
  switch kind
    case 'datetime'
      value = datetimeRulerValue(value, ax, axisName, nargin > 5 && isLimits, nargin > 5 && isTicks);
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
function value = datetimeRulerValue(value, ax, axisName, isLimits, isTicks)
  value = datetime(double(value), 'ConvertFrom', 'datenum');
  dataFormat = ax.([axisName, 'AxisDatetimeFormat']);
  if isLimits
    value.Format = rulerDatetimeFormat(value.Format, dataFormat, ax.([axisName, 'TickLabelFormat']), ...
      ax.([axisName, 'TickLabelAutoFormat_Hidden']), isTicks);
  elseif ~isempty(dataFormat)
    % data read back in the format they were drawn with
    value.Format = dataFormat;
  end
end
%=============================================================================
function format = rulerDatetimeFormat(format, dataFormat, labelFormat, autoFormat, isTicks)
  stepFormat = autoFormat;
  if isempty(stepFormat)
    stepFormat = labelFormat;
  end
  if isempty(stepFormat)
    return
  end
  stepFields = datetimeFormatFields(stepFormat);
  if isTicks && ~any(ismember('MLdDeEhHmsS', stepFields))
    format = labelFormat;
    return
  end
  if ~isempty(dataFormat)
    format = dataFormat;
  end
  dataFields = datetimeFormatFields(format);
  if ~showsFullDate(dataFields) || ~strcmp(timePrecision(dataFields), timePrecision(stepFields))
    format = datetimeDateAndTimeFormat(stepFormat, isTicks);
  end
end
%=============================================================================
function tf = showsFullDate(fields)
  tf = any(ismember('yu', fields)) && any(ismember('ML', fields)) && any(fields == 'd');
end
%=============================================================================
% 'MMM dd, u' followed by the time of day of a tick label format; the limits show
% at most milliseconds.
function format = datetimeDateAndTimeFormat(stepFormat, isTicks)
  format = 'MMM dd, u';
  timeStart = find(stepFormat == 'H' | stepFormat == 'h', 1);
  if ~isempty(timeStart)
    timeFormat = stepFormat(timeStart:end);
    if ~isTicks
      timeFormat = regexprep(timeFormat, 'S{4,}', 'SSS');
    end
    format = [format, ', ', timeFormat];
  end
end
%=============================================================================
% The field letters of a datetime format, quoted text left out.
function fields = datetimeFormatFields(format)
  fields = regexprep(format, '''[^'']*''', '');
  fields = fields(isletter(fields));
end
%=============================================================================
% The smallest time field a format shows: day, hour, minute or second.
function precision = timePrecision(fields)
  if any(fields == 's' | fields == 'S')
    precision = 'second';
  elseif any(fields == 'm')
    precision = 'minute';
  elseif any(fields == 'H' | fields == 'h')
    precision = 'hour';
  else
    precision = 'day';
  end
end
%=============================================================================
