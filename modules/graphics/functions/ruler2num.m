%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function num = ruler2num(data, ruler)
  % num = ruler2num(data, ruler): the numbers a ruler draws data at. A datetime ruler
  % counts days from its ReferenceDate, a duration ruler counts its tick unit, a
  % categorical ruler numbers its categories from 1; numbers pass through.
  narginchk(2, 2);
  [ax, axisName, kind] = rulerOfAxes(ruler);
  if isnumeric(data)
    num = data;
    if ~strcmp(kind, 'numeric')
      num = double(data);
    end
    return
  end
  if strcmp(kind, 'numeric') || ~isa(data, kind)
    invalidType(kind);
  end
  num = typedToNumbers(data, ruler, ax, axisName, kind);
end
%=============================================================================
function num = typedToNumbers(data, ruler, ax, axisName, kind)
  switch kind
    case 'datetime'
      num = days(data - ruler.ReferenceDate);
    case 'duration'
      num = durationUnitValue(data, ax.([axisName, 'AxisDurationUnit']));
    otherwise
      [~, codes] = ismember(cellstr(data), rulerCategoryNames(ax, axisName));
      num = double(codes);
      num(num == 0 | isundefined(data)) = NaN;
      num = reshape(num, size(data));
  end
end
%=============================================================================
function invalidType(kind)
  switch kind
    case 'datetime'
      error('Nelson:ruler2num:datetimeExpected', 'Value to convert must be a numeric or datetime array.');
    case 'duration'
      error('Nelson:ruler2num:durationExpected', 'Value to convert must be a numeric or duration array.');
    case 'categorical'
      error('Nelson:ruler2num:categoricalExpected', ...
        'Value to convert must be a numeric or categorical array.');
    otherwise
      error('Nelson:ruler2num:numericExpected', 'Value to convert must be a numeric array.');
  end
end
%=============================================================================
