%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Value given to a data, limits or ticks property along an axis that shows
% datetime, duration or categorical values, as the numbers stored: serial days
% for a datetime, the unit of the axis for a duration, the category code for a
% categorical value (NaN for a category the axis does not show). Limits and
% ticks of a categorical axis also take text, and stay categorical.
function value = rulerNumericValue(value, ax, axisName, kind, isLimits, ~)
  switch kind
    case 'datetime'
      if ~isa(value, 'datetime')
        error('Nelson:graphics:expectedDatetimeValues', _('Value must be datetime values.'));
      end
      value = datenum(value);
    case 'datetimeWidth'
      if ~isa(value, 'duration')
        error('Nelson:graphics:expectedDurationValues', _('Value must be duration values.'));
      end
      value = days(value);
    case {'duration', 'durationWidth'}
      if ~isa(value, 'duration')
        error('Nelson:graphics:expectedDurationValues', _('Value must be duration values.'));
      end
      value = durationUnitValue(value, ax.([axisName, 'AxisDurationUnit']));
    case 'categorical'
      if isLimits
        value = rulerCategories(value, rulerCategoryNames(ax, axisName));
      else
        value = categoryCodes(value, rulerCategoryNames(ax, axisName));
      end
  end
end
%=============================================================================
function codes = categoryCodes(value, names)
  if ~isa(value, 'categorical')
    error('Nelson:graphics:expectedCategoricalValues', _('Value must be categorical values.'));
  end
  [~, codes] = ismember(cellstr(value), names);
  codes = double(codes);
  codes(codes == 0 | isundefined(value)) = NaN;
  codes = reshape(codes, size(value));
end
%=============================================================================
function value = rulerCategories(value, names)
  if isa(value, 'categorical') || iscellstr(value) || isstring(value) || ischar(value)
    labels = cellstr(value);
  else
    error('Nelson:graphics:expectedCategoricalValues', _('Value must be categorical values.'));
  end
  if ~all(ismember(labels, names))
    error('Nelson:graphics:unknownRulerCategory', _('Value must be categories of the ruler.'));
  end
  value = categorical(reshape(labels, 1, []), names);
end
%=============================================================================
