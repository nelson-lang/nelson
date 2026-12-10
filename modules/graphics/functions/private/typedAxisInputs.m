%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Datetime, duration and categorical inputs drawn along the axes of parent, as
% the numbers drawn: serial days, the unit of a duration axis, category codes.
% axisNames gives the axis of each value ('x', 'y' or 'z'); kinds tells
% applyTypedAxes how each typed axis shows its values once the object exists.
function [values, kinds] = typedAxisInputs(parent, values, axisNames)
  kinds = struct('axisName', {}, 'isDate', {}, 'durationFormat', {}, 'dateFormat', {}, ...
    'categories', {});
  for k = 1:numel(values)
    [values{k}, categories] = categoricalAxisCodes(parent, values{k}, axisNames{k});
    [values{k}, isDate, durationFormat, dateFormat] = datetimeToSerial(values{k});
    if isDate || ~isempty(categories)
      kinds(end + 1) = struct('axisName', axisNames{k}, 'isDate', isDate, ...
        'durationFormat', durationFormat, 'dateFormat', dateFormat, 'categories', {categories});
    end
  end
end
%=============================================================================
