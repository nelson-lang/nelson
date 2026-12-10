%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Converts a datetime array to its serial date numbers so it can flow through
% the numeric graphics data pipeline. Returns the original value untouched for
% any non datetime input, together with a flag telling whether a conversion
% happened (used by callers to switch the matching axis into date mode).
% A duration array becomes numbers in the unit of its display format (minutes
% for clock formats); durationFormat then carries that format. dateFormat is the
% display format of a datetime array, which the ruler limits and ticks follow.
function [value, isDate, durationFormat, dateFormat] = datetimeToSerial(value)
  durationFormat = '';
  dateFormat = '';
  isDate = isa(value, 'datetime');
  if isDate
    dateFormat = value.Format;
    value = datenum(value);
  elseif isa(value, 'duration')
    isDate = true;
    durationFormat = value.Format;
    value = durationUnitValue(value, durationStorageUnit(durationFormat));
  end
end
%=============================================================================
