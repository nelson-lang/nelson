%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% Limits and DisabledDates are datetime arrays
uf = uifigure('Visible', 'off');
d = uidatepicker(uf);
assert_isequal(class(d.Limits), 'datetime');
assert_isequal(size(d.Limits), [1 2]);
assert_isequal(year(d.Limits), [0 9999]);
assert_isequal(char(d.Limits(2)), '31-Dec-9999');
assert_isequal(class(d.DisabledDates), 'datetime');
assert_isequal(size(d.DisabledDates), [0 0]);
assert_istrue(isnat(d.Value));
assert_isequal(d.Value.Format, 'dd-MMM-uuuu');
%=============================================================================
% Limits: an increasing datetime pair
d.Limits = [datetime(2020, 1, 1), datetime(2020, 12, 31)];
assert_isequal(char(d.Limits(1)), '01-Jan-2020');
assert_istrue(isRefused(@() set(d, 'Limits', [1 2])));
assert_istrue(isRefused(@() set(d, 'Limits', [datetime(2021, 1, 1), datetime(2020, 1, 1)])));
%=============================================================================
% Value: NaT or a date within Limits
d.Value = datetime(2020, 6, 1);
assert_isequal(char(d.Value), '01-Jun-2020');
d.Value = datetime(2020, 12, 31);
assert_istrue(isRefused(@() set(d, 'Value', datetime(2021, 6, 1))));
d.Value = NaT;
assert_istrue(isnat(d.Value));
%=============================================================================
% DisabledDates keep their shape; [] removes them
d.DisabledDates = [datetime(2020, 6, 2); datetime(2020, 6, 3)];
assert_isequal(size(d.DisabledDates), [2 1]);
d.DisabledDates = [];
assert_isequal(class(d.DisabledDates), 'datetime');
assert_istrue(isempty(d.DisabledDates));
assert_istrue(isRefused(@() set(d, 'DisabledDates', 3)));
delete(uf);
%=============================================================================
function tf = isRefused(setter)
  tf = false;
  try
    setter();
  catch
    tf = true;
  end
end
%=============================================================================
