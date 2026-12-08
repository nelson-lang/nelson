%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--ADV-CLI MODE-->
%=============================================================================
% XLimits / YLimits select the displayed categories (values of the reference).
%=============================================================================
f = figure('Visible', 'off');
h = heatmap(f, magic(4));
assert_isequal(h.XLimits, {'1', '4'});
h.XLimits = {'2', '3'};
assert_isequal(h.XLimits, {'2', '3'});
assert_isequal(h.XDisplayData, {'1'; '2'; '3'; '4'});
assert_isequal(h.ColorDisplayData, magic(4));
% limits out of order, or not among the displayed categories, are refused
assert_istrue(setFails(h, 'XLimits', {'3', '2'}));
assert_istrue(setFails(h, 'XLimits', {'9', '2'}));
h.XLimits = {2, 3};
assert_isequal(h.XLimits, {'2', '3'});
h.XDisplayData = {'4'; '3'; '1'};
assert_isequal(h.XLimits, {'4', '1'});
M = magic(4);
assert_isequal(h.ColorDisplayData, M(:, [4 3 1]));
% the displayed matrix is read-only
assert_istrue(setFails(h, 'ColorDisplayData', h.ColorDisplayData));
delete(f);
%=============================================================================
function failed = setFails(h, name, value)
  failed = false;
  try
    set(h, name, value);
  catch
    failed = true;
  end
end
%=============================================================================
