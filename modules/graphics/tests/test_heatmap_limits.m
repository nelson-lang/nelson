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
lastwarn('');
h.XDisplayData = {'4'; '3'; '1'};
assert_isequal(h.XLimits, {'4', '1'});
[msg, id] = lastwarn();
assert_isequal(id, 'Nelson:heatmap:limitsReset');
M = magic(4);
assert_isequal(h.ColorDisplayData, M(:, [4 3 1]));
% the displayed matrix is read-only
assert_istrue(setFails(h, 'ColorDisplayData', h.ColorDisplayData));
delete(f);
%=============================================================================
% data and displayed data are kept as columns
f = figure('Visible', 'off');
h = heatmap(f, {'a', 'b', 'c'}, {'x', 'y'}, [1 2 3; 4 5 6]);
assert_isequal(h.XData, {'a'; 'b'; 'c'});
h.XDisplayData = {'c', 'a'};
assert_isequal(h.XDisplayData, {'c'; 'a'});
assert_isequal(h.XLimits, {'c', 'a'});
% new data show all their categories, in their order
h.XData = {'a', 'b', 'c'};
assert_isequal(h.XDisplayData, {'a'; 'b'; 'c'});
assert_isequal(h.XLimits, {'a', 'c'});
% limits on all the categories follow the new data, without a warning
lastwarn('');
h.XData = {'c', 'b', 'a'};
assert_isequal(h.XLimits, {'c', 'a'});
[msg, id] = lastwarn();
assert_isequal(id, '');
% limits that still fit are kept
h.XData = {'a', 'b', 'c', 'd'};
h.ColorData = [1 2 3 4; 5 6 7 8];
h.XDisplayData = {'d'; 'c'; 'b'; 'a'};
h.XLimits = {'c', 'b'};
h.XDisplayData = {'d'; 'c'; 'b'};
assert_isequal(h.XLimits, {'c', 'b'});
% limits that no longer fit cover all the categories, with a warning
lastwarn('');
h.XDisplayData = {'a'; 'b'; 'c'; 'd'};
assert_isequal(h.XLimits, {'a', 'd'});
[msg, id] = lastwarn();
assert_isequal(id, 'Nelson:heatmap:limitsReset');
assert_isequal(msg, 'XLimits do not fit the new XDisplayData: they now cover all of it.');
% the same for YLimits
h.YLimits = {'y', 'y'};
lastwarn('');
h.YDisplayData = {'x'};
assert_isequal(h.YLimits, {'x', 'x'});
[msg, id] = lastwarn();
assert_isequal(id, 'Nelson:heatmap:limitsReset');
% numbers are refused when they are not categories
assert_istrue(setFails(h, 'XLimits', [2 3]));
delete(f);
%=============================================================================
% the zoom shows only the cells of the categories in the limits
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
h = heatmap(f, [1 2 3; 4 5 6; 7 8 9], 'Colormap', [1 0 0; 0 0 1], 'CellLabelColor', 'none', ...
  'GridVisible', 'off', 'ColorbarVisible', 'off');
h.XLimits = {'3', '3'};
img = getframe(f).cdata;
red = img(:, :, 1) > 200 & img(:, :, 3) < 60;
blue = img(:, :, 3) > 200 & img(:, :, 1) < 60;
% column 3 holds 3, 6 and 9: red at the top (low), blue below
assert_istrue(any(red(:)));
assert_istrue(any(blue(:)));
h.XLimits = {'1', '1'};
img = getframe(f).cdata;
red = img(:, :, 1) > 200 & img(:, :, 3) < 60;
blue = img(:, :, 3) > 200 & img(:, :, 1) < 60;
assert_istrue(nnz(red) > nnz(blue));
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
