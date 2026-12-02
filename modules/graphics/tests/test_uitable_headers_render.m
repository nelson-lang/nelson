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
% Geometry measured on the reference for a 480x200 table in a 500x220 figure:
% a 27 pixel column header, a 40 pixel row header, rows of (FontSize + 5) * 5/3
% pixels and 'auto' columns sharing the free width.
data = {'Peak pressure', 32.5, 'cmH2O'; 'Tidal volume', 480, 'mL'; 'Rate', 18, '/min'};
names = {'Parameter', 'Value', 'Unit'};
%=============================================================================
[img, top, left] = capture_table(data, names, {});
assert_istrue(is_grid(img, top + 27, left + 250, 'h'));
assert_istrue(is_grid(img, top + 49, left + 250, 'h'));
assert_istrue(is_grid(img, top + 70, left + 250, 'h'));
assert_istrue(is_grid(img, top + 92, left + 250, 'h'));
assert_istrue(is_grid(img, top + 60, left + 40, 'v'));
assert_istrue(is_grid(img, top + 60, left + 187, 'v'));
assert_istrue(is_grid(img, top + 60, left + 333, 'v'));
% default stripes: white then light grey
assert_isequal(squeeze(img(top + 60, left + 470, :))', uint8([245 245 245]));
assert_isequal(squeeze(img(top + 40, left + 470, :))', uint8([255 255 255]));
%=============================================================================
% RowName empty in any form hides the row header
for value = {{}, '', []}
  hidden = capture_table(data, names, {'RowName', value{1}});
  assert_isfalse(is_grid(hidden, top + 60, left + 40, 'v'));
  assert_istrue(is_grid(hidden, top + 60, left + 160, 'v'));
end
% blank names keep an empty row header
blank = capture_table(data, names, {'RowName', {'', '', ''}});
assert_istrue(is_grid(blank, top + 60, left + 40, 'v'));
assert_isequal(nnz(blank(top + 29:top + 91, left + 2:left + 38, 1) < 100), 0);
% names widen it
named = capture_table(data, names, {'RowName', {'Row A', 'Row B', 'Row C'}});
assert_isfalse(is_grid(named, top + 60, left + 40, 'v'));
% (checked in the column header row, where no text touches the line)
assert_istrue(any(arrayfun(@(x) is_grid(named, top + 13, x, 'v'), left + 41:left + 70)));
%=============================================================================
% FontSize changes the cells, not the column header
small = capture_table(data, names, {'FontSize', 8});
large = capture_table(data, names, {'FontSize', 20});
assert_isequal(small(top + 1:top + 26, left + 41:left + 470, :), ...
  large(top + 1:top + 26, left + 41:left + 470, :));
assert_isfalse(is_grid(large, top + 49, left + 250, 'h'));
% the first row of a 20 point table ends 68 pixels below the frame on the reference
assert_istrue(is_grid(large, top + 68, left + 250, 'h') || is_grid(large, top + 69, left + 250, 'h'));
% neither do FontWeight, FontAngle, FontName and ForegroundColor
styled = capture_table(data, names, {'FontWeight', 'bold', 'FontAngle', 'italic', ...
  'FontName', 'Courier New', 'ForegroundColor', [0.8 0 0]});
assert_isequal(small(top + 1:top + 26, left + 41:left + 470, :), ...
  styled(top + 1:top + 26, left + 41:left + 470, :));
%=============================================================================
% every BackgroundColor row is used in turn
striped = capture_table(data, names, {'BackgroundColor', [1 1 1; 0.93 0.96 1]});
assert_isequal(squeeze(striped(top + 60, left + 470, :))', uint8([237 245 255]));
plain = capture_table(data, names, {'BackgroundColor', [1 1 1; 0.93 0.96 1], 'RowStriping', 'off'});
assert_isequal(squeeze(plain(top + 60, left + 470, :))', uint8([255 255 255]));
%=============================================================================
% 'fit' sizes the first column to its content, the other ones share the rest
fit = capture_table(data, names, {'ColumnWidth', {'fit'}});
x = find(arrayfun(@(k) is_grid(fit, top + 60, k, 'v'), left + 41:left + 478)) + left + 40;
assert_isequal(numel(x), 2);
assert_istrue(x(1) > left + 100 && x(1) < left + 140);
assert_istrue(abs((x(2) - x(1)) - (left + 479 - x(2))) <= 1);
% '1x' is shared like 'auto'
shared = capture_table(data, names, {'ColumnWidth', {'1x', '1x', '2x'}});
assert_istrue(is_grid(shared, top + 60, left + 40 + 110, 'v'));
assert_istrue(is_grid(shared, top + 60, left + 40 + 220, 'v'));
% widths in pixels leave the remaining width empty
fixed = capture_table(data, names, {'ColumnWidth', {150, 60, 80}});
assert_istrue(is_grid(fixed, top + 60, left + 190, 'v'));
assert_istrue(is_grid(fixed, top + 60, left + 250, 'v'));
assert_istrue(is_grid(fixed, top + 60, left + 330, 'v'));
%=============================================================================
function [img, top, left] = capture_table(data, names, options)
  f = figure('Visible', 'off', 'Position', [100 100 500 220], 'Color', [1 1 1]);
  uitable(f, 'Data', data, 'ColumnName', names, 'Position', [10 10 480 200], options{:});
  drawnow();
  frame = getframe(f);
  img = frame.cdata;
  delete(f);
  % the frame of the table is its first grey pixel from the top left
  gray = abs(double(img(:, :, 1)) - 125) < 8 & abs(double(img(:, :, 2)) - 125) < 8;
  [rows, cols] = find(gray);
  top = min(rows);
  left = min(cols);
end
%=============================================================================
function tf = is_grid(img, y, x, direction)
  % a grid line pixel and its run are grey, the pixels beside it are not
  value = double(img(y, x, 1));
  if strcmp(direction, 'h')
    run = double(img(y, x - 3:x + 3, 1));
    side = double([img(y - 2, x, 1), img(y + 2, x, 1)]);
  else
    run = double(img(y - 3:y + 3, x, 1));
    side = double([img(y, x - 2, 1), img(y, x + 2, 1)]);
  end
  tf = abs(value - 125) < 8 && all(abs(run - 125) < 8) && all(side > 200);
end
%=============================================================================
