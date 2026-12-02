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
% 480x200 table, 40 pixel row header, three 100 pixel columns: the cells of
% column c start at left + 41 + 100 * (c - 1), the rows at top + 28, 50, 71.
data = {'a', 'bb', 1; 'ccc', 'd', 22; 'e', 'f', 333};
[plain, top, left] = capture_styled(data, {});
cellX = @(c) left + 41 + 100 * (c - 1);
rowY = [top + 28, top + 50, top + 71];
bg = @(img, r, c) double(squeeze(img(rowY(r) + 3, cellX(c) + 50, :))');
assert_isequal(bg(plain, 1, 1), [255 255 255]);
%=============================================================================
% a cell, a row and a column; later rules win
styled = capture_styled(data, { ...
  {uistyle('BackgroundColor', [1 0.6 0]), 'cell', [2 1]}, ...
  {uistyle('BackgroundColor', [0 1 0]), 'row', 3}, ...
  {uistyle('BackgroundColor', [0 0 1]), 'column', 3}});
assert_isequal(bg(styled, 2, 1), [255 153 0]);
assert_isequal(bg(styled, 3, 1), [0 255 0]);
assert_isequal(bg(styled, 3, 2), [0 255 0]);
assert_isequal(bg(styled, 3, 3), [0 0 255]);
assert_isequal(bg(styled, 1, 3), [0 0 255]);
assert_isequal(bg(styled, 1, 1), bg(plain, 1, 1));
assert_isequal(bg(styled, 2, 2), bg(plain, 2, 2));
% the styled background stays inside the cell
assert_isequal(styled(rowY(2) + 3, cellX(1) - 3, :), plain(rowY(2) + 3, cellX(1) - 3, :));
assert_isequal(styled(rowY(2) + 3, cellX(2) + 50, :), plain(rowY(2) + 3, cellX(2) + 50, :));
% a whole-table style added last covers everything
last = capture_styled(data, { ...
  {uistyle('BackgroundColor', 'r'), 'row', 1}, ...
  {uistyle('BackgroundColor', 'b'), 'cell', [1 1]}, ...
  {uistyle('BackgroundColor', 'g')}});
for r = 1:3
  for c = 1:3
    assert_isequal(bg(last, r, c), [0 255 0]);
  end
end
first = capture_styled(data, { ...
  {uistyle('BackgroundColor', 'g')}, ...
  {uistyle('BackgroundColor', 'r'), 'row', 1}, ...
  {uistyle('BackgroundColor', 'b'), 'cell', [1 1]}});
assert_isequal(bg(first, 1, 1), [0 0 255]);
assert_isequal(bg(first, 1, 2), [255 0 0]);
assert_isequal(bg(first, 2, 2), [0 255 0]);
%=============================================================================
% FontColor paints the text of its cells only
red = capture_styled(data, {{uistyle('FontColor', [1 0 0]), 'column', 1}});
redPixels = @(img, r, c) nnz(img(rowY(r):rowY(r) + 19, cellX(c):cellX(c) + 98, 1) > 200 & ...
  img(rowY(r):rowY(r) + 19, cellX(c):cellX(c) + 98, 2) < 80);
assert_istrue(redPixels(red, 2, 1) > 5);
assert_isequal(redPixels(red, 2, 2), 0);
assert_isequal(redPixels(plain, 2, 1), 0);
%=============================================================================
% numbers align right, texts left; HorizontalAlignment moves them
inkColumns = @(img, r, c) find(any(img(rowY(r):rowY(r) + 19, cellX(c):cellX(c) + 98, 1) < 120, 1));
ink = inkColumns(plain, 3, 3);
assert_istrue(min(ink) > 60);
ink = inkColumns(plain, 3, 1);
assert_istrue(max(ink) < 30);
moved = capture_styled(data, { ...
  {uistyle('HorizontalAlignment', 'left'), 'column', 3}, ...
  {uistyle('HorizontalAlignment', 'right'), 'column', 1}, ...
  {uistyle('HorizontalAlignment', 'center'), 'column', 2}});
assert_istrue(max(inkColumns(moved, 3, 3)) < 30);
assert_istrue(min(inkColumns(moved, 3, 1)) > 60);
ink = inkColumns(moved, 1, 2);
assert_istrue(min(ink) > 30 && max(ink) < 70);
%=============================================================================
% FontWeight bold thickens the text
bold = capture_styled(data, {{uistyle('FontWeight', 'bold'), 'row', 2}});
dark = @(img, r, c) nnz(img(rowY(r):rowY(r) + 19, cellX(c):cellX(c) + 98, 1) < 120);
assert_istrue(dark(bold, 2, 1) > dark(plain, 2, 1));
assert_isequal(dark(bold, 1, 1), dark(plain, 1, 1));
%=============================================================================
% the same rules apply in a uifigure
uf = uifigure('Visible', 'off', 'Position', [100 100 500 220]);
ut = uitable(uf, 'Data', data, 'Position', [10 10 480 200], 'ColumnWidth', {100, 100, 100});
addStyle(ut, uistyle('BackgroundColor', [1 0.6 0]), 'cell', [2 1]);
drawnow();
frame = getframe(uf);
delete(uf);
img = frame.cdata;
gray = abs(double(img(:, :, 1)) - 125) < 8 & abs(double(img(:, :, 2)) - 125) < 8;
[rows, cols] = find(gray);
assert_isequal(double(squeeze(img(min(rows) + 53, min(cols) + 91, :))'), [255 153 0]);
%=============================================================================
function [img, top, left] = capture_styled(data, styles)
  f = figure('Visible', 'off', 'Position', [100 100 500 220], 'Color', [1 1 1]);
  t = uitable(f, 'Data', data, 'Position', [10 10 480 200], 'ColumnWidth', {100, 100, 100});
  for k = 1:numel(styles)
    addStyle(t, styles{k}{:});
  end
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
