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
% A text is aligned by the width it advances: its ink stays on its side of the anchor, a
% side bearing away from it. 'baseline' and 'cap' put the foot and the top of the capitals
% on the anchor.
%=============================================================================
figureSize = [560 420];
anchor = [300 250];
fontSizes = [10 20];
for k = 1:numel(fontSizes)
  pixels = fontSizes(k) * 96 / 72;
  ink = textInk('HHHH', 'left', 'middle', fontSizes(k), figureSize, anchor);
  assert_istrue(ink(1) >= -0.5 && ink(1) <= 0.2 * pixels);
  inkWidth = ink(3) - ink(1);
  ink = textInk('HHHH', 'right', 'middle', fontSizes(k), figureSize, anchor);
  assert_istrue(ink(3) <= 0.5 && ink(3) >= -0.2 * pixels);
  ink = textInk('HHHH', 'center', 'middle', fontSizes(k), figureSize, anchor);
  assert_istrue(abs(ink(1) + ink(3)) <= 2);
  assert_istrue(abs((ink(3) - ink(1)) - inkWidth) <= 1.5);
  % the capitals stand on the baseline: their foot, then their top, on the anchor
  ink = textInk('HHHH', 'left', 'baseline', fontSizes(k), figureSize, anchor);
  assert_istrue(abs(ink(2)) <= 2);
  capHeight = ink(4) - ink(2);
  assert_istrue(capHeight > 0.6 * pixels && capHeight < 0.85 * pixels);
  ink = textInk('HHHH', 'left', 'cap', fontSizes(k), figureSize, anchor);
  assert_istrue(abs(ink(4)) <= 2.5);
  % the box of the text is larger than its capitals
  ink = textInk('HHHH', 'left', 'bottom', fontSizes(k), figureSize, anchor);
  assert_istrue(ink(2) > 0.1 * pixels && ink(2) < 0.4 * pixels);
  ink = textInk('HHHH', 'left', 'top', fontSizes(k), figureSize, anchor);
  assert_istrue(ink(4) < -0.05 * pixels && ink(4) > -0.4 * pixels);
  ink = textInk('HHHH', 'left', 'middle', fontSizes(k), figureSize, anchor);
  assert_istrue(ink(2) < 0 && ink(4) > 0);
end
%=============================================================================
% Each line of a text of several lines is aligned on its own, in the figure renderer and
% in the one used for a figure that holds a control.
for withControl = [false true]
  lines = lineInk('center', withControl, figureSize, anchor);
  assert_istrue(abs(lines(1, 1) + lines(1, 2)) <= 2.5);
  assert_istrue(abs(lines(2, 1) + lines(2, 2)) <= 2.5);
  assert_istrue(lines(2, 2) - lines(2, 1) < 0.4 * (lines(1, 2) - lines(1, 1)));
  lines = lineInk('right', withControl, figureSize, anchor);
  assert_istrue(lines(1, 2) <= 0.5 && lines(1, 2) >= -4);
  assert_istrue(lines(2, 2) <= 0.5 && lines(2, 2) >= -4);
  lines = lineInk('left', withControl, figureSize, anchor);
  assert_istrue(lines(1, 1) >= -0.5 && lines(1, 1) <= 4);
  assert_istrue(lines(2, 1) >= -0.5 && lines(2, 1) <= 4);
end
%=============================================================================
% [left right] of the ink of each of the two lines of a text, about its anchor
function lines = lineInk(horizontal, withControl, figureSize, anchor)
  f = figure('Visible', 'off', 'Position', [50 50 figureSize], 'Color', [1 1 1]);
  if withControl
    uicontrol(f, 'Style', 'text', 'String', '', 'Position', [5 5 10 10], 'BackgroundColor', [1 1 1]);
  end
  ax = axes('Parent', f, 'Units', 'pixels', 'Position', [101 101 400 300], 'Visible', 'off', ...
    'XLim', [0 1], 'YLim', [0 1]);
  text(ax, 0.5, 0.5, {'HHHHHHHHHH', 'HH'}, 'HorizontalAlignment', horizontal, ...
    'VerticalAlignment', 'middle', 'FontSize', 12, 'Color', [0 0 0]);
  drawnow();
  frame = getframe(f);
  cdata = frame.cdata;
  close(f);
  scale = size(cdata, 2) / figureSize(1);
  ink = all(cdata < 128, 3);
  rows = find(any(ink, 2));
  breaks = find(diff(rows) > 2);
  assert_isequal(numel(breaks), 1);
  first = rows(1):rows(breaks);
  second = rows(breaks + 1):rows(end);
  [~, firstCols] = find(ink(first, :));
  [~, secondCols] = find(ink(second, :));
  lines = [(min(firstCols) - 1) / scale, max(firstCols) / scale; ...
    (min(secondCols) - 1) / scale, max(secondCols) / scale] - anchor(1);
end
%=============================================================================
% [left bottom right top] of the dark ink of a text about its anchor, in figure pixels
function ink = textInk(str, horizontal, vertical, fontSize, figureSize, anchor)
  f = figure('Visible', 'off', 'Position', [50 50 figureSize], 'Color', [1 1 1]);
  ax = axes('Parent', f, 'Units', 'pixels', 'Position', [101 101 400 300], 'Visible', 'off', ...
    'XLim', [0 1], 'YLim', [0 1]);
  text(ax, 0.5, 0.5, str, 'HorizontalAlignment', horizontal, 'VerticalAlignment', vertical, ...
    'FontSize', fontSize, 'Color', [0 0 0]);
  drawnow();
  frame = getframe(f);
  cdata = frame.cdata;
  close(f);
  scale = size(cdata, 2) / figureSize(1);
  [rows, cols] = find(all(cdata < 110, 3));
  assert_isfalse(isempty(rows));
  ink = [(min(cols) - 1) / scale - anchor(1), (size(cdata, 1) - max(rows)) / scale - anchor(2), ...
    max(cols) / scale - anchor(1), (size(cdata, 1) - min(rows) + 1) / scale - anchor(2)];
end
%=============================================================================
