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
% The title band of a panel is drawn about 1.23 font pixels high, taller than the one
% InnerPosition counts: in a figure it hides the top of the children, in a uifigure the
% children are drawn over it. Heights of the reference, in pixels (the top of the
% children within a pixel).
cases = {8, 14, 17; 20, 34, 36; 40, 67, 69};
for k = 1:size(cases, 1)
  f = figure('Visible', 'off', 'Position', [100 100 400 400], 'Color', 'w');
  p = uipanel(f, 'Units', 'pixels', 'Position', [50 50 300 300], 'Title', 'Panel gy', ...
    'FontSize', cases{k, 1}, 'BackgroundColor', 'w');
  inner = p.InnerPosition;
  uicontrol(p, 'Style', 'text', 'String', '', 'Units', 'normalized', 'Position', [0 0 1 1], ...
    'BackgroundColor', [0 0 1]);
  [band, blueTop] = panelBand(getframe(f));
  assert_isequal(band, cases{k, 2});
  assert_istrue(abs(blueTop - cases{k, 3}) <= 1);
  % the layout keeps a band of the font size
  assert_isapprox(inner(4), 300 - 1 - round(cases{k, 1} * 4 / 3), 1);
  close(f);
end
%=============================================================================
% an axes in the panel is hidden the same way
f = figure('Visible', 'off', 'Position', [100 100 400 400], 'Color', 'w');
p = uipanel(f, 'Units', 'pixels', 'Position', [50 50 300 300], 'Title', 'Panel gy', ...
  'FontSize', 20, 'BackgroundColor', 'w');
axes(p, 'Units', 'normalized', 'Position', [0 0 1 1], 'Color', [0 0 1], 'XColor', 'none', ...
  'YColor', 'none');
[band, blueTop] = panelBand(getframe(f));
assert_isequal(band, 34);
assert_isequal(blueTop, 36);
close(f);
%=============================================================================
% uifigure: FontSize in pixels, a taller band, children drawn over it
cases = {8, 15; 20, 30; 40, 54};
for k = 1:size(cases, 1)
  f = uifigure('Visible', 'off', 'Position', [100 100 400 400], 'Color', 'w');
  p = uipanel(f, 'Position', [50 50 300 300], 'Title', 'Panel gy', 'FontSize', cases{k, 1}, ...
    'BackgroundColor', 'w');
  l = uilabel(p, 'Text', '', 'Position', [0 0 300 100], 'BackgroundColor', [0 0 1]);
  band = panelBand(getframe(f));
  assert_isequal(band, cases{k, 2});
  l.Position = [0 0 300 300];
  img = double(getframe(f).cdata);
  blue = img(:, :, 3) > 200 & img(:, :, 1) < 60 & img(:, :, 2) < 60;
  % the label covers the title, up to the top edge of the panel
  assert_istrue(find(any(blue, 2), 1) <= 53);
  close(f);
end
%=============================================================================
function [band, blueTop] = panelBand(frame)
  img = double(frame.cdata);
  blue = img(:, :, 3) > 200 & img(:, :, 1) < 60 & img(:, :, 2) < 60;
  rows = find(any(blue, 2));
  column = mean(img(:, 300, :), 3);
  lines = find(column(1:rows(1) - 1) < 200);
  band = lines(end) - lines(1);
  blueTop = rows(1) - lines(1);
end
%=============================================================================
