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
% FontSizeMode 'auto': the font of piechart and donutchart shrinks with the chart, as
% the font of an axes does. Values of the reference.
sizes = [130 98 8; 200 150 8.5; 240 180 9; 280 140 8.5; 280 210 9; 320 240 9.5; ...
  360 180 9; 360 270 9.5; 360 360 10; 400 200 9; 400 300 10];
for k = 1:size(sizes, 1)
  f = figure('Visible', 'off', 'Position', [100 100 sizes(k, 1) sizes(k, 2)]);
  p = piechart(f, [1 2 3]);
  d = donutchart(figure('Visible', 'off', 'Position', [100 100 sizes(k, 1) sizes(k, 2)]), [1 2 3]);
  assert_isequal(p.FontSize, sizes(k, 3));
  assert_isequal(d.FontSize, sizes(k, 3));
  assert_isequal(p.FontSizeMode, 'auto');
  close(f);
  close(ancestor(d, 'figure'));
end
%=============================================================================
% a tile counts as the default plot box of its grid cell
expected = [10 9 8.5 8];
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
for g = 1:4
  clf(f);
  t = tiledlayout(f, g, g);
  nexttile(t);
  p = piechart(t, [1 2 3]);
  assert_isequal(p.FontSize, expected(g));
end
%=============================================================================
% a Position given by hand is the box
expected = [8 8.5 9 10];
widths = [100 150 200 300];
for k = 1:numel(widths)
  clf(f);
  p = piechart(f, [1 2 3], 'Units', 'pixels', 'Position', [20 20 widths(k) widths(k)]);
  assert_isequal(p.FontSize, expected(k));
  % a FontSize given holds
  p.FontSize = 12;
  assert_isequal(p.FontSizeMode, 'manual');
  assert_isequal(p.FontSize, 12);
end
%=============================================================================
% the font follows a figure resized, until a FontSize is given
clf(f);
p = piechart(f, [1 2 3]);
assert_isequal(p.FontSize, 10);
f.Position = [100 100 200 150];
drawnow;
assert_isequal(p.FontSize, 8.5);
p.FontSize = 11;
f.Position = [100 100 560 420];
drawnow;
assert_isequal(p.FontSize, 11);
close(f);
%=============================================================================
