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
% stackedplot layout: the panels start at 0.13 of the figure width or after
% the widest display label and y-tick labels; y-tick labels that would cross
% the top or bottom of a panel are blank and the exponent follows the labels
% shown; only the bottom panel shows its x ruler, and the x-ticks of every
% panel follow the panel width; each display label ends at the tick labels of
% its own panel.
%=============================================================================
data = magic(4) * 1000;
expectedLeft = [400 300 85.467; 560 420 85.267; 300 200 85.467];
for k = 1:size(expectedLeft, 1)
  w = expectedLeft(k, 1);
  f = figure('Visible', 'off', 'Position', [100 100 expectedLeft(k, 1:2)]);
  h = stackedplot(f, data);
  drawnow();
  % within a pixel
  assert_istrue(abs(h.Position(1) * w + 1 - expectedLeft(k, 3)) < 0.5);
  assert_isapprox(h.Position([2 4]), [0.11 0.815], 1e-12);
  delete(f);
end
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
h = stackedplot(f, data);
drawnow();
panels = h.Children;
% top panel first
assert_isequal(panels(1).YTickLabel', {'', '1', ''});
assert_isequal(panels(1).YAxis.Exponent, 4);
assert_isequal(panels(2).YTickLabel', {'', '4000', '6000', '8000', '10000', '12000', ''});
assert_isequal(panels(3).YTickLabel', {'5000', '10000', ''});
assert_isequal(panels(4).YTickLabel', {'', '4000', '6000', '8000', '10000', ''});
assert_isequal(panels(4).YAxis.Exponent, 0);
for k = 1:3
  assert_isequal(char(panels(k).XAxis.Visible), 'off');
end
assert_isequal(char(panels(4).XAxis.Visible), 'on');
% the display label of the top panel (one digit) ends right of the others
labelX = zeros(1, 4);
for k = 1:4
  t = findall(panels(k), 'Type', 'text');
  t = t(strncmp({t.String}, 'Column', 6));
  labelX(k) = t(1).Position(1);
end
assert_istrue(all(labelX(1) > labelX(2:4)));
assert_isapprox(labelX(2:4), labelX([2 2 2]), 1e-12);
delete(f);
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 560 420]);
h = stackedplot(f, data);
drawnow();
assert_isequal(h.Children(1).YTickLabel', {'0.5', '1', '1.5'});
assert_isequal(h.Children(4).YTickLabel', {'2000', '4000', '6000', '8000', '10000', '12000'});
delete(f);
%=============================================================================
% narrow panels: the x-ticks follow the width given by the layout
f = figure('Visible', 'off', 'Position', [100 100 300 200]);
h = stackedplot(f, magic(4));
drawnow();
for k = 1:4
  assert_isequal(h.Children(k).XTick, [1 2 3 4]);
  assert_isequal(h.Children(k).XTickMode, 'auto');
end
delete(f);
%=============================================================================
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
h = stackedplot(f, [1 2 3 4; 200 300 400 500; 0.5 1.5 2.5 3.5]');
drawnow();
assert_istrue(abs(h.Position(1) * 400 + 1 - 73.467) < 0.5);
assert_isequal(h.Children(1).YTickLabel', {'', '2', '3', ''});
assert_isequal(h.Children(2).YTickLabel', {'', '300', '400', ''});
assert_isequal(h.Children(3).YTickLabel', {'1', '2', '3'});
delete(f);
%=============================================================================
% grid acts on the chart
f = figure('Visible', 'off');
h = stackedplot(f, magic(4));
grid(h, 'on');
assert_isequal(char(h.GridVisible), 'on');
grid(h);
assert_isequal(char(h.GridVisible), 'off');
assert_checkerror('grid(h, ''minor'')', 'Unknown command option.');
delete(f);
%=============================================================================
