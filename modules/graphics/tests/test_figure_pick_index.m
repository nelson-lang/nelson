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
% A click on a large series reads the positions kept from the click before: they
% follow the data written again (in place, same size), the limits and the view.
% Each point is clicked three times: a scan, then the index built and read.
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes(f, 'Units', 'pixels', 'Position', [51 51 300 200], 'XLim', [0 1], 'YLim', [0 1]);
% the charts below keep the axes as they are
hold(ax, 'on');
n = 30000;
x = linspace(0, 1, n);
h = line(ax, x, 0.5 * ones(1, n), 'LineWidth', 1);
drawnow();
% y = 0.5 is the pixel row 151
assert_isequal(hits(f, [201 151]), h);
assert_isequal(hits(f, [201 201]), ax);
% the same number of values, written again
h.YData = 0.75 * ones(1, n);
assert_isequal(hits(f, [201 151]), ax);
assert_isequal(hits(f, [201 201]), h);
% one value changed: a spike at the middle of the line
y = h.YData;
y(n / 2) = 0.25;
h.YData = y;
assert_isequal(hits(f, [201 101]), h);
% limits
ax.YLim = [0.5 1];
assert_isequal(hits(f, [201 101]), ax);
assert_isequal(hits(f, [201 151]), h);
delete(h);
%=============================================================================
% scatter
ax.YLim = [0 1];
s = scatter(ax, x, 0.5 * ones(1, n));
drawnow();
assert_isequal(hits(f, [201 151]), s);
s.YData = 0.25 * ones(1, n);
assert_isequal(hits(f, [201 151]), ax);
assert_isequal(hits(f, [201 101]), s);
delete(s);
%=============================================================================
% surface: 200 x 200 vertices, seen from above
[X, Y] = meshgrid(linspace(0, 0.5, 200));
m = surface(ax, X, Y, zeros(200));
drawnow();
assert_isequal(hits(f, [101 101]), m);
assert_isequal(hits(f, [251 201]), ax);
m.XData = X + 0.5;
assert_isequal(hits(f, [101 101]), ax);
assert_isequal(hits(f, [251 101]), m);
% a turned view
view(ax, 30, 40);
drawnow();
picked = hits(f, [201 151]);
assert_istrue(isequal(picked, m) || isequal(picked, ax));
close(f);
%=============================================================================
function picked = hits(f, pixel)
  picked = [];
  for k = 1:3
    nelson.graphics.internal.figureMouseEvent(f, 'press', pixel, 'web');
    nelson.graphics.internal.figureMouseEvent(f, 'release', pixel, 'web');
    if k == 1
      picked = f.CurrentObject;
    else
      assert_isequal(f.CurrentObject, picked);
    end
  end
end
%=============================================================================
