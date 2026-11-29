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
% In a 3D view the TightInset is the room the tick labels, the labels and the title take
% outside the plot box (Position): it follows what is drawn, on every side.
%=============================================================================
views = {[-37.5 30], [45 30], [-37.5 60], [120 30], [0 0]};
for k = 1:numel(views)
  [f, ax] = surfaceAxes();
  view(ax, views{k}(1), views{k}(2));
  drawnow();
  inset = ax.TightInset;
  drawn = decorationOverflow(f, ax);
  % the text boxes are a little larger than their ink
  assert_istrue(all(inset(1:3) >= drawn(1:3) - 2));
  assert_istrue(all(inset(1:3) <= drawn(1:3) + 8));
  close(f);
end
%=============================================================================
% the z tick labels sit on the left, the x or y ones pass the box on the right
[f, ax] = surfaceAxes();
drawnow();
perspective = ax.TightInset;
assert_istrue(perspective(1) > 15 && perspective(2) > 10 && perspective(3) > 15);
assert_isequal(perspective(4), 0);
% seen from above the axes is 2D again: nothing on the right but half a tick label
view(ax, 2);
drawnow();
flat = ax.TightInset;
assert_istrue(flat(3) < 10);
close(f);
%=============================================================================
% a z label widens the left side, a title the top, a larger font every used side
[f, ax] = surfaceAxes();
drawnow();
bare = ax.TightInset;
zlabel(ax, 'z');
drawnow();
labelled = ax.TightInset;
assert_istrue(labelled(1) > bare(1) + 10);
assert_isapprox(labelled(2:4), bare(2:4), 1e-9);
title(ax, 'T');
drawnow();
titled = ax.TightInset;
assert_istrue(titled(4) > 10);
ax.FontSize = 16;
drawnow();
large = ax.TightInset;
assert_istrue(all(large(1:3) > labelled(1:3) + 3));
close(f);
%=============================================================================
% seen edge-on, the axis that points to the viewer has no tick label to make room for
[f, ax] = surfaceAxes();
view(ax, 0, 0);
edgeOn = ax.TightInset;
assert_istrue(edgeOn(3) < 10);
close(f);
%=============================================================================
% a uiaxes keeps that room around its plot box
f = uifigure('Visible', 'off', 'Position', [100 100 560 420]);
ax = uiaxes(f, 'Position', [41 31 400 300]);
surf(ax, peaks(10));
drawnow();
outer = ax.OuterPosition;
inner = ax.InnerPosition;
margins = [inner(1:2) - outer(1:2), outer(1:2) + outer(3:4) - inner(1:2) - inner(3:4)];
assert_isapprox(margins, max(ax.TightInset, 5), 1e-6);
assert_istrue(margins(1) > 15 && margins(3) > 15);
close(f);
%=============================================================================
function [f, ax] = surfaceAxes()
  f = figure('Visible', 'off', 'Position', [100 100 560 420], 'Color', [1 1 1]);
  ax = axes('Parent', f, 'Units', 'pixels');
  surf(ax, peaks(10));
end
%=============================================================================
% how far the ink of the frame passes Position, [left bottom right top] in figure pixels
function over = decorationOverflow(f, ax)
  frame = getframe(f);
  cdata = frame.cdata;
  scale = size(cdata, 2) / f.Position(3);
  ink = any(cdata < 250, 3);
  [rows, cols] = find(ink);
  pos = ax.Position;
  left = (min(cols) - 1) / scale;
  right = max(cols) / scale;
  bottom = (size(cdata, 1) - max(rows)) / scale;
  top = (size(cdata, 1) - min(rows) + 1) / scale;
  over = [pos(1) - 1 - left, pos(2) - 1 - bottom, right - (pos(1) - 1 + pos(3)), ...
    top - (pos(2) - 1 + pos(4))];
end
%=============================================================================
