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
% Picking of every series drawn in an axes: a press on what the series draws
% hits it. The axes spans [0 10] x [0 10] on pixels 40..360 x 40..240.
[f, ax] = pick_axes();
b = bar(ax, [2 5 8], [6 6 6]);
assert_isequal(pick_at(f, 5, 3), b);
assert_isequal(pick_at(f, 3.5, 3), ax);
close(f);
%=============================================================================
[f, ax] = pick_axes();
s = stem(ax, 5, 6);
assert_isequal(pick_at(f, 5, 3), s);
close(f);
%=============================================================================
[f, ax] = pick_axes();
s = stairs(ax, [0 5 10], [2 2 2]);
assert_isequal(pick_at(f, 3, 2), s);
assert_isequal(pick_at(f, 3, 6), ax);
close(f);
%=============================================================================
[f, ax] = pick_axes();
e = errorbar(ax, 5, 5, 2);
assert_isequal(pick_at(f, 5, 6.5), e);
close(f);
%=============================================================================
[f, ax] = pick_axes();
r = rectangle(ax, 'Position', [2 2 4 4]);
% the edge is hit, the inside of a rectangle with no face is not
assert_isequal(pick_at(f, 2, 4), r);
assert_isequal(pick_at(f, 4, 4), ax);
r.FaceColor = 'r';
assert_isequal(pick_at(f, 4, 4), r);
close(f);
%=============================================================================
[f, ax] = pick_axes();
c = xline(ax, 7);
assert_isequal(pick_at(f, 7, 5), c);
close(f);
%=============================================================================
[f, ax] = pick_axes();
a = animatedline(ax, [1 9], [5 5]);
assert_isequal(pick_at(f, 4, 5), a);
close(f);
%=============================================================================
[f, ax] = pick_axes();
h = histogram(ax, [1 1 2 2 2], [0 5 10]);
assert_isequal(pick_at(f, 2.5, 2), h);
close(f);
%=============================================================================
% a line in a group is hit; with HitTest 'off' the click goes to the group,
% then to the axes when the group does not take it either
[f, ax] = pick_axes();
g = hggroup(ax);
l = line('Parent', g, 'XData', [1 9], 'YData', [5 5]);
assert_isequal(pick_at(f, 4, 5), l);
l.HitTest = 'off';
assert_isequal(pick_at(f, 4, 5), g);
g.HitTest = 'off';
assert_isequal(pick_at(f, 4, 5), ax);
close(f);
%=============================================================================
% a line in a transform is hit where the transform draws it
[f, ax] = pick_axes();
t = hgtransform(ax, 'Matrix', makehgtform('translate', [0 3 0]));
l = line('Parent', t, 'XData', [1 9], 'YData', [2 2]);
assert_isequal(pick_at(f, 4, 5), l);
assert_isequal(pick_at(f, 4, 2), ax);
close(f);
%=============================================================================
% HitTest 'off' passes the click to the axes, not to the object below;
% PickableParts 'none' lets the object below take it
[f, ax] = pick_axes();
b = bar(ax, [4 5 6], [8 8 8]);
l = line(ax, [0 10], [4 4], 'LineWidth', 3);
assert_isequal(pick_at(f, 5, 4), l);
l.HitTest = 'off';
assert_isequal(pick_at(f, 5, 4), ax);
l.HitTest = 'on';
l.PickableParts = 'none';
assert_isequal(pick_at(f, 5, 4), b);
close(f);
%=============================================================================
% an object clipped to the axes is not hit outside the plot box
[f, ax] = pick_axes();
l = line(ax, [-5 15], [5 5]);
assert_istrue(isempty(pick_pixel(f, 20, 140)));
l.Clipping = 'off';
assert_isequal(pick_pixel(f, 20, 140), l);
close(f);
%=============================================================================
[f, ax] = pick_axes();
q = quiver(ax, 2, 5, 6, 0, 0);
assert_isequal(pick_at(f, 5, 5), q);
close(f);
%=============================================================================
[f, ax] = pick_axes();
[X, Y] = meshgrid(0:10, 0:10);
[~, c] = contour(ax, X, Y, X, [5 5]);
assert_isequal(pick_at(f, 5, 3), c);
assert_isequal(pick_at(f, 2, 3), ax);
close(f);
%=============================================================================
% a hidden object takes clicks only with PickableParts 'all'
[f, ax] = pick_axes();
l = line(ax, [0 10], [5 5], 'Visible', 'off');
assert_isequal(pick_at(f, 4, 5), ax);
l.PickableParts = 'all';
assert_isequal(pick_at(f, 4, 5), l);
close(f);
%=============================================================================
% a click in an axes makes it the current axes
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax1 = axes(f, 'Units', 'pixels', 'Position', [20 20 150 150]);
ax2 = axes(f, 'Units', 'pixels', 'Position', [220 20 150 150]);
assert_isequal(f.CurrentAxes, ax2);
pick_pixel(f, 90, 90);
assert_isequal(f.CurrentAxes, ax1);
assert_isequal(gca(), ax1);
close(f);
%=============================================================================
function [f, ax] = pick_axes()
  f = figure('Visible', 'off', 'Position', [100 100 400 300]);
  ax = axes(f, 'Units', 'pixels', 'Position', [40 40 320 200], ...
    'XLim', [0 10], 'YLim', [0 10]);
  hold(ax, 'on');
end
%=============================================================================
function h = pick_at(f, x, y)
  h = pick_pixel(f, 40 + x * 32, 40 + y * 20);
end
%=============================================================================
function h = pick_pixel(f, px, py)
  drawnow();
  nelson.graphics.internal.figureMouseEvent(f, 'press', [px py], 'web');
  nelson.graphics.internal.figureMouseEvent(f, 'release', [px py], 'web');
  h = nelson.graphics.internal.figurePointerState(f).HitObject;
end
%=============================================================================
