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
skip_if_portable_graphics_backend('native mouse motion events are not available.');
skip_if_display_cannot_place_figures('native mouse motion events');
% Pointer motion without any button pressed runs WindowButtonMotionFcn and
% updates CurrentPoint, whatever the window content. nelson.graphics.internal.figureMouseEvent
% delivers the event to the widget under the point, like the real pointer.
%=============================================================================
global MOTION_SEEN
%=============================================================================
% empty figure
MOTION_SEEN = {};
f = figure('Position', [300 300 400 300], 'WindowButtonMotionFcn', @record_motion);
drawnow();
assert_istrue(move_and_flush(f, [219 200]));
assert_isapprox(f.CurrentPoint, [219 200], 1e-9);
assert_isequal(numel(MOTION_SEEN), 1);
assert_isapprox(MOTION_SEEN{1}, [219 200], 1e-9);
%=============================================================================
% the same figure once the axes canvas replaced the empty drawing area
ax = axes(f, 'Position', [40 / 400 40 / 300 320 / 400 200 / 300]);
ax.XLim = [0 10];
ax.YLim = [0 100];
drawnow();
MOTION_SEEN = {};
[delivered, areaSize] = move_and_flush(f, [280 190]);
assert_istrue(delivered);
assert_isapprox(f.CurrentPoint, [280 190], 1e-9);
assert_ax_cp(ax, [280 190], areaSize);
assert_isequal(numel(MOTION_SEEN), 1);
%=============================================================================
% outside the axes box, then in normalized figure Units
assert_istrue(move_and_flush(f, [10 290]));
f.Units = 'normalized';
[delivered, areaSize] = move_and_flush(f, [200 150]);
assert_istrue(delivered);
expectedNorm = [200 150] ./ areaSize;
normTol = 1e-9 + 2 ./ areaSize;
assert_istrue(all(abs(f.CurrentPoint - expectedNorm) <= normTol));
assert_isequal(numel(MOTION_SEEN), 3);
assert_isapprox(MOTION_SEEN{2}, [10 290], 1e-9);
f.Units = 'pixels';
close(f);
%=============================================================================
% figure with a uicontrol: motion over the control reaches the figure too
MOTION_SEEN = {};
f = figure('Position', [300 300 400 300], 'WindowButtonMotionFcn', @record_motion);
uicontrol(f, 'Style', 'pushbutton', 'String', 'OK', 'Position', [10 10 100 40]);
drawnow();
assert_istrue(move_and_flush(f, [50 30]));
assert_istrue(move_and_flush(f, [300 250]));
assert_isequal(numel(MOTION_SEEN), 2);
assert_isapprox(MOTION_SEEN{1}, [50 30], 1e-9);
assert_isapprox(f.CurrentPoint, [300 250], 1e-9);
close(f);
%=============================================================================
% uifigure behaves like figure
MOTION_SEEN = {};
u = uifigure('Position', [300 300 400 300], 'WindowButtonMotionFcn', @record_motion);
drawnow();
assert_istrue(move_and_flush(u, [219 200]));
assert_isapprox(u.CurrentPoint, [219 200], 1e-9);
assert_isequal(numel(MOTION_SEEN), 1);
close(u);
%=============================================================================
% without WindowButtonMotionFcn, motion leaves CurrentPoint unchanged
f = figure('Position', [300 300 400 300]);
drawnow();
nelson.graphics.internal.figureMouseEvent(f, 'press', [20 30]);
nelson.graphics.internal.figureMouseEvent(f, 'motion', [219 200]);
assert_isapprox(f.CurrentPoint, [20 30], 1e-9);
close(f);
clear global MOTION_SEEN
%=============================================================================
function [delivered, areaSize] = move_and_flush(fig, xy)
  % areaSize is the drawing area the event was mapped against, read before the
  % page can report another size: a shown window keeps the script's Position
  % even when its canvas comes out a few pixels off (xvfb, scaled displays).
  delivered = nelson.graphics.internal.figureMouseEvent(fig, 'motion', xy);
  frame = jsondecode(nelson.graphics.internal.webDisplayList(fig));
  areaSize = [frame.width, frame.height];
  drawnow();
  pause(0.2);
end
%=============================================================================
function record_motion(src, evt)
  global MOTION_SEEN
  MOTION_SEEN{end + 1} = src.CurrentPoint;
end
%=============================================================================
function assert_ax_cp(ax, xy, areaSize)
  % The axes box is its normalized Position over the drawing area the event
  % was mapped against. Off the requested 400x300 the box is rounded to whole
  % pixels: budget two pixels per axis there; the mapping is exact otherwise.
  boxOrigin = ax.Position(1:2) .* areaSize;
  boxExtent = ax.Position(3:4) .* areaSize;
  ranges = [diff(ax.XLim), diff(ax.YLim)];
  % the pixel is read at its center
  expected = [ax.XLim(1), ax.YLim(1)] + (xy - 0.5 - boxOrigin) ./ boxExtent .* ranges;
  budget = 2 * any(areaSize ~= [400 300]);
  tol = 1e-9 + ranges .* budget ./ boxExtent;
  v = ax.CurrentPoint(1, 1:2);
  assert_istrue(all(abs(v - expected) <= tol));
end
%=============================================================================
