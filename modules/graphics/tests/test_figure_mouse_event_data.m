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
% Event data of the mouse callbacks: WindowMouseData for the Window*Fcn
% callbacks (HitObject, IntersectionPoint, Point), Hit for the ButtonDownFcn
% of a graphics object (Button, IntersectionPoint).
global MOUSE_SEEN
MOUSE_SEEN = {};
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes(f, 'Position', [40 / 400 40 / 300 320 / 400 200 / 300], ...
  'XLim', [0 10], 'YLim', [0 100]);
h = line('Parent', ax, 'XData', [0 10], 'YData', [0 100], 'LineWidth', 4);
drawnow();
f.WindowButtonDownFcn = @(src, evt) record_mouse('down', evt);
f.WindowButtonUpFcn = @(src, evt) record_mouse('up', evt);
f.WindowButtonMotionFcn = @(src, evt) record_mouse('motion', evt);
h.ButtonDownFcn = @(src, evt) record_mouse('line', evt);
% [200 140] is read at its center: x = 159.5 / 32, y = 99.5 / 2 of the axes, on the line
nelson.graphics.internal.figureMouseEvent(f, 'press', [200 140], 'web', struct('Button', 3));
nelson.graphics.internal.figureMouseEvent(f, 'motion', [40 20], 'web');
nelson.graphics.internal.figureMouseEvent(f, 'release', [40 20], 'web');
drawnow();
assert_isequal(cellfun(@(e) e{1}, MOUSE_SEEN, 'UniformOutput', false), ...
  {'down', 'line', 'motion', 'up'});
down = MOUSE_SEEN{1}{2};
assert_isequal(class(down), 'WindowMouseData');
assert_isequal(down.EventName, 'WindowMousePress');
assert_isequal(down.HitObject, h);
assert_isapprox(down.IntersectionPoint, [159.5 / 32, 99.5 / 2, 0], 1e-9);
assert_isequal(down.Point, [200 140]);
assert_isequal(down.Source, f);
hit = MOUSE_SEEN{2}{2};
assert_isequal(class(hit), 'Hit');
assert_isequal(hit.EventName, 'Hit');
assert_isequal(hit.Button, 3);
assert_isapprox(hit.IntersectionPoint, [159.5 / 32, 99.5 / 2, 0], 1e-9);
assert_isequal(hit.Source, h);
% outside the axes: no hit object, no intersection
motion = MOUSE_SEEN{3}{2};
assert_isequal(motion.EventName, 'WindowMouseMotion');
assert_istrue(isempty(motion.HitObject));
assert_istrue(all(isnan(motion.IntersectionPoint)));
assert_isequal(motion.Point, [40 20]);
assert_isequal(MOUSE_SEEN{4}{2}.EventName, 'WindowMouseRelease');
%=============================================================================
% a press on the axes background gives the axes its Hit, with a left button
MOUSE_SEEN = {};
ax.ButtonDownFcn = @(src, evt) record_mouse('axes', evt);
nelson.graphics.internal.figureMouseEvent(f, 'press', [72 220], 'web');
nelson.graphics.internal.figureMouseEvent(f, 'release', [72 220], 'web');
drawnow();
hit = MOUSE_SEEN{2}{2};
assert_isequal(MOUSE_SEEN{2}{1}, 'axes');
assert_isequal(hit.Button, 1);
assert_isapprox(hit.IntersectionPoint, [31.5 / 32, 179.5 / 2, 0], 1e-9);
assert_isequal(MOUSE_SEEN{1}{2}.HitObject, ax);
close(f);
%=============================================================================
function record_mouse(name, evt)
  global MOUSE_SEEN
  MOUSE_SEEN{end + 1} = {name, evt};
end
%=============================================================================
