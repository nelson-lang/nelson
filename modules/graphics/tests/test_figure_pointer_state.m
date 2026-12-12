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
% Each figure keeps its own pointer state: positions, the press of the current
% drag, button, modifiers, click count, wheel notches, objects hit and captured.
f1 = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax1 = axes(f1, 'Position', [40 / 400 40 / 300 320 / 400 200 / 300], ...
  'XLim', [0 10], 'YLim', [0 100]);
h = line('Parent', ax1, 'XData', [0 10], 'YData', [0 100], 'LineWidth', 4);
f2 = figure('Visible', 'off', 'Position', [600 100 400 300]);
ax2 = axes(f2, 'Position', [0.1 0.1 0.8 0.8]);
surf(ax2, peaks(10));
view(ax2, -37.5, 30);
drawnow();
s = nelson.graphics.internal.figurePointerState(f1);
assert_isequal(fieldnames(s), {'Position'; 'PreviousPosition'; 'PressPosition'; 'Button'; ...
  'Modifiers'; 'ClickCount'; 'WheelCount'; 'HitObject'; 'HitAxes'; 'CaptureObject'; ...
  'RotatingAxes'; 'Inside'});
assert_isequal(s.Button, 0);
assert_isequal(s.Modifiers, cell(1, 0));
assert_istrue(isempty(s.HitObject));
%=============================================================================
% a press on the line, a shift and right button
nelson.graphics.internal.figureMouseEvent(f1, 'press', [200 140], 'web', struct('Button', 3, 'Modifiers', {{'shift'}}));
s = nelson.graphics.internal.figurePointerState(f1);
assert_isequal(s.Position, [200 140]);
assert_isequal(s.PressPosition, [200 140]);
assert_isequal(s.Button, 3);
assert_isequal(s.Modifiers, {'shift'});
assert_isequal(s.ClickCount, 1);
assert_isequal(s.HitObject, h);
assert_isequal(s.HitAxes, ax1);
assert_isequal(s.CaptureObject, h);
assert_istrue(isempty(s.RotatingAxes));
%=============================================================================
% a drag in the second figure does not touch the first one
center = getpixelposition(f2);
center = center(3:4) / 2;
nelson.graphics.internal.figureMouseEvent(f2, 'press', center, 'web');
s2 = nelson.graphics.internal.figurePointerState(f2);
assert_isequal(s2.RotatingAxes, ax2);
assert_isequal(s2.HitAxes, ax2);
nelson.graphics.internal.figureMouseEvent(f2, 'motion', center + [20 0], 'web');
assert_isapprox(ax2.View, [-47.5 30], 1e-10);
s2 = nelson.graphics.internal.figurePointerState(f2);
assert_isequal(s2.PreviousPosition, center);
assert_isequal(s2.Position, center + [20 0]);
assert_isequal(s2.PressPosition, center);
s = nelson.graphics.internal.figurePointerState(f1);
assert_isequal(s.Button, 3);
assert_isequal(s.CaptureObject, h);
%=============================================================================
% the releases end each drag
nelson.graphics.internal.figureMouseEvent(f2, 'release', center + [20 0], 'web');
nelson.graphics.internal.figureMouseEvent(f1, 'release', [210 150], 'web');
s = nelson.graphics.internal.figurePointerState(f1);
assert_isequal(s.Button, 0);
assert_istrue(isempty(s.CaptureObject));
assert_isequal(s.HitObject, h);
assert_isequal(s.PreviousPosition, [200 140]);
assert_isequal(nelson.graphics.internal.figurePointerState(f2).Button, 0);
assert_istrue(isempty(nelson.graphics.internal.figurePointerState(f2).RotatingAxes));
%=============================================================================
% a double click and the wheel
nelson.graphics.internal.figureMouseEvent(f1, 'press', [30 20], 'web', struct('ClickCount', 2));
s = nelson.graphics.internal.figurePointerState(f1);
assert_isequal(s.ClickCount, 2);
assert_istrue(isempty(s.HitObject));
assert_istrue(isempty(s.HitAxes));
nelson.graphics.internal.figureMouseEvent(f1, 'release', [30 20], 'web');
nelson.graphics.internal.figureMouseEvent(f1, 'scroll', [60 70], 'web', struct('VerticalScrollCount', -2));
s = nelson.graphics.internal.figurePointerState(f1);
assert_isequal(s.WheelCount, [-2 0]);
assert_isequal(s.Position, [60 70]);
%=============================================================================
% a deleted hit object reads empty
delete(h);
s = nelson.graphics.internal.figurePointerState(f1);
assert_istrue(isempty(s.HitObject));
assert_checkerror('nelson.graphics.internal.figurePointerState(ax1)', _('Figure object expected.'));
close([f1 f2]);
%=============================================================================
