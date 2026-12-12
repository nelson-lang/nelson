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
% rbbox and dragrect follow the pointer while the button pressed before the call is held;
% the pointer moves and the release are injected by a timer.
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
plot(1:10);
drawnow();
% no button held: the initial rectangles at once
assert_isequal(rbbox([10 20 30 40]), [10 20 30 40]);
assert_isequal(dragrect([10 20 30 40; 1 2 3 4]), [10 20 30 40; 1 2 3 4]);
%=============================================================================
moves = {{'motion', [150 130]}, {'probe'}, {'release', [170 150]}};
nelson.graphics.internal.figureMouseEvent(f, 'press', [100 100], 'web');
t = track_events(f, moves);
r = rbbox([100 100 0 0]);
delete(t);
assert_isequal(r, [100 100 70 50]);
% the page ran none of its gestures while the box was tracked
assert_isfalse(getappdata(f, 'gestures'));
assert_istrue(isfield(jsondecode(nelson.graphics.internal.webDisplayList(f)), 'rotatableAxes'));
% the box is drawn while it is tracked, and removed after
assert_isequal(getappdata(f, 'outline'), 4);
assert_isequal(dotted_lines(f), 0);
%=============================================================================
% the fixed corner is given: the opposite corner follows the pointer
nelson.graphics.internal.figureMouseEvent(f, 'press', [100 100], 'web');
t = track_events(f, moves);
r = rbbox([100 100 50 50], [150 150]);
delete(t);
assert_isequal(r, [150 150 20 0]);
%=============================================================================
% steps of 20 pixels
nelson.graphics.internal.figureMouseEvent(f, 'press', [100 100], 'web');
t = track_events(f, moves);
r = rbbox([100 100 0 0], [100 100], 20);
delete(t);
assert_isequal(r, [100 100 80 60]);
%=============================================================================
% no argument: from the current point of the figure
nelson.graphics.internal.figureMouseEvent(f, 'press', [100 100], 'web');
p = f.CurrentPoint;
t = track_events(f, moves);
r = rbbox();
delete(t);
assert_isequal(r, [p 70 50]);
%=============================================================================
% figure units
f.Units = 'normalized';
nelson.graphics.internal.figureMouseEvent(f, 'press', [100 100], 'web');
t = track_events(f, moves);
r = rbbox([0.1 0.1 0 0]);
delete(t);
assert_isapprox(r, [0.1 0.1 70 / 400 50 / 300], 1e-12);
f.Units = 'pixels';
%=============================================================================
nelson.graphics.internal.figureMouseEvent(f, 'press', [100 100], 'web');
t = track_events(f, moves);
r = dragrect([10 20 30 40; 50 60 10 10]);
delete(t);
assert_isequal(r, [80 70 30 40; 120 110 10 10]);
nelson.graphics.internal.figureMouseEvent(f, 'press', [100 100], 'web');
t = track_events(f, moves);
r = dragrect([10 20 30 40], 20);
delete(t);
assert_isequal(r, [90 80 30 40]);
%=============================================================================
assert_checkerror('rbbox([1 2 3])', _('Rectangles must be an array of [x y width height] rows.'));
assert_checkerror('rbbox([1 2 3 4; 5 6 7 8])', _('Rectangles must be an array of [x y width height] rows.'));
assert_checkerror('dragrect({1})', _('Rectangles must be an array of [x y width height] rows.'));
assert_checkerror('rbbox([1 2 3 4], [1 2 3])', _('Fixed point must be a real vector of 2 values.'));
assert_checkerror('rbbox([1 2 3 4], [1 2], [1 2])', _('Step size must be a real scalar.'));
assert_checkerror('dragrect([1 2 3 4], ''a'')', _('Step size must be a real scalar.'));
close(f);
%=============================================================================
function t = track_events(f, steps)
  setappdata(f, 'gestures', true);
  t = timer('ExecutionMode', 'fixedSpacing', 'Period', 0.05, 'StartDelay', 0.1, ...
    'TasksToExecute', numel(steps), 'TimerFcn', @(src, ~) track_step(f, steps, src));
  start(t);
end
%=============================================================================
function n = dotted_lines(f)
  primitives = jsondecode(nelson.graphics.internal.webDisplayList(f)).primitives;
  if ~iscell(primitives)
    primitives = num2cell(primitives);
  end
  n = sum(cellfun(@(p) strcmp(p.kind, 'line') && isfield(p, 'dash'), primitives));
end
%=============================================================================
function track_step(f, steps, t)
  step = steps{t.TasksExecuted};
  switch step{1}
    case 'probe'
      setappdata(f, 'gestures', isfield(jsondecode(nelson.graphics.internal.webDisplayList(f)), 'rotatableAxes'));
      setappdata(f, 'outline', dotted_lines(f));
    otherwise
      nelson.graphics.internal.figureMouseEvent(f, step{1}, step{2}, 'web');
  end
end
%=============================================================================
