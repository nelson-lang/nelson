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
% ginput: points clicked while it waits, injected by a timer. A pixel is read at its
% center: pixel (px, py) is the data point ((px - 40.5) / 32, (py - 40.5) / 20).
data = @(pixels) [(pixels(:, 1) - 40.5) / 32, (pixels(:, 2) - 40.5) / 20];
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes(f, 'Units', 'pixels', 'Position', [41 41 320 200], ...
  'XLim', [0 10], 'YLim', [0 10]);
drawnow();
f.Pointer = 'arrow';
% two clicks: left, then right
t = ginput_events(f, {{'press', [200 140], 1}, {'press', [104 80], 3}});
[x, y, button] = ginput(2);
delete(t);
expected = data([200 140; 104 80]);
assert_isapprox([x, y], expected, 1e-9);
assert_isequal(button, [1; 3]);
assert_isequal(f.Pointer, 'arrow');
%=============================================================================
% until Return: a key adds a point with its character code, Backspace removes
% the last point
t = ginput_events(f, {{'press', [200 140], 1}, {'key', 'a'}, {'key', char(8)}, ...
  {'press', [264 220], 2}, {'key', char(13)}});
points = ginput();
delete(t);
assert_isapprox(points, data([200 140; 264 220]), 1e-9);
%=============================================================================
% a key gives its code
t = ginput_events(f, {{'key', 'z'}});
[~, ~, button] = ginput(1);
delete(t);
assert_isequal(button, double('z'));
%=============================================================================
% zero points: returns at once
[x, y] = ginput(0);
assert_istrue(isempty(x) && isempty(y));
%=============================================================================
% closing the figure ends the wait
t = ginput_events(f, {{'close'}});
assert_checkerror('ginput(1)', _('Interrupted by figure deletion.'));
delete(t);
%=============================================================================
assert_checkerror('ginput(-1)', _('Number of points must be a nonnegative integer.'));
assert_checkerror('ginput(1.5)', _('Number of points must be a nonnegative integer.'));
%=============================================================================
function t = ginput_events(f, steps)
  t = timer('ExecutionMode', 'fixedSpacing', 'Period', 0.1, 'StartDelay', 0.2, ...
    'TasksToExecute', numel(steps), 'TimerFcn', @(src, ~) ginput_step(f, steps, src));
  start(t);
end
%=============================================================================
function ginput_step(f, steps, t)
  step = steps{t.TasksExecuted};
  switch step{1}
    case 'press'
      gesture = struct('Button', step{3});
      nelson.graphics.internal.figureMouseEvent(f, 'press', step{2}, 'web', gesture);
      nelson.graphics.internal.figureMouseEvent(f, 'release', step{2}, 'web');
    case 'key'
      nelson.graphics.internal.webFigureKeyEvent(f, true, step{2}, lower(step{2}), false, false, false, false);
    case 'close'
      close(f);
  end
end
%=============================================================================
