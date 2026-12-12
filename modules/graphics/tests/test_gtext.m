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
% gtext: each text lands where the mouse is clicked, clicks injected by a timer.
% Pixel (px, py) is the data point ((px - 40.5) / 32, (py - 40.5) / 20).
data = @(pixels) [(pixels(:, 1) - 40.5) / 32, (pixels(:, 2) - 40.5) / 20];
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes(f, 'Units', 'pixels', 'Position', [41 41 320 200], 'XLim', [0 10], 'YLim', [0 10]);
drawnow();
t = gtext_clicks(f, {[200 140]});
h = gtext('peak');
delete(t);
assert_isequal(h.Type, 'text');
assert_isequal(h.Parent, ax);
assert_isequal(h.String, 'peak');
assert_isapprox(h.Position, [data([200 140]), 0], 1e-9);
assert_isequal(f.Pointer, 'arrow');
%=============================================================================
% one click per element, the text properties given
t = gtext_clicks(f, {[104 80], [264 220], [72 60]});
h = gtext({'first', 'second', 'third'}, 'Color', 'r', 'FontSize', 14, 'HorizontalAlignment', 'center');
delete(t);
assert_isequal(size(h), [3 1]);
assert_isequal({h.String}, {'first', 'second', 'third'});
assert_isapprox(h(2).Position(1:2), data([264 220]), 1e-9);
assert_isequal(h(3).Color, [1 0 0]);
assert_isequal(h(1).FontSize, 14);
assert_isequal(h(1).HorizontalAlignment, 'center');
% a row of a character matrix per click, a string array
t = gtext_clicks(f, {[104 80], [264 220]});
h = gtext(['ab'; 'cd']);
delete(t);
assert_isequal({h.String}, {'ab', 'cd'});
t = gtext_clicks(f, {[104 80]});
h = gtext("label");
delete(t);
assert_isequal(h.String, 'label');
%=============================================================================
% closing the figure ends the wait
t = gtext_clicks(f, {'close'});
assert_checkerror('gtext(''lost'')', _('Interrupted by figure deletion.'));
delete(t);
%=============================================================================
msg = 'The text must be a character vector, a character array, a cell array or a string array.';
assert_checkerror('gtext(3)', msg, 'Nelson:gtext:invalidText');
assert_checkerror('gtext(''a'', ''Color'')', 'Name-value arguments must come in pairs.', 'Nelson:gtext:invalidOption');
%=============================================================================
function t = gtext_clicks(f, steps)
  t = timer('ExecutionMode', 'fixedSpacing', 'Period', 0.1, 'StartDelay', 0.2, ...
    'TasksToExecute', numel(steps), 'TimerFcn', @(src, ~) gtext_step(f, steps, src));
  start(t);
end
%=============================================================================
function gtext_step(f, steps, t)
  step = steps{t.TasksExecuted};
  if ischar(step)
    close(f);
    return
  end
  nelson.graphics.internal.figureMouseEvent(f, 'press', step, 'web', struct('Button', 1));
  nelson.graphics.internal.figureMouseEvent(f, 'release', step, 'web');
end
%=============================================================================
