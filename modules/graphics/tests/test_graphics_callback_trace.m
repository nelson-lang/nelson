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
% The callback trace logs the input callbacks in the order they run, with the
% figure state at that moment.
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes(f, 'Position', [40 / 400 40 / 300 320 / 400 200 / 300], ...
  'XLim', [0 10], 'YLim', [0 100]);
h = line('Parent', ax, 'XData', [0 10], 'YData', [0 100]);
drawnow();
nelson.graphics.internal.callbackTrace('start', [f, ax, h]);
assert_isequal(class(f.WindowButtonDownFcn), 'function_handle');
nelson.graphics.internal.figureMouseEvent(f, 'press', [200 140], 'web');
nelson.graphics.internal.figureMouseEvent(f, 'release', [200 140], 'web');
drawnow();
trace = nelson.graphics.internal.callbackTrace('read');
names = cellfun(@(e) e.Name, trace, 'UniformOutput', false);
assert_isequal(names, {'figure.WindowButtonDownFcn', 'line.ButtonDownFcn', 'figure.WindowButtonUpFcn'});
assert_isequal(trace{2}.CurrentObject, h);
assert_isequal(trace{2}.SelectionType, 'normal');
assert_isequal(trace{1}.EventData.EventName, 'WindowMousePress');
% a right click on the axes background
nelson.graphics.internal.callbackTrace('clear');
nelson.graphics.internal.figureMouseEvent(f, 'press', [72 220], 'web', struct('Button', 3));
drawnow();
trace = nelson.graphics.internal.callbackTrace('read');
names = cellfun(@(e) e.Name, trace, 'UniformOutput', false);
assert_isequal(names, {'figure.WindowButtonDownFcn', 'axes.ButtonDownFcn'});
assert_isequal(trace{2}.SelectionType, 'alt');
assert_isequal(trace{2}.CurrentObject, ax);
% the wheel
nelson.graphics.internal.callbackTrace('clear');
nelson.graphics.internal.figureMouseEvent(f, 'scroll', [72 220], 'web', struct('VerticalScrollCount', 1));
drawnow();
trace = nelson.graphics.internal.callbackTrace('read');
assert_isequal(trace{1}.Name, 'figure.WindowScrollWheelFcn');
assert_checkerror('nelson.graphics.internal.callbackTrace(''bogus'')', ...
  _('Command must be ''start'', ''read'' or ''clear''.'));
close(f);
%=============================================================================
