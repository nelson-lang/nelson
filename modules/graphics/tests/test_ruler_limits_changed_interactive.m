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
% Each zoom or pan step of the page raises one LimitsChanged event per ruler whose
% limits move, with the limits before and after that step.
f = figure('Visible', 'off', 'Position', [100 100 400 300]);
ax = axes(f);
plot(ax, 0:10, 0:10);
ax.XLim = [0 10];
ax.YLim = [0 10];
drawnow();
% a ruler has no Interruptible or BusyAction: its callback runs all the same
assert_isfalse(isprop(ax.XAxis, 'BusyAction'));
assert_isfalse(isprop(ax.XAxis, 'Interruptible'));
setappdata(f, 'limitEvents', {});
ax.XAxis.LimitsChangedFcn = @(src, event) recordLimits(f, 'x', src, event);
ax.YAxis.LimitsChangedFcn = @(src, event) recordLimits(f, 'y', src, event);
%=============================================================================
% a zoom in moves both rulers once
act(f, ax, struct('action', 'zoom', 'factor', 2));
drawnow();
events = takeEvents(f);
assert_isequal(numel(events), 2);
assert_isequal(sort({events{1}.ruler, events{2}.ruler}), {'x', 'y'});
for k = 1:2
  assert_isapprox(events{k}.OldLimits, [0 10], 1e-12);
  assert_isapprox(events{k}.NewLimits, [2.5 7.5], 1e-12);
  assert_isequal(events{k}.EventName, 'LimitsChanged');
  assert_istrue(isgraphics(events{k}.Source));
end
%=============================================================================
% a horizontal pan moves the x ruler only
act(f, ax, struct('action', 'pan', 'dxFrac', -0.1, 'dyFrac', 0));
drawnow();
events = takeEvents(f);
assert_isequal(numel(events), 1);
assert_isequal(events{1}.ruler, 'x');
assert_isapprox(events{1}.OldLimits, [2.5 7.5], 1e-12);
assert_isapprox(events{1}.NewLimits, [3 8], 1e-12);
%=============================================================================
% three pan steps give three events per ruler, one after the other
for k = 1:3
  act(f, ax, struct('action', 'pan', 'dxFrac', -0.1, 'dyFrac', 0.1));
end
drawnow();
events = takeEvents(f);
for name = {'x', 'y'}
  own = events(cellfun(@(e) strcmp(e.ruler, name{1}), events));
  assert_isequal(numel(own), 3);
  for k = 2:3
    assert_isapprox(own{k}.OldLimits, own{k - 1}.NewLimits, 1e-12);
  end
  assert_isapprox(diff(own{3}.NewLimits), 5, 1e-12);
end
%=============================================================================
% setting the limits by hand raises one event; the same limits again raise none
ax.XLim = [0 5];
drawnow();
events = takeEvents(f);
assert_isequal(numel(events), 1);
assert_isapprox(events{1}.NewLimits, [0 5], 1e-12);
ax.XLim = [0 5];
drawnow();
assert_isequal(numel(takeEvents(f)), 0);
close(f);
%=============================================================================
function act(f, ax, request)
  request.axesHandle = nelson.graphics.internal.webGraphicsHandle(ax, 'number');
  nelson.graphics.internal.webFigureAction(nelson.graphics.internal.webGraphicsHandle(f, 'number'), ...
    jsonencode(request));
end
%=============================================================================
function recordLimits(f, ruler, src, event)
  entry = struct('ruler', ruler, 'OldLimits', event.OldLimits, ...
    'NewLimits', event.NewLimits, 'EventName', event.EventName, 'Source', src);
  setappdata(f, 'limitEvents', [getappdata(f, 'limitEvents'), {entry}]);
end
%=============================================================================
function events = takeEvents(f)
  events = getappdata(f, 'limitEvents');
  setappdata(f, 'limitEvents', {});
end
%=============================================================================
