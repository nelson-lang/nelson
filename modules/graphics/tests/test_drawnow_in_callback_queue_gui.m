%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--GUI MODE-->
%=============================================================================
% A callback calls drawnow, figure, waitfor or pause while a second callback with
% the same function handle waits in the queue. In the desktop the queue is drained
% on the GUI thread while the evaluator thread waits for it: the queued callback
% must run there without waiting for the locks of the running one (it froze).
f = figure('Visible', 'off');
lb = uilistbox(f, 'Items', {'a', 'b'});
modes = {'drawnow', 'figure', 'waitfor', 'pause', 'nested', 'error'};
for k = 1:numel(modes)
  setappdata(f, 'order', {});
  set(f, 'UserData', 0);
  set(lb, 'DoubleClickedFcn', @(s, e) queued_callback(s, f, modes{k}));
  nelson.graphics.internal.uicomponentEvent(lb, 'doubleclick');
  pause(0.3);
  asserts.isequal(getappdata(f, 'order'), {'start0', 'start1', 'end'}, modes{k});
end
delete(f);
%=============================================================================
function queued_callback(src, f, mode)
  order = getappdata(f, 'order');
  first = isempty(order);
  append_order(f, sprintf('start%d', numel(order)));
  if first
    nelson.graphics.internal.uicomponentEvent(src, 'doubleclick');
    wait_for_queue(f, mode);
    append_order(f, 'end');
  else
    run_queued(f, mode);
  end
end
%=============================================================================
function wait_for_queue(f, mode)
  switch mode
    case {'drawnow', 'nested', 'error'}
      drawnow();
    case 'figure'
      figure(f);
    case 'waitfor'
      waitfor(f, 'UserData', 1);
    case 'pause'
      pause(0.05);
  end
end
%=============================================================================
function run_queued(f, mode)
  if strcmp(mode, 'nested')
    pause(0.01);
    drawnow();
  elseif strcmp(mode, 'error')
    error('Nelson:test:queuedCallback', 'expected failure of the queued callback');
  end
  set(f, 'UserData', 1);
end
%=============================================================================
function append_order(f, step)
  order = getappdata(f, 'order');
  order{end + 1} = step;
  setappdata(f, 'order', order);
end
%=============================================================================
