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
% A WindowButtonDownFcn queues a button release, then reaches drawnow or pause.
% Interruptible 'on': the release runs there. Interruptible 'off': it waits for
% the end of the running callback ('queue') or is dropped ('cancel').
cases = {
  'on', 'queue', 'drawnow', {'down-start', 'up', 'down-end'}
  'on', 'cancel', 'drawnow', {'down-start', 'up', 'down-end'}
  'on', 'queue', 'pause', {'down-start', 'up', 'down-end'}
  'off', 'queue', 'drawnow', {'down-start', 'down-end', 'up'}
  'off', 'queue', 'pause', {'down-start', 'down-end', 'up'}
  'off', 'cancel', 'drawnow', {'down-start', 'down-end'}
  'off', 'cancel', 'pause', {'down-start', 'down-end'}
  };
for k = 1:size(cases, 1)
  f = figure('Visible', 'off', 'Position', [100 100 300 200]);
  f.Interruptible = cases{k, 1};
  f.BusyAction = cases{k, 2};
  setappdata(f, 'callbackLog', {});
  f.WindowButtonDownFcn = @(src, ~) buttonDown(src, cases{k, 3});
  f.WindowButtonUpFcn = @(src, ~) logCallback(src, 'up');
  nelson.graphics.internal.figureMouseEvent(f, 'press', [100 100], 'web');
  % a callback queued by a running callback waits for the next drain
  drawnow();
  drawnow();
  assert_isequal(getappdata(f, 'callbackLog'), cases{k, 4});
  close(f);
end
%=============================================================================
function buttonDown(f, interruption)
  logCallback(f, 'down-start');
  nelson.graphics.internal.figureMouseEvent(f, 'release', [100 100], 'web');
  if strcmp(interruption, 'pause')
    pause(0.01);
  else
    drawnow();
  end
  logCallback(f, 'down-end');
end
%=============================================================================
function logCallback(f, name)
  setappdata(f, 'callbackLog', [getappdata(f, 'callbackLog'), {name}]);
end
%=============================================================================
