%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function uiwait(varargin)
  % uiwait(fig, timeout): waits until uiresume(fig) is called, the figure is deleted
  % or the timeout (seconds) elapses.
  narginchk(0, 2);
  if nargin == 0
    fig = gcf();
  else
    fig = varargin{1};
  end
  if ~isFigureObject(fig)
    error('Nelson:uiwait:invalidInputType', 'Figure object expected.');
  end
  waitTimer = [];
  if nargin == 2
    waitTimer = timeoutTimer(fig, varargin{2});
  end
  set(fig, 'WaitStatus', 'waiting');
  if ~isempty(waitTimer)
    cleanup = onCleanup(@() removeTimer(waitTimer));
    start(waitTimer);
  end
  waitfor(fig, 'WaitStatus', 'inactive');
end
%=============================================================================
function tf = isFigureObject(fig)
  tf = isscalar(fig) && isgraphics(fig) && strcmp(get(fig, 'Type'), 'figure');
end
%=============================================================================
function waitTimer = timeoutTimer(fig, timeout)
  if ~isnumeric(timeout) || ~isscalar(timeout) || ~isreal(timeout)
    error('Nelson:uiwait:invalidTimeout', 'Timeout must be a numeric value.');
  end
  waitTimer = [];
  if isinf(timeout)
    return
  end
  delay = double(timeout);
  if ~(delay >= 1)
    warning('Nelson:uiwait:timeoutTooShort', 'Timeout below one second: one second is used.');
    delay = 1;
  end
  waitTimer = timer('StartDelay', delay, 'TimerFcn', @(~, ~) endWait(fig));
end
%=============================================================================
function endWait(fig)
  if isgraphics(fig)
    set(fig, 'WaitStatus', 'inactive');
  end
end
%=============================================================================
function removeTimer(waitTimer)
  if isvalid(waitTimer)
    stop(waitTimer);
    delete(waitTimer);
  end
end
%=============================================================================
