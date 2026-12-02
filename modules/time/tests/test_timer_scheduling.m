%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% <--SEQUENTIAL TEST REQUIRED-->
%=============================================================================
modes = {'singleShot', 'fixedSpacing', 'fixedDelay', 'fixedRate'};
for k = 1:numel(modes)
  t = timer('ExecutionMode', modes{k}, 'Period', 0.20, 'TasksToExecute', 3, ...
    'TimerFcn', @(src, event) sleep(0.10));
  start(t);
  wait(t);
  asserts.isequal(t.Running, 'off');
  if strcmp(modes{k}, 'singleShot')
    asserts.isequal(t.TasksExecuted, 1);
    asserts.istrue(isnan(t.InstantPeriod));
  else
    asserts.isequal(t.TasksExecuted, 3);
    if strcmp(modes{k}, 'fixedSpacing')
      asserts.istrue(t.InstantPeriod >= 0.28);
    elseif strcmp(modes{k}, 'fixedDelay')
      asserts.istrue(t.AveragePeriod >= 0.19 && t.AveragePeriod < 0.28);
    end
  end
  delete(t);
end
%=============================================================================
global TIMER_SCHEDULING_TICKS TIMER_SCHEDULING_STOPS
TIMER_SCHEDULING_TICKS = 0;
TIMER_SCHEDULING_STOPS = 0;
t = timer('Tag', 'scheduling-cancellation', 'StartDelay', 0.05, ...
  'TimerFcn', @recordTick, 'StopFcn', @recordStop);
start(t);
sleep(0.10);
stop(t);
asserts.isequal(t.Running, 'off');
asserts.isequal(t.TasksExecuted, 0);
asserts.isequal(timerfindall('Tag', t.Tag), t);
start(t);
wait(t);
asserts.isequal(TIMER_SCHEDULING_TICKS, 1);
asserts.isequal(TIMER_SCHEDULING_STOPS, 2);
delete(t);
asserts.istrue(isempty(timerfindall('Tag', 'scheduling-cancellation')));
%=============================================================================
t = timer('Tag', 'scheduling-self-delete', 'ExecutionMode', 'fixedSpacing', ...
  'Period', 0.05, 'TimerFcn', @(src, event) delete(src), 'StopFcn', @recordStop);
start(t);
wait(t);
% Drain the queued StopFcn in basic terminal sessions as well.
drain = timer('TimerFcn', @(src, event) sleep(0));
start(drain);
wait(drain);
delete(drain);
asserts.isfalse(isvalid(t));
asserts.isequal(TIMER_SCHEDULING_STOPS, 3);
asserts.istrue(isempty(timerfindall('Tag', 'scheduling-self-delete')));
clear global TIMER_SCHEDULING_TICKS TIMER_SCHEDULING_STOPS
%=============================================================================
function recordTick(src, event)
  global TIMER_SCHEDULING_TICKS
  TIMER_SCHEDULING_TICKS = TIMER_SCHEDULING_TICKS + 1;
end
%=============================================================================
function recordStop(src, event)
  global TIMER_SCHEDULING_STOPS
  TIMER_SCHEDULING_STOPS = TIMER_SCHEDULING_STOPS + 1;
end
%=============================================================================
