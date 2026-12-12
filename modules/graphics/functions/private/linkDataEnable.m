%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function linkDataEnable(f, enabled)
  % Links (or unlinks) the charts of a figure to the base workspace: the data
  % sources of the charts without any are inferred, then a timer redraws the charts
  % whose variables changed.
  if enabled == nelson.graphics.internal.linkDataEnabled(f)
    return;
  end
  if ~enabled
    clock = getappdata(f, 'LinkDataTimer');
    rmappdata(f, 'LinkDataTimer');
    stopClock(clock);
    return;
  end
  inferSources(f);
  clock = timer('ExecutionMode', 'fixedSpacing', 'Period', 0.5, 'BusyMode', 'drop', ...
    'Name', 'linkdata', 'TimerFcn', @(source, ~) linkDataTick(source, f));
  setappdata(f, 'LinkDataTimer', clock);
  start(clock);
end
%=============================================================================
function linkDataTick(clock, f)
  % the timer stops with its figure
  if ~isgraphics(f, 'figure') || ~isappdata(f, 'LinkDataTimer')
    stopClock(clock);
    return;
  end
  linkDataRefresh(f);
end
%=============================================================================
function stopClock(clock)
  if isvalid(clock)
    stop(clock);
    delete(clock);
  end
end
%=============================================================================
function inferSources(f)
  % a chart without sources takes the base workspace variables equal to its data;
  % an x made of the indices of y is left without one
  variables = evalin('base', 'whos');
  variables = variables(arrayfun(@(v) any(strcmp(v.class, ...
    {'double', 'single', 'logical', 'int8', 'uint8', 'int16', 'uint16', 'int32', ...
    'uint32', 'int64', 'uint64'})), variables));
  charts = findall(f, '-property', 'YDataSource');
  for k = 1:numel(charts)
    chart = charts(k);
    if ~isempty(char(chart.XDataSource)) || ~isempty(char(chart.YDataSource))
      continue;
    end
    chart.YDataSource = matchingVariable(variables, get(chart, 'YData'));
    if ~implicitX(chart)
      chart.XDataSource = matchingVariable(variables, get(chart, 'XData'));
    end
    if isprop(chart, 'ZData') && ~isempty(get(chart, 'ZData')) && isempty(char(chart.ZDataSource))
      chart.ZDataSource = matchingVariable(variables, get(chart, 'ZData'));
    end
  end
end
%=============================================================================
function tf = implicitX(chart)
  tf = isprop(chart, 'XDataMode') && strcmp(char(get(chart, 'XDataMode')), 'auto');
end
%=============================================================================
function name = matchingVariable(variables, data)
  name = '';
  count = numel(data);
  if count == 0
    return;
  end
  for k = 1:numel(variables)
    if prod(variables(k).size) ~= count
      continue;
    end
    value = evalin('base', variables(k).name);
    if isequal(double(value(:)), double(data(:)))
      name = variables(k).name;
      return;
    end
  end
end
%=============================================================================
