%=============================================================================
% Copyright (c) 2026-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
% Shows or hides the chart legend and the panel legends of a stacked plot after
% LegendVisible or AxesProperties is dot-set. The C++ set builtin calls this with
% the chart; after a figure resize, layoutOnly places the shown panel legends again.
function stackedplotRefresh(s, layoutOnly)
  if numel(s) ~= 1 || ~isgraphics(s) || ~strcmp(s.Type, 'StackedLineChart')
    return
  end
  if nargin < 2
    layoutOnly = false;
  end
  axesHandles = s.Children;
  axesProperties = s.AxesProperties;
  chartLegendOn = strcmp(char(s.LegendVisible), 'on');
  usable = isstruct(axesProperties) || isobject(axesProperties);
  % the panel legends; the chart legend takes the first panel when shown
  for k = 1:numel(axesHandles)
    ax = axesHandles(k);
    if ~isgraphics(ax, 'axes')
      continue
    end
    labels = {};
    location = 'northeast';
    axesLegendOn = false;
    if usable && k <= numel(axesProperties)
      props = axesProperties(k);
      if hasField(props, 'LegendVisible')
        axesLegendOn = strcmp(char(props.LegendVisible), 'on');
      end
      if hasField(props, 'LegendLabels')
        labels = props.LegendLabels;
      end
      if hasField(props, 'LegendLocation')
        location = props.LegendLocation;
      end
    end
    if chartLegendOn && k == 1
      continue
    end
    if axesLegendOn
      stackedplotPanelLegend(ax, labels, location);
    elseif ~layoutOnly
      legend(ax, 'off');
    end
  end
  if ~layoutOnly
    stackedplotChartLegend(s);
  end
end
%=============================================================================
function tf = hasField(value, name)
  if isstruct(value)
    tf = isfield(value, name);
  else
    tf = isprop(value, name);
    tf = any(tf(:));
  end
end
%=============================================================================
