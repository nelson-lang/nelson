%=============================================================================
% Copyright (c) 2016-present Allan CORNET (Nelson)
%=============================================================================
% This file is part of Nelson.
%=============================================================================
% LICENCE_BLOCK_BEGIN
% SPDX-License-Identifier: LGPL-3.0-or-later
% LICENCE_BLOCK_END
%=============================================================================
function [handled, output] = chartConvenience(name, args, nOut)
  % Convenience functions on a chart drawn in a host axes. On a heatmap titles,
  % labels, colormap, color limits, grid and limits act on the chart; on a parallelplot
  % titles and labels do. Functions that need an axes are refused, and so are outputs
  % of the text functions.
  handled = false;
  output = [];
  if nargin < 3
    nOut = 0;
  end
  [h, args, given] = targetedChart(args);
  if isempty(h)
    return
  end
  kind = 'heatmap';
  if isgraphics(h, 'parallelplot')
    kind = 'parallelplot';
  end
  if strcmp(kind, 'heatmap') && any(strcmp(name, {'xlim', 'ylim'}))
    % the limits of a heatmap are its displayed categories
    return
  end
  if strcmp(kind, 'parallelplot') && strcmp(name, 'colormap') && ~given
    % the colormap of the figure
    return
  end
  handled = true;
  if nOut > 0 && any(strcmp(name, {'title', 'xlabel', 'ylabel'}))
    unsupportedOutput(name, kind);
  end
  switch [kind, '.', name]
    case {'heatmap.title', 'parallelplot.title'}
      setChartText(h, 'Title', args);
    case 'heatmap.xlabel'
      setChartText(h, 'XLabel', args);
    case 'heatmap.ylabel'
      setChartText(h, 'YLabel', args);
    case 'parallelplot.xlabel'
      setChartText(h, 'CoordinateLabel', args);
    case 'parallelplot.ylabel'
      setChartText(h, 'DataLabel', args);
    case 'heatmap.grid'
      setChartGrid(h, args);
    case 'heatmap.colormap'
      output = chartColormap(h, args);
    case {'heatmap.clim', 'heatmap.caxis'}
      output = chartColorLimits(h, name, args);
    otherwise
      unsupported(name, kind);
  end
end
%=============================================================================
function [h, args, given] = targetedChart(args)
  % the chart given first, else the chart that is the current axes
  h = [];
  given = false;
  if ~isempty(args) && ~isnumeric(args{1}) && strncmp(class(args{1}), 'nelson.', 7)
    if isscalar(args{1}) && (isgraphics(args{1}, 'heatmap') || isgraphics(args{1}, 'parallelplot'))
      h = args{1};
      args = args(2:end);
      given = true;
    end
    return
  end
  fig = get(groot, 'CurrentFigure');
  if isempty(fig)
    return
  end
  current = fig.CurrentAxes;
  if isscalar(current) && (isgraphics(current, 'heatmap') || isgraphics(current, 'parallelplot'))
    h = current;
  end
end
%=============================================================================
function setChartText(h, name, args)
  if isempty(args)
    error('Nelson:notEnoughInputs', _('Not enough input arguments.'));
  end
  set(h, name, args{1});
end
%=============================================================================
function setChartGrid(h, args)
  if isempty(args)
    state = 'on';
    if strcmp(char(h.GridVisible), 'on')
      state = 'off';
    end
  elseif ischar(args{1}) && any(strcmpi(args{1}, {'on', 'off'}))
    state = lower(args{1});
  else
    unsupported('grid');
  end
  h.GridVisible = state;
end
%=============================================================================
function map = chartColormap(h, args)
  % colormap resolves a colormap name before it comes here
  if ~isempty(args)
    map = args{1};
    h.Colormap = map;
  end
  map = h.Colormap;
end
%=============================================================================
function limits = chartColorLimits(h, name, args)
  if ~isempty(args)
    if ~isnumeric(args{1})
      unsupported(name);
    end
    h.ColorLimits = args{1};
  end
  limits = h.ColorLimits;
end
%=============================================================================
function unsupported(name, kind)
  if nargin < 2
    kind = 'heatmap';
  end
  if strcmp(name, 'caxis')
    name = 'clim';
  end
  if strcmp(kind, 'parallelplot')
    error('Nelson:parallelplot:unsupportedFunction', 'Using %s with parallelplot is not supported.', name);
  end
  error('Nelson:heatmap:unsupportedFunction', 'Using %s with heatmap is not supported.', name);
end
%=============================================================================
function unsupportedOutput(name, kind)
  if strcmp(kind, 'parallelplot')
    error('Nelson:parallelplot:unsupportedOutput', '%s returns no output for a parallelplot.', name);
  end
  error('Nelson:heatmap:unsupportedOutput', '%s returns no output for a heatmap.', name);
end
%=============================================================================
